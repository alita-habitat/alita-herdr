;;; herdr-session.el --- Herdr canonical Core read model -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; The Session owns its stable identity, exact Terminal registry, per-machine
;; document slots, normalized shared models, reconciliation and projection.
;; Terminal transition semantics live in `herdr-session-terminal'; subscription
;; and event ingress live in `herdr-session-events'.  This file defines the
;; record/accessors first, then loads same-layer modules that never require it
;; back.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'herdr-transport)

(define-error 'herdr-session-error "Herdr session error")
(define-error 'herdr-session-event-error
  "Invalid event for Herdr session"
  'herdr-session-error)
(define-error 'herdr-session-snapshot-error
  "Invalid Herdr event snapshot"
  'herdr-session-error)
(define-error 'herdr-session-registry-error
  "Invalid Herdr session registry operation"
  'herdr-session-error)
(define-error 'herdr-session-document-error
  "Invalid Herdr session document operation"
  'herdr-session-error)

(defconst herdr-session-document-name "herdr-app"
  "The sole shared Herdr App document name.")

(cl-defstruct (herdr-session
               (:constructor herdr-session--make))
  id
  state
  core-id
  core-name
  protocol-generation
  model
  terminal-registry
  terminal-address-index
  last-event
  connection-generation
  subscription-epoch
  seq
  transport
  event-channel
  event-buffer
  subscribed
  subscription-params
  subscription-timeout
  snapshot-count
  missed-count
  stale-count
  last-snapshot-seq
  last-heartbeat-seq
  last-transition
  document-slots
  shared-models
  pending-document-requests
  next-document-request-token
  last-document-event-version
  last-error
  notification-port
  document-request-port
  machine-routes
  resync-pending
  resync-count
  last-resync-reason
  resync-port)

;; Load order is intentionally one-way.  These modules use the Session
;; record/accessors and public helper functions, but never require this file.
(require 'herdr-session-app-document)
(require 'herdr-session-shared-model)
(require 'herdr-session-terminal)
(require 'herdr-session-events)

(defun herdr-session-create (&optional id core-id core-name)
  "Create one logical Herdr session named ID.

CORE-ID and CORE-NAME may be supplied for an isolated model; a connected
Session refreshes them from Transport HELLO."
  (herdr-session--make
   :id (or id 'herdr-session-1)
   :state 'disconnected
   :core-id core-id
   :core-name core-name
   :protocol-generation 1
   :model nil
   :terminal-registry (make-hash-table :test #'equal)
   :terminal-address-index (make-hash-table :test #'equal)
   :last-event nil
   :connection-generation 0
   :subscription-epoch 0
   :seq 0
   :event-buffer ""
   :subscribed nil
   :subscription-params nil
   :subscription-timeout nil
   :snapshot-count 0
   :missed-count 0
   :stale-count 0
   :document-slots (make-hash-table :test #'equal)
   :shared-models (make-hash-table :test #'equal)
   :pending-document-requests (make-hash-table :test #'eql)
   :next-document-request-token 0
   :last-document-event-version nil
   :notification-port nil
   :document-request-port nil
   :machine-routes
   (let ((machines (make-hash-table :test #'equal)))
     (when core-id
       (puthash nil
                (list :alias nil
                      :core-id core-id
                      :name core-name
                      :state 'available
                      :connection-state 'connected
                      :reason nil
                      :since-ms nil)
                machines))
     machines)
   :resync-pending nil
   :resync-count 0
   :last-resync-reason nil
   :resync-port nil))

(defun herdr-session-set-core (session &optional core-id core-name)
  "Set SESSION's Core id and display name, synchronizing local document slots."
  (when core-id
    (setf (herdr-session-core-id session) core-id))
  (when core-name
    (setf (herdr-session-core-name session) core-name))
  (maphash
   (lambda (_key slot)
     (when (null (herdr-session-app-document-machine slot))
       (setf (herdr-session-app-document-core-id slot)
             (herdr-session-core-id session)
             (herdr-session-app-document-machine-id slot)
             (herdr-session-core-id session))))
   (herdr-session-document-slots session))
  (when (herdr-session-core-id session)
    (puthash nil
             (list :alias nil
                   :core-id (herdr-session-core-id session)
                   :name (herdr-session-core-name session)
                   :state 'available
                   :connection-state 'connected
                   :reason nil
                   :since-ms nil)
             (herdr-session-machine-routes session)))
  session)

(defun herdr-session--sync-core-from-transport (session)
  "Refresh SESSION's Core identity from its current Transport HELLO."
  (let* ((transport (herdr-session-transport session))
         (hello
          (and (herdr-transport-p transport)
               (herdr-transport-hello transport)))
         (core
          (and hello (herdr-session--json-get hello "core")))
         (core-id
          (and core (herdr-session--json-get core "id")))
         (core-name
          (and core (herdr-session--json-get core "name")))
         (generation
          (and hello
               (herdr-session--json-get hello "generation"))))
    (when (and (stringp core-id)
               (not (string-empty-p core-id)))
      (when (and (herdr-session-core-id session)
                 (not (equal core-id (herdr-session-core-id session))))
        ;; Injected connections may bypass the real HELLO filter.  Close
        ;; both framed and port-based sends before reporting the failure.
        (herdr-transport-stop transport)
        (signal 'herdr-session-error
                (list "Core identity changed" (herdr-session-core-id session) core-id)))
      (setf (herdr-session-core-id session) core-id))
    (when (and (stringp core-name)
               (not (string-empty-p core-name)))
      (setf (herdr-session-core-name session) core-name))
    (when (integerp generation)
      (setf (herdr-session-protocol-generation session) generation))
    (herdr-session-set-core
     session
     (herdr-session-core-id session)
     (herdr-session-core-name session)))
  session)

(defun herdr-session-set-notification-port (session function)
  "Set SESSION's narrow notification output FUNCTION, or nil to clear it."
  (unless (or (null function) (functionp function))
    (signal 'herdr-session-error
            (list "Notification port must be a function or nil"
                  function)))
  (setf (herdr-session-notification-port session) function))

(defun herdr-session-set-document-request-port (session function)
  "Set SESSION's typed document request FUNCTION, or nil to clear it."
  (unless (or (null function) (functionp function))
    (signal 'herdr-session-error
            (list "Document request port must be a function or nil"
                  function)))
  (setf (herdr-session-document-request-port session) function))

(defun herdr-session-set-resync-port (session function)
  "Set SESSION's immediate resubscribe FUNCTION, or nil to clear it.

FUNCTION receives (SESSION REQUEST).  It is an effect port; Session does
not own timers or asynchronous retry scheduling."
  (unless (or (null function) (functionp function))
    (signal 'herdr-session-error
            (list "Resync port must be a function or nil"
                  function)))
  (setf (herdr-session-resync-port session) function))

(defun herdr-session--notify
    (session notification-type payload &optional correlation-id context)
  "Publish NOTIFICATION-TYPE from SESSION through its optional output port."
  (when-let* ((port (herdr-session-notification-port session)))
    (funcall port
             session
             (herdr-session-publish-notification
              session notification-type payload
              correlation-id context))))

(defun herdr-session--routing-context (session)
  "Return SESSION's current connection and subscription context."
  (list :connection-generation
        (herdr-session-connection-generation session)
        :subscription-epoch
        (herdr-session-subscription-epoch session)))

(defun herdr-session--validate-event (session event)
  "Validate control EVENT belongs to SESSION."
  (unless (and (listp event)
               (plist-get event :type)
               (plist-get event :source)
               (plist-member event :session-id))
    (signal 'herdr-session-event-error
            (list "Session event lacks type, source or session-id"
                  event)))
  (unless (equal (plist-get event :session-id)
                 (herdr-session-id session))
    (signal 'herdr-session-event-error
            (list "Session event belongs to a different session"
                  (plist-get event :session-id)
                  (herdr-session-id session))))
  event)

(defun herdr-session--json-object-p (value)
  "Return non-nil when VALUE is an association-list JSON object."
  (and (listp value)
       (or (null value)
           (consp (car value)))))

(defun herdr-session--json-get (object key &optional default)
  "Read string KEY from parsed JSON OBJECT, or DEFAULT."
  (let ((cell
         (and (herdr-session--json-object-p object)
              (assoc-string key object))))
    (if cell (cdr cell) default)))

(defun herdr-session--json-has-p (object key)
  "Return non-nil when JSON OBJECT explicitly contains KEY."
  (not
   (null
    (and (herdr-session--json-object-p object)
         (assoc-string key object)))))

(defun herdr-session--json-set (object key value)
  "Return mutable JSON OBJECT with KEY set to VALUE."
  (let ((cell
         (and (herdr-session--json-object-p object)
              (assoc-string key object))))
    (if cell
        (setcdr cell value)
      (setq object (cons (cons key value) object))))
  object)

(defun herdr-session--json-remove (object key)
  "Return mutable JSON OBJECT without KEY."
  (if (herdr-session--json-object-p object)
      (cl-delete key object
                 :key #'car-safe
                 :test #'equal)
    object))

(defun herdr-session--nonempty-string-p (value)
  "Return non-nil when VALUE is a non-empty string."
  (and (stringp value) (not (string-empty-p value))))

(defun herdr-session--state-symbol (value &optional default)
  "Return Core state VALUE as a symbol, or DEFAULT."
  (cond
   ((and (symbolp value) value (not (keywordp value))) value)
   ((herdr-session--nonempty-string-p value)
    (intern value))
   (t default)))

(defun herdr-session--json-value (value)
  "Return JSON VALUE with the parser's null sentinel normalized to nil."
  (unless (eq value :null) value))

(defun herdr-session--stale-event (session &optional _terminal)
  "Count discarded ingress separately from SESSION's current transition."
  (cl-incf (herdr-session-stale-count session))
  nil)

(defun herdr-session--mark-degraded
    (session reason &optional kind)
  "Mark SESSION degraded by REASON and KIND."
  (setf (herdr-session-state session) 'degraded
        (herdr-session-last-error session) reason
        (herdr-session-last-transition session)
        (list :kind (or kind 'degraded) :reason reason))
  (herdr-session--refresh-model session)
  nil)

(defun herdr-session--refresh-model (session)
  "Refresh SESSION's public machine-readable summary."
  (setf (herdr-session-model session)
        (list :connection-state (herdr-session-state session)
              :core-id (herdr-session-core-id session)
              :core-name (herdr-session-core-name session)
              :connection-generation
              (herdr-session-connection-generation session)
              :subscription-epoch
              (herdr-session-subscription-epoch session)
              :seq (herdr-session-seq session)
              :terminal-count
              (hash-table-count
               (herdr-session-terminal-registry session))
              :document-count
              (hash-table-count
               (herdr-session-document-slots session)))))

(defun herdr-session-register-terminal
    (session terminal-id terminal)
  "Register exact TERMINAL in SESSION under TERMINAL-ID.

TERMINAL-ID is retained for the M1 app/bridge seam; a Terminal record's
stable :key remains canonical."
  (unless (herdr-session--json-object-p terminal)
    (signal 'herdr-session-registry-error
            (list "Terminal record must be a plist" terminal)))
  (let* ((terminal
          (if (plist-get terminal :key)
              terminal
            (let* ((address
                    (or (plist-get terminal :address)
                        (and (stringp terminal-id)
                             terminal-id)))
                   (core-id (herdr-session-core-id session)))
              (plist-put
               (copy-sequence terminal)
               :key
               (herdr-session-terminal-key
                core-id address)))))
         (key (plist-get terminal :key)))
    (when (herdr-session-terminal-by-key session key)
      (signal 'herdr-session-registry-error
              (list "Terminal is already registered" key)))
    (herdr-session--index-terminal session terminal)
    (herdr-session--refresh-model session)
    terminal))

;;;; Machine routes

(defun herdr-session--bind-machine-documents (session alias core-id)
  "Retire documents belonging to a previous permanent CORE-ID for ALIAS."
  (maphash
   (lambda (key slot)
     (when (equal alias (herdr-session-app-document-machine slot))
       (let ((old-id (herdr-session-app-document-core-id slot)))
         (if (and old-id core-id (not (equal old-id core-id)))
             (progn
               (herdr-session--cancel-document-slot-requests session slot)
               (remhash key (herdr-session-shared-models session))
               (puthash key (herdr-session-app-document-create
                             :machine alias :core-id core-id
                             :name (herdr-session-app-document-name slot))
                        (herdr-session-document-slots session)))
           (setf (herdr-session-app-document-machine-id slot) core-id
                 (herdr-session-app-document-core-id slot) core-id)))))
   (herdr-session-document-slots session)))

(defun herdr-session--alias-rebound-p (existing core-id)
  "Keep requiring an explicit write identity once EXISTING changes CORE-ID."
  (or (plist-get existing :rebound)
      (and core-id (plist-get existing :core-id)
           (not (equal core-id (plist-get existing :core-id))))))

(defun herdr-session-register-machine
    (session alias core-id &optional name state)
  "Register machine ALIAS and permanent CORE-ID in SESSION.

ALIAS may be nil for the current Core.  A nil CORE-ID is retained only as
an explicit unavailable route and never guessed from ALIAS."
  (unless (or (null alias)
              (herdr-session--nonempty-string-p alias))
    (signal 'herdr-session-registry-error
            (list "Machine alias must be nil or a non-empty string"
                  alias)))
  (unless (or (null core-id)
              (herdr-session--nonempty-string-p core-id))
    (signal 'herdr-session-registry-error
            (list "Machine core id must be nil or a non-empty string"
                  core-id)))
  (let* ((existing
          (gethash alias (herdr-session-machine-routes session)))
         (connection-state
          (cond
           ((null state)
            (or (plist-get existing :connection-state)
                (plist-get existing :state)))
           ((herdr-session--state-symbol state state))
           (t 'unavailable)))
         (machine
          (list :alias alias
                :rebound (herdr-session--alias-rebound-p existing core-id)
                :core-id (or core-id
                             (plist-get existing :core-id))
                :name (or name
                          (plist-get existing :name))
                :state
                (if (eq connection-state 'connected)
                    'available
                  'unavailable)
                :connection-state connection-state
                :reason (plist-get existing :reason)
                :since-ms (plist-get existing :since-ms))))
    (puthash alias machine (herdr-session-machine-routes session))
    (when alias
      (herdr-session--bind-machine-documents session alias (plist-get machine :core-id)))
    machine))

(defun herdr-session-machine (session alias)
  "Return SESSION's registered machine for ALIAS."
  (gethash alias (herdr-session-machine-routes session)))

(defun herdr-session-machines (session)
  "Return SESSION's machine routes sorted by alias."
  (let (machines)
    (maphash
     (lambda (_alias machine) (push machine machines))
     (herdr-session-machine-routes session))
    (sort machines
          (lambda (left right)
            (string<
             (or (plist-get left :alias) "")
             (or (plist-get right :alias) ""))))))

(defun herdr-session-machine-available-p (session alias)
  "Return non-nil when SESSION's ALIAS machine is currently reachable.
The local Core route follows Transport state; remote routes follow the last
successfully interpreted `machine.list' result."
  (let* ((transport (herdr-session-transport session))
         (route (herdr-session-machine session alias))
         (transport-ready
          (or (not (herdr-transport-p transport))
              (eq (herdr-transport-state transport) 'connected))))
    (and transport-ready
         route
         (eq (plist-get route :state) 'available))))

(defun herdr-session-terminal-machine-alias (_session terminal)
  "Return the remote alias for TERMINAL, or nil for the local Core."
  (herdr-session--address-machine-alias
   (plist-get terminal :address)))

(defun herdr-session-terminal-machine-available-p
    (session terminal)
  "Return non-nil when TERMINAL's owning machine is available in SESSION."
  (herdr-session-machine-available-p
   session
   (herdr-session-terminal-machine-alias session terminal)))

(defun herdr-session--address-machine-alias (address)
  "Return ADDRESS's route alias, or nil for the current Core."
  (when (and (stringp address)
             (string-match "\\`\\([^/]+\\)/.+\\'" address))
    (match-string 1 address)))

(defun herdr-session--terminal-core-id (session address)
  "Return the permanent Core id owning Terminal ADDRESS in SESSION.

Qualified addresses use the registered alias route.  An unknown alias
returns nil rather than treating the alias as a permanent id."
  (let ((alias
         (herdr-session--address-machine-alias address)))
    (if alias
        (plist-get
         (herdr-session-machine session alias) :core-id)
      (herdr-session-core-id session))))

(defun herdr-session--machine-view-route
    (_session view existing)
  "Return normalized machine route from VIEW and EXISTING route."
  (let* ((alias (herdr-session--json-get view "name"))
         (view-id (herdr-session--json-value
                   (herdr-session--json-get view "id")))
         (core-id
          (if (herdr-session--nonempty-string-p view-id)
              view-id
            (plist-get existing :core-id)))
         (name
          (or (herdr-session--json-value
               (herdr-session--json-get view "host"))
              (plist-get existing :name)))
         (connection-state
          (herdr-session--state-symbol
           (herdr-session--json-get view "state")
           'unavailable))
         (reason
          (if (or (herdr-session--json-has-p view "why")
                  (herdr-session--json-has-p view "reason"))
              (or (herdr-session--json-value
                   (herdr-session--json-get view "why"))
                  (herdr-session--json-value
                   (herdr-session--json-get view "reason")))
            (plist-get existing :reason)))
         (since-ms
          (herdr-session--json-value
           (herdr-session--json-get view "since_ms")))
         (available
          (and (eq connection-state 'connected)
               (herdr-session--nonempty-string-p core-id))))
    (when (herdr-session--nonempty-string-p alias)
      (list :alias alias
            :rebound (herdr-session--alias-rebound-p existing core-id)
            :core-id core-id
            :name name
            :state (if available 'available 'unavailable)
            :connection-state connection-state
            :reason (and (not available) reason)
            :since-ms since-ms))))

(defun herdr-session--publish-document-unavailable
    (session slot reason)
  "Mark SLOT unavailable by REASON and publish only a real state change."
  (herdr-session--cancel-document-slot-requests session slot)
  (unless (and (eq (herdr-session-app-document-status slot)
                   'unavailable)
               (equal reason
                      (herdr-session-app-document-last-error slot)))
    (herdr-session-app-document-mark-unavailable slot reason)
    (herdr-session--publish-document-state session slot))
  slot)

(defun herdr-session--refresh-machines-from-result
    (session result)
  "Interpret successful `machine.list' RESULT and update SESSION.
Ordering is ignored.  Reachability transitions drive document availability;
unchanged routes perform no document read and publish no notification.
Return changed, recovered and newly unavailable aliases."
  (unless (herdr-session--json-object-p result)
    (signal 'herdr-session-error
            (list "machine.list result is not an object" result)))
  (let* ((views
          (herdr-session--json-get result "machines"))
         (old-routes (herdr-session-machine-routes session))
         (transport (herdr-session-transport session))
         (machines (make-hash-table :test #'equal))
         (seen (make-hash-table :test #'equal))
         changed
         recovered
         unavailable)
    (unless (and (herdr-session--json-has-p result "machines")
                 (or (vectorp views) (listp views)))
      (signal 'herdr-session-error
              (list "machine.list result has no machines array"
                    result)))
    (when (herdr-session-core-id session)
      (let ((connected
             (or (not (herdr-transport-p transport))
                 (eq (herdr-transport-state transport) 'connected))))
        (puthash nil
                 (list :alias nil
                       :core-id (herdr-session-core-id session)
                       :name (herdr-session-core-name session)
                       :state (if connected 'available 'unavailable)
                       :connection-state
                       (if connected 'connected 'disconnected)
                       :reason
                       (unless connected
                         (herdr-transport-last-error transport))
                       :since-ms nil)
                 machines)))
    (dolist (view
             (if (or (vectorp views) (listp views))
                 (append views nil)
               nil))
      (let* ((alias (herdr-session--json-get view "name"))
             (existing (and (herdr-session--nonempty-string-p alias)
                            (gethash alias old-routes)))
             (route
              (herdr-session--machine-view-route
               session view existing)))
        (when (and route
                   (herdr-session--nonempty-string-p alias))
          (puthash alias t seen)
          (puthash alias route machines))))
    ;; A successful list that omits a known alias does not erase its durable
    ;; identity or cached document model.
    (maphash
     (lambda (alias route)
       (when (and alias (not (gethash alias seen)))
         (let ((missing (copy-tree route t)))
           (plist-put missing :state 'unavailable)
           (plist-put missing :connection-state 'missing)
           (plist-put missing :reason
                      "machine missing from machine.list")
           (puthash alias missing machines))))
     old-routes)
    (setf (herdr-session-machine-routes session) machines)
    (maphash
     (lambda (alias route)
       (when alias
         (let* ((previous (gethash alias old-routes))
                (identity-changed
                 (not (equal (plist-get previous :core-id) (plist-get route :core-id))))
                (slot
                 (progn
                   (when identity-changed
                     (herdr-session--bind-machine-documents
                      session alias (plist-get route :core-id)))
                   (herdr-session--ensure-document
                    session alias herdr-session-document-name)))
                (old-state (plist-get previous :state))
                (new-state (plist-get route :state))
                (old-cycle
                 (list old-state
                       (plist-get previous :since-ms)))
                (new-cycle
                 (list new-state
                       (plist-get route :since-ms)))
                (availability-changed
                 (or identity-changed (null previous)
                     (not (equal old-state new-state))
                     (not (equal
                           (plist-get previous :since-ms)
                           (plist-get route :since-ms)))))
                (recovered-p
                 (and (eq new-state 'available)
                      (or identity-changed (null previous)
                          (not (eq old-state 'available))
                          (not (equal old-cycle new-cycle))))))
           (setf
            (herdr-session-app-document-machine-id slot)
            (plist-get route :core-id)
            (herdr-session-app-document-core-id slot)
            (plist-get route :core-id))
           (when availability-changed
             (push alias changed))
           (cond
            ((eq new-state 'unavailable)
             (unless (eq
                      (herdr-session-app-document-status slot)
                      'unavailable)
               (push alias unavailable))
             (let ((reason
                    (or (plist-get route :reason)
                        "machine unavailable")))
               (if availability-changed
                   (herdr-session--publish-document-unavailable
                    session slot reason)
                 ;; A reason-only refresh updates the route metadata but is
                 ;; not a document lifecycle notification.
                 (herdr-session--cancel-document-slot-requests
                  session slot)
                 (herdr-session-app-document-mark-unavailable
                  slot reason))))
            (recovered-p
             (push alias recovered)
             (herdr-session--request-document-get
              session slot nil t))
            ((and (not
                   (eq
                    (herdr-session-app-document-status slot)
                    'ready))
                  (not
                   (herdr-session--document-request-pending-p
                    session slot)))
             (herdr-session--request-document-get session slot))))))
     machines)
    (herdr-session--refresh-model session)
    (list :changed (nreverse changed)
          :recovered (nreverse recovered)
          :unavailable (nreverse unavailable))))

(defun herdr-session-machine-list-result
    (session result)
  "Apply successful asynchronous `machine.list' RESULT to SESSION."
  (herdr-session--refresh-machines-from-result session result))

(defun herdr-session-machine-list-failure
    (session error)
  "Record machine-list ERROR without mutating routes or document slots."
  (setf (herdr-session-last-error session)
        (if (stringp error)
            error
          (condition-case nil
              (error-message-string error)
            (error (format "%S" error)))))
  nil)

;;;; Document coordination

(defun herdr-session--document-key (machine name)
  "Return SESSION document key from MACHINE and NAME."
  (cons (or machine :local)
        (or name herdr-session-document-name)))

(defun herdr-session-document
    (session machine &optional name)
  "Return SESSION's document slot for MACHINE and NAME."
  (gethash
   (herdr-session--document-key
    machine (or name herdr-session-document-name))
   (herdr-session-document-slots session)))

(defun herdr-session-documents (session)
  "Return SESSION's document slots in machine/name order."
  (let (slots)
    (maphash
     (lambda (_key slot) (push slot slots))
     (herdr-session-document-slots session))
    (sort slots
          (lambda (left right)
            (let ((left-machine
                   (or (herdr-session-app-document-machine
                        left)
                       ""))
                  (right-machine
                   (or (herdr-session-app-document-machine
                        right)
                       "")))
              (or
               (string< left-machine right-machine)
               (and
                (equal left-machine right-machine)
                (string<
                 (herdr-session-app-document-name left)
                 (herdr-session-app-document-name right)))))))))

(defun herdr-session-register-app-document
    (session slot-or-machine &optional name)
  "Register app document SLOT-OR-MACHINE in SESSION.

SLOT-OR-MACHINE may be a slot record or a machine alias/nil.  In the latter
form, NAME defaults to `herdr-app'."
  (let ((slot
         (if (herdr-session-app-document-p slot-or-machine)
             slot-or-machine
           (let* ((machine slot-or-machine)
                  (route
                   (and machine
                        (herdr-session-machine
                         session machine)))
                  (core-id
                   (if machine
                       (plist-get route :core-id)
                     (herdr-session-core-id session))))
             (herdr-session-app-document-create
              :machine machine
              :core-id core-id
              :machine-id core-id
              :name (or name herdr-session-document-name)))))
        (machine nil)
        (doc-name nil))
    (when (null (herdr-session-app-document-machine slot))
      (setf (herdr-session-app-document-core-id slot)
            (herdr-session-core-id session)
            (herdr-session-app-document-machine-id slot)
            (herdr-session-core-id session)))
    (setq machine (herdr-session-app-document-machine slot)
          doc-name (herdr-session-app-document-name slot))
    (puthash (herdr-session--document-key machine doc-name)
             slot
             (herdr-session-document-slots session))
    (herdr-session--refresh-model session)
    slot))

(defun herdr-session--ensure-document
    (session machine name)
  "Return SESSION document or register one for MACHINE and NAME."
  (or (herdr-session-document session machine name)
      (herdr-session-register-app-document
       session machine name)))

(defun herdr-session--document-shared-model
    (session slot)
  "Return normalized shared model cached for SLOT."
  (gethash
   (herdr-session--document-key
    (herdr-session-app-document-machine slot)
    (herdr-session-app-document-name slot))
   (herdr-session-shared-models session)))

(defun herdr-session--set-document-shared-model
    (session slot model)
  "Cache normalized shared MODEL for SLOT."
  (puthash
   (herdr-session--document-key
    (herdr-session-app-document-machine slot)
    (herdr-session-app-document-name slot))
   model
   (herdr-session-shared-models session))
  model)

(defun herdr-session--document-state-data
    (session slot)
  "Return projection-safe document state DATA for SLOT."
  (list :machine
        (herdr-session-app-document-machine slot)
        :machine-id
        (or (herdr-session-app-document-machine-id slot)
            (and (null
                  (herdr-session-app-document-machine slot))
                 (herdr-session-core-id session)))
        :name (herdr-session-app-document-name slot)
        :status (herdr-session-app-document-status slot)
        :version (herdr-session-app-document-version slot)
        :seq (herdr-session-seq session)
        :dirty
        (and (herdr-session-app-document-dirty slot) t)
        :loading
        (and (herdr-session-app-document-loading slot) t)
        :error
        (copy-tree
         (herdr-session-app-document-last-error slot) t)))

(defun herdr-session--publish-document-state
    (session slot &optional context from-write)
  "Publish SLOT's state, identifying FROM-WRITE results for CAS observers."
  (herdr-session--notify
   session 'session-document-state
   (append
    (herdr-session--document-state-data session slot)
    (list :from-write (and from-write t)
          :write-token (and (integerp from-write) from-write)
          :references
          (copy-tree
           (herdr-session-reconcile-documents session) t)))
   nil (or context (herdr-session--routing-context session))))

(defun herdr-session--publish-document-loaded
    (session slot &optional context from-write)
  "Publish SLOT's model, distinguishing a FROM-WRITE acknowledgement."
  (herdr-session--notify
   session 'session-document-loaded
   (append
    (herdr-session--document-state-data session slot)
    (list
     :from-write (and from-write t)
     :write-token (and (integerp from-write) from-write)
     :shared-model
     (copy-tree
      (herdr-session--document-shared-model session slot) t)
     :references
     (copy-tree
      (herdr-session-reconcile-documents session) t)))
   nil (or context (herdr-session--routing-context session))))

(defun herdr-session--request-document-get
    (session slot &optional force force-loading previous-read)
  "Ask SESSION's request port to read SLOT unless already pending.
FORCE permits one refresh after a conflict or newer invalidation.
FORCE-LOADING exposes the loading lifecycle while retaining the old model.
PREVIOUS-READ carries the timeout and remaining retries across a catch-up."
  (when (and (or (herdr-session-document-request-port session)
                 (and force (herdr-session-app-document-read-ticket slot)))
             (herdr-session-machine-available-p
              session
              (herdr-session-app-document-machine slot))
             (or force
                 (not
                  (herdr-session--document-request-pending-p
                   session slot))))
    ;; Claim the slot before calling either port.  A nested replacement
    ;; must win even if the older send returns (or signals) last.
    (when force
      (herdr-session--cancel-document-slot-requests session slot t))
    (let ((ticket (cl-incf (herdr-session-next-document-request-token session)))
          (event-version (herdr-session-app-document-last-event-version slot)))
      (setf (herdr-session-app-document-read-ticket slot) ticket)
      (herdr-session-app-document-mark-loading slot force-loading)
      (herdr-session--publish-document-state session slot)
      (when (eql ticket (herdr-session-app-document-read-ticket slot))
        (condition-case err
            (let* ((port (or (herdr-session-document-request-port session)
                             (signal 'herdr-session-document-error
                                     (list "No document request port is configured"))))
                   (timeout (or (plist-get (plist-get previous-read :request) :timeout) 15))
                   (request (plist-put (herdr-session-app-document-request-get slot timeout)
                                       :ticket ticket))
                   (sent (funcall port session request))
                   (id (cond ((integerp sent) sent)
                             ((herdr-transport-request-p sent)
                              (herdr-transport-request-id sent))
                             ((listp sent) (plist-get sent :id)))))
              (when (eql ticket (herdr-session-app-document-read-ticket slot))
                (unless (integerp id)
                  (signal 'herdr-session-document-error
                          (list "doc.get returned no request id")))
                (puthash id (list :slot slot :request request :event-version event-version
                                  :deadline (+ (float-time) (plist-get request :timeout))
                                  :retries (or (plist-get previous-read :retries) 2))
                         (herdr-session-pending-document-requests session))
                sent))
          (error
           (when (eql ticket (herdr-session-app-document-read-ticket slot))
             (setf (herdr-session-app-document-read-ticket slot) nil
                   (herdr-session-last-error session) err)
             (herdr-session-app-document-mark-unavailable slot (error-message-string err))
             (herdr-session--publish-document-state session slot))
           nil))))))

(defun herdr-session-check-recovery-read (session &optional frames partial-size document)
  "Expire the current read of DOCUMENT or the local layout in SESSION.
FRAMES counts consumed frames.  Only growth of the same partial frame
(PARTIAL-SIZE in bytes) renews the deadline, never unrelated complete frames.
Each retry gets the request timeout.  A subsequent invalidation can
start a new read even if all automatic retries were exhausted."
  (let* ((slot (or document (herdr-session-document session nil)))
         (ticket (and slot (herdr-session-app-document-read-ticket slot)))
         (pending (herdr-session-pending-document-requests session))
         expired)
    (when ticket
      (maphash
       (lambda (id entry)
         (when (and (eq slot (plist-get entry :slot))
                    (eql ticket (plist-get (plist-get entry :request) :ticket)))
           ;; Sample at the request timeout, not on every chunk.  After
           ;; the first grace period only that same frame may extend it.
           (when (>= (float-time) (plist-get entry :deadline))
             (if (and frames partial-size
                      (or (null (plist-get entry :frames))
                          (= frames (plist-get entry :frames)))
                      (> partial-size (or (plist-get entry :partial-size) 0)))
                 (setf (plist-get entry :frames) frames
                       (plist-get entry :partial-size) partial-size
                       (plist-get entry :deadline)
                       (+ (float-time) (plist-get (plist-get entry :request) :timeout)))
               (setq expired entry)
               (remhash id pending)))))
       pending)
      (when expired
        (let* ((remaining (plist-get expired :retries))
               (reason (if (zerop remaining)
                           "doc.get timed out, retries exhausted"
                         "doc.get timed out, retrying")))
          (setf (herdr-session-app-document-read-ticket slot) nil)
          (herdr-session-app-document-mark-error slot reason)
          (herdr-session--publish-document-state session slot)
          (when (and (> remaining 0)
                     (herdr-session-subscribed session)
                     (not (herdr-session-app-document-read-ticket slot))
                     (eq reason (herdr-session-app-document-last-error slot)))
            (cl-decf (plist-get expired :retries))
            (herdr-session--request-document-get session slot t t expired)))))))

(defun herdr-session--document-request-pending-p
    (session slot)
  "Return non-nil when SLOT has an outstanding document request."
  (or (and (herdr-session-app-document-read-ticket slot) t)
      (catch 'pending
        (maphash (lambda (_id entry)
                   (when (eq slot (plist-get entry :slot))
                     (throw 'pending t)))
                 (herdr-session-pending-document-requests session))
        nil)))

(defun herdr-session--cancel-document-slot-requests (session slot &optional reads-only)
  "Forget SLOT's requests in SESSION, preserving writes if READS-ONLY."
  (let ((pending (herdr-session-pending-document-requests session)))
    (maphash
     (lambda (id entry)
       (when (and (eq slot (plist-get entry :slot))
                  (or (not reads-only)
                      (eq 'doc-get (plist-get (plist-get entry :request) :kind))))
         (remhash id pending)))
     pending))
  (setf (herdr-session-app-document-read-ticket slot) nil
        (herdr-session-app-document-loading slot) nil))

(defun herdr-session--cancel-document-requests (session &optional reads-only)
  "Retire SESSION's requests, preserving writes if READS-ONLY.
Include reads whose dispatch has not yet returned a transport id."
  (dolist (slot (herdr-session-documents session))
    (herdr-session--cancel-document-slot-requests session slot reads-only))
  (unless reads-only
    (clrhash (herdr-session-pending-document-requests session)))
  nil)

(defun herdr-session--request-all-documents
    (session &optional _context)
  "Request fresh values for every reachable registered document slot.
Unavailable machines keep their cached value/model and receive no new get."
  (dolist (slot (herdr-session-documents session))
    (let ((machine
           (herdr-session-app-document-machine slot)))
      (if (herdr-session-machine-available-p session machine)
          (herdr-session--request-document-get session slot t)
        (herdr-session--publish-document-unavailable
         session slot
         (or (plist-get
              (herdr-session-machine session machine)
              :reason)
             "machine unavailable"))))))

(defun herdr-session--parse-document-slot (session slot)
  "Normalize SLOT's cached raw value and update its status."
  (condition-case err
      (let ((model
             (herdr-session-shared-model-normalize
              (herdr-session-app-document-raw-value slot))))
        (herdr-session--set-document-shared-model
         session slot model)
        (setf (herdr-session-app-document-status slot) 'ready
              (herdr-session-app-document-loading slot) nil
              (herdr-session-app-document-last-error slot) nil)
        model)
    (error
     (setf (herdr-session-app-document-status slot) 'error
           (herdr-session-app-document-loading slot) nil
           (herdr-session-app-document-last-error slot) err)
     nil)))

(defun herdr-session--current-document-result-p (session target context)
  "Check the subscription and any captured document TARGET before applying CONTEXT."
  (and (apply #'herdr-session-context-valid-p session context)
       (or (not (herdr-session-app-document-p target))
           (eq target (herdr-session-document
                       session (herdr-session-app-document-machine target)
                       (herdr-session-app-document-name target))))))

(cl-defun herdr-session-document-get-result
    (session slot-or-machine result-or-name
             &optional result context)
  "Apply a `doc.get' RESULT to SESSION.

One supported form is (SESSION SLOT RESULT [CONTEXT]); the other is
(SESSION MACHINE NAME RESULT [CONTEXT])."
  (when (herdr-session-app-document-p slot-or-machine)
    (setq context (or context result)))
  (unless (herdr-session--current-document-result-p session slot-or-machine context)
    (cl-return-from herdr-session-document-get-result
      (herdr-session--stale-event session)))
  (let (selected-slot selected-result)
    (if (herdr-session-app-document-p slot-or-machine)
        (setq selected-slot slot-or-machine
              selected-result result-or-name)
      (setq selected-slot
            (herdr-session--ensure-document
             session slot-or-machine
             (or result-or-name
                 herdr-session-document-name))
            selected-result result))
    (herdr-session--apply-document-read session selected-slot selected-result context)))

(cl-defun herdr-session--apply-document-read
    (session slot result context &optional read-entry)
  "Apply RESULT to SESSION's SLOT in CONTEXT.
READ-ENTRY records the last invalidation known when the read began."
  (let* ((requested-version (plist-get read-entry :event-version))
         (machine
          (herdr-session-app-document-machine slot))
         (version (herdr-session--json-get result "version"))
         (minimum (max (herdr-session-app-document-version slot)
                       (or requested-version 0)))
         (latest (herdr-session-app-document-last-event-version slot))
         (available
          (herdr-session-machine-available-p session machine))
         (unavailable-reason
          (or (plist-get
               (herdr-session-machine session machine)
               :reason)
              "machine unavailable")))
    ;; A newer event can overtake a read.  Keep the last committed model
    ;; and CAS together until the new read catches up.  A reply below the
    ;; floor already known at dispatch must not start a reread loop.
    (when (and available (integerp version) (>= version minimum)
               latest (< version latest))
      (herdr-session--request-document-get session slot t t read-entry)
      (cl-return-from herdr-session--apply-document-read slot))
    (condition-case err
        (progn
          (when (and (integerp version) (< version minimum))
            (signal 'herdr-session-document-error
                    (list "doc.get version regressed" minimum version)))
          (herdr-session-app-document-apply-get
           slot result)
          (herdr-session--parse-document-slot
           session slot)
          (unless
              (eq
               (herdr-session-app-document-status
                slot)
               'ready)
            (signal 'herdr-session-document-error
                    (list
                     "Cannot normalize document"
                     (herdr-session-app-document-last-error
                      slot)))))
      (error
       (setf
        (herdr-session-app-document-status slot)
        'error
        (herdr-session-app-document-loading slot)
        nil
        (herdr-session-app-document-last-error slot)
        err)))
    (unless available
      ;; A late reply may prove the last remote value, but reachability is
      ;; owned by the current machine route and cannot be overwritten by it.
      (setf
       (herdr-session-app-document-status slot)
       'unavailable
       (herdr-session-app-document-loading slot) nil
       (herdr-session-app-document-last-error slot)
       unavailable-reason)))
  (herdr-session--publish-document-state session slot context)
  (when (eq (herdr-session-app-document-status slot) 'ready)
    (herdr-session--publish-document-loaded session slot context))
  slot)

(cl-defun herdr-session-document-set-result
    (session slot-or-machine result-or-name
             &optional result context write-token)
  "Apply a `doc.set' RESULT to SESSION.

WRITE-TOKEN identifies the originating CAS when available.
Accepted call shapes mirror `herdr-session-document-get-result'."
  (when (herdr-session-app-document-p slot-or-machine)
    (setq context (or context result)))
  (unless (herdr-session--current-document-result-p session slot-or-machine context)
    (cl-return-from herdr-session-document-set-result
      (herdr-session--stale-event session)))
  (let (selected-slot selected-result)
    (if (herdr-session-app-document-p slot-or-machine)
        (setq selected-slot slot-or-machine
              selected-result result-or-name)
      (setq selected-slot
            (herdr-session--ensure-document
             session slot-or-machine
             (or result-or-name
                 herdr-session-document-name))
            selected-result result))
    (let* ((machine
            (herdr-session-app-document-machine selected-slot))
           (available
            (herdr-session-machine-available-p session machine)))
      (herdr-session-app-document-apply-set
       selected-slot selected-result)
      (unless available
        (herdr-session-app-document-mark-unavailable
         selected-slot
         (or (plist-get
              (herdr-session-machine session machine)
              :reason)
             "machine unavailable")))
      (cond
       ((eq
         (herdr-session-app-document-status selected-slot)
         'conflict)
        (herdr-session--publish-document-state
         session selected-slot context (or write-token t))
        (herdr-session--request-document-get
         session selected-slot t))
       (t
        (herdr-session--publish-document-state
         session selected-slot context (or write-token t)))))
    selected-slot))

(defun herdr-session-request-document-get
    (session machine &optional name force)
  "Request one `doc.get' for SESSION's MACHINE/NAME slot.
Return the transport request when a read was started, or nil when a
request is already pending or the machine is unavailable.  In-flight
reads are never duplicated unless FORCE is non-nil, which the App
supervisor uses to resolve an uncertain write exactly once."
  (let ((slot
         (herdr-session--ensure-document
          session machine
          (or name herdr-session-document-name))))
    (herdr-session--request-document-get
     session slot force nil)))

(defun herdr-session-request-document-set
    (session machine name value &optional expected-version expected-core-id)
  "Request a CAS write of VALUE to SESSION's MACHINE/NAME document.
EXPECTED-VERSION defaults to the cached version.  Return the typed request.
EXPECTED-CORE-ID identifies the source of VALUE and is required after
a remote alias has changed owners, even if both CAS versions match."
  (let* ((route (and machine (herdr-session-machine session machine)))
         (slot
          (herdr-session--ensure-document
           session machine name))
         (version
          (or expected-version
              (herdr-session-app-document-version slot)))
         (request
          (plist-put (herdr-session-app-document-request-set slot value version 15)
                     :write-token (cl-incf (herdr-session-next-document-request-token session))))
         (transport-request nil))
    (when (and (or expected-core-id (plist-get route :rebound))
               (not (and expected-core-id
                         (equal expected-core-id (plist-get route :core-id))
                         (equal expected-core-id (herdr-session-app-document-core-id slot)))))
      (signal 'herdr-session-document-error
              (list "Remote document identity changed" machine expected-core-id)))
    (when (and route
               (or (not (herdr-session-machine-available-p session machine))
                   (not (herdr-session-app-document-raw-value-present-p slot))
                   (not (equal version (herdr-session-app-document-version slot)))))
      (signal 'herdr-session-document-error
              (list "Remote write needs a current document" machine version)))
    (unless (herdr-session-document-request-port session)
      (signal 'herdr-session-document-error
              (list "No document request port is configured")))
    (setq transport-request
          (funcall
           (herdr-session-document-request-port session)
           session request))
    (when (and transport-request (eq slot (herdr-session-document session machine name)))
      (let ((request-id
             (cond
              ((integerp transport-request)
               transport-request)
              ((herdr-transport-request-p
                transport-request)
               (herdr-transport-request-id
                transport-request))
              ((and (listp transport-request)
                    (integerp
                     (plist-get transport-request :id)))
               (plist-get transport-request :id)))))
        (when request-id
          (puthash
           request-id
           (list :slot slot :request request)
           (herdr-session-pending-document-requests
            session)))))
    request))

(defun herdr-session-mark-document-unavailable
    (session machine name &optional reason)
  "Mark MACHINE/NAME unavailable while retaining its last model."
  (let ((slot
         (herdr-session--ensure-document
          session machine name)))
    (herdr-session--cancel-document-slot-requests session slot)
    (herdr-session-app-document-mark-unavailable slot reason)
    (herdr-session--publish-document-state session slot)
    slot))

;;;; Reconciliation and projection

(defun herdr-session-reconcile-documents (session)
  "Return ordered bound/dangling/unavailable Pane Terminal references."
  (let (references)
    (dolist (slot (herdr-session-documents session))
      (let* ((machine
              (herdr-session-app-document-machine slot))
             (status
              (herdr-session-app-document-status slot))
             (scope-core-id
              (or (herdr-session-app-document-machine-id slot)
                  (and (null machine)
                       (herdr-session-core-id session))))
             (model
              (herdr-session--document-shared-model
               session slot)))
        (dolist
            (reference
             (if model
                 (herdr-session-shared-model-terminal-references
                  model)
               nil))
          (let* ((address (plist-get reference :terminal))
                 (core-id
                  (or scope-core-id
                      (and (stringp address)
                           (string-match
                            "\\`\\([^/]+\\)/" address)
                           (match-string 1 address))))
                 (key
                  (and (herdr-session--nonempty-string-p core-id)
                       (herdr-session--nonempty-string-p address)
                       (herdr-session-terminal-key
                        core-id address)))
                 (terminal
                  (and key
                       (herdr-session-terminal-by-key
                        session key)))
                 (binding-status
                  (cond
                   ((not (eq status 'ready)) 'unavailable)
                   ((and key terminal) 'bound)
                   (key 'dangling)
                   (t 'unavailable))))
            (push
             (append reference
                     (list :terminal-key key
                           :status binding-status))
             references)))))
    (nreverse references)))

(defun herdr-session-project (session)
  "Return a read-only M2 Session projection copy."
  (let ((projection
         (list
          :projection-version 1
          :session-id (herdr-session-id session)
          :core
          (list :id (herdr-session-core-id session)
                :name (herdr-session-core-name session)
                :protocol-generation
                (herdr-session-protocol-generation session))
          :routing
          (list :connection-generation
                (herdr-session-connection-generation session)
                :subscription-epoch
                (herdr-session-subscription-epoch session)
                :seq (herdr-session-seq session)
                :state (herdr-session-state session))
          :machines
          (copy-tree
           (herdr-session-machines session) t)
          :terminals
          (mapcar
           (lambda (record)
             (list :key
                   (copy-tree (plist-get record :key) t)
                   :record (copy-tree record t)))
           (herdr-session-terminals session))
          :agents
          (copy-tree (herdr-session-agents session) t)
          :documents
          (mapcar
           (lambda (slot)
             (append
              (herdr-session--document-state-data
               session slot)
              (list
               :shared-model
               (copy-tree
                (herdr-session--document-shared-model
                 session slot)
                t))))
           (herdr-session-documents session))
          :references
          (copy-tree
           (herdr-session-reconcile-documents session) t))))
    (copy-tree projection t)))

(defun herdr-session--publish-projection
    (session &optional context)
  "Publish SESSION's complete projection for Layout."
  (herdr-session--notify
   session 'session-projection
   (herdr-session-project session)
   nil (or context (herdr-session--routing-context session))))

;;;; Async context and lifecycle

(defun herdr-session-context-valid-p
    (session &rest clauses)
  "Validate asynchronous CLAUSES against SESSION.

CLAUSES accepts connection generation, subscription epoch, attach epoch,
address/key and raw Terminal identity for bridge-local stale checks."
  (let* ((address (plist-get clauses :address))
         (key (plist-get clauses :key))
         (terminal
          (cond
           (key (herdr-session-terminal-by-key session key))
           (address
            (herdr-session-terminal session address)))))
    (and
     (or (null
          (plist-member clauses :connection-generation))
         (equal
          (plist-get clauses :connection-generation)
          (herdr-session-connection-generation session)))
     (or (null
          (plist-member clauses :subscription-epoch))
         (equal
          (plist-get clauses :subscription-epoch)
          (herdr-session-subscription-epoch session)))
     (or (null (plist-member clauses :attach-epoch))
         (and terminal
              (equal
               (plist-get clauses :attach-epoch)
               (plist-get terminal :attach-epoch))))
     (or (null
          (plist-member clauses :terminal-identity))
         (and terminal
              (equal
               (plist-get clauses :terminal-identity)
               (herdr-session-terminal-identity terminal))))
     (or (null (plist-member clauses :address))
         terminal)
     (or (null (plist-member clauses :key))
         terminal))))

(defun herdr-session-reserve-attach
    (session terminal-id)
  "Reserve and return a new attach epoch for TERMINAL-ID in SESSION."
  (let ((terminal
         (or (herdr-session-terminal session terminal-id)
             (signal 'herdr-session-registry-error
                     (list "Unknown Herdr terminal"
                           terminal-id)))))
    (let ((epoch
           (1+ (or (plist-get terminal :attach-epoch) 0))))
      (setf (plist-get terminal :attach-epoch) epoch)
      (puthash
       (plist-get terminal :key)
       terminal
       (herdr-session-terminal-registry session))
      epoch)))

(cl-defun herdr-session--handle-doc-reply (session reply)
  "Apply an outstanding document JSON-RPC REPLY, if any.
Return non-nil when REPLY belonged to a Session document request."
  (let* ((request-id
          (herdr-session--json-get reply "id"))
         (entry
          (and
           (integerp request-id)
           (gethash
            request-id
            (herdr-session-pending-document-requests
             session)))))
    (when entry
      (remhash
       request-id
       (herdr-session-pending-document-requests session))
      (let* ((slot (plist-get entry :slot))
             (request (plist-get entry :request))
             (kind (plist-get request :kind))
             (error-object
              (herdr-session--json-get reply "error")))
        (when (eq kind 'doc-get)
          (setf (herdr-session-app-document-read-ticket slot) nil))
        (if error-object
            (if (eq kind 'doc-set)
                (herdr-session-document-set-result
                 session slot
                 (list (cons "error" error-object)) nil nil (plist-get request :write-token))
              (if (herdr-session-machine-available-p
                   session
                   (herdr-session-app-document-machine slot))
                  (setf
                   (herdr-session-app-document-status slot)
                   'error
                   (herdr-session-app-document-loading slot)
                   nil
                   (herdr-session-app-document-last-error slot)
                   (copy-tree error-object t))
                (herdr-session-app-document-mark-unavailable
                 slot error-object))
              (herdr-session--publish-document-state
               session slot))
          (pcase kind
            ('doc-get
             (herdr-session--apply-document-read
              session slot (herdr-session--json-get reply "result")
              nil entry))
            ('doc-set
             (let ((result
                    (herdr-session--json-get
                     reply "result"))
                   (machine
                    (herdr-session-app-document-machine slot)))
               ;; A notification-triggered read may have overtaken this CAS.
               (let ((version (herdr-session--json-get result "version")))
                 (when (and (integerp version)
                            (< version (herdr-session-app-document-version slot)))
                   (cl-return-from herdr-session--handle-doc-reply t)))
               ;; Apply the CAS result without publishing an intermediate
               ;; ready state that still carries the old shared model.
               ;; Raw value and normalized model are updated first; a
               ;; successful write publishes document-loaded only.
               (herdr-session-app-document-apply-set slot result)
               (unless (herdr-session-machine-available-p
                        session machine)
                 (herdr-session-app-document-mark-unavailable
                  slot
                  (or (plist-get
                       (herdr-session-machine
                        session machine)
                       :reason)
                      "machine unavailable")))
               (if (eq (herdr-session-app-document-status slot)
                       'ready)
                   (progn
                     (setf
                      (herdr-session-app-document-raw-value slot)
                      (copy-tree
                       (plist-get request :value) t)
                      (herdr-session-app-document-raw-value-present-p
                       slot)
                      t)
                     (herdr-session--parse-document-slot
                      session slot)
                     (if (eq (herdr-session-app-document-status
                              slot)
                             'ready)
                         (herdr-session--publish-document-loaded
                          session slot nil (or (plist-get request :write-token) t))
                       (herdr-session--publish-document-state
                        session slot)))
                 (herdr-session--publish-document-state
                  session slot)))))))
      t)))

(defun herdr-session-publish-notification
    (session notification-type payload
             &optional correlation-id context)
  "Return a Session notification descriptor for NOTIFICATION-TYPE."
  (unless (and (symbolp notification-type)
               notification-type)
    (signal 'herdr-session-error
            (list "Notification type must be a symbol"
                  notification-type)))
  (list :type 'session/notification
        :source 'session
        :session-id (herdr-session-id session)
        :correlation-id correlation-id
        :payload (list :notification-type notification-type
                       :data payload)
        :context context))

(defun herdr-session-close (session)
  "Close SESSION's transport process without stopping its Core."
  (let ((transport (herdr-session-transport session)))
    (herdr-session-unsubscribe session)
    (when transport
      (herdr-transport-stop transport)))
  (setf (herdr-session-state session) 'disconnected
        (herdr-session-transport session) nil)
  (herdr-session--refresh-model session)
  nil)

(provide 'herdr-session)

;;; herdr-session.el ends here
