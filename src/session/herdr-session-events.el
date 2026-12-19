;;; herdr-session-events.el --- Herdr Session event ingress -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Subscription snapshots, ordered Core notifications, missed recovery,
;; heartbeat observation, event-line framing and Session event ingress.  The
;; module uses the Session record/accessors and Terminal transitions defined by
;; `herdr-session'; it never requires `herdr-session' back.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'herdr-transport)
(require 'herdr-session-terminal)

(declare-function herdr-session--json-object-p "herdr-session" (value))
(declare-function herdr-session--json-get
                  "herdr-session" (object key &optional default))
(declare-function herdr-session--json-has-p
                  "herdr-session" (object key))
(declare-function herdr-session--nonempty-string-p
                  "herdr-session" (value))
(declare-function herdr-session--json-value "herdr-session" (value))
(declare-function herdr-session--mark-degraded
                  "herdr-session" (session reason &optional kind))
(declare-function herdr-session--stale-event
                  "herdr-session" (session &optional terminal))
(declare-function herdr-session--refresh-model "herdr-session" (session))
(declare-function herdr-session--remove-terminal
                  "herdr-session" (session address))
(declare-function herdr-session--notify
                  "herdr-session"
                  (session notification-type payload
                   &optional correlation-id context))
(declare-function herdr-session--validate-event "herdr-session" (session event))
(declare-function herdr-session--sync-core-from-transport
                  "herdr-session" (session))
(declare-function herdr-session--terminal-core-id
                  "herdr-session" (session address))
(declare-function herdr-session--refresh-machines-from-result
                  "herdr-session" (session result))
(declare-function herdr-session-machine-list-failure
                  "herdr-session" (session error))
(declare-function herdr-session-machine-available-p
                  "herdr-session" (session alias))
(declare-function herdr-session--cancel-document-requests
                  "herdr-session" (session &optional reads-only))
(declare-function herdr-session--ensure-document
                  "herdr-session" (session machine name))
(declare-function herdr-session--publish-document-state
                  "herdr-session" (session slot &optional context from-write))
(declare-function herdr-session--request-document-get
                  "herdr-session" (session slot &optional force force-loading previous-read))
(declare-function herdr-session--request-all-documents
                  "herdr-session" (session &optional context))
(declare-function herdr-session--publish-projection
                  "herdr-session" (session &optional context))
(declare-function herdr-session-project "herdr-session" (session))
(declare-function herdr-session-documents "herdr-session" (session))
(declare-function herdr-session-machine
                  "herdr-session" (session alias))
(declare-function herdr-session-reconcile-documents
                  "herdr-session" (session))
(declare-function herdr-session--handle-doc-reply
                  "herdr-session" (session reply))

(defun herdr-session--snapshot-registry
    (session terminals seq)
  "Build a complete replacement registry from TERMINALS at SEQ.
No Session mutation occurs before every Terminal validates."
  (unless (or (null terminals) (vectorp terminals))
    (signal 'herdr-session-snapshot-error
            (list "Snapshot terminals must be an array" terminals)))
  (let ((registry (make-hash-table :test #'equal))
        (index (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal)))
    (dolist (snapshot (append terminals nil))
      (let* ((address
              (herdr-session--json-get snapshot "address"))
             (key
              (and (herdr-session--nonempty-string-p address)
                   (let ((core-id
                          (herdr-session--terminal-core-id
                           session address)))
                     (and
                      core-id
                      (herdr-session-terminal-key
                       core-id address)))))
             (existing
              (and key
                   (herdr-session-terminal-by-key session key)))
             (terminal
              (herdr-session--snapshot-terminal
               session snapshot seq existing)))
        (when (gethash key seen)
          (signal 'herdr-session-snapshot-error
                  (list "Snapshot contains duplicate Terminal key" key)))
        (puthash key t seen)
        (puthash key terminal registry)
        (puthash address key index)
        (puthash (plist-get terminal :unqualified-address)
                 key index)))
    (cons registry index)))

(defun herdr-session--advance-seq (session seq)
  "Advance SESSION to document or related event SEQ when newer."
  (cond
   ((not (and (integerp seq) (>= seq 0))) nil)
   ((<= seq (herdr-session-seq session))
    (herdr-session--stale-event session))
   (t
    (setf (herdr-session-seq session) seq)
    (herdr-session--refresh-model session)
    seq)))

(defun herdr-session-request-resync
    (session reason &optional kind)
  "Request one immediate resubscribe for SESSION after REASON and KIND.
No timer or retry loop is introduced.  A resync port may perform the
effect synchronously; otherwise an active transport is resubscribed now."
  (unless (herdr-session-resync-pending session)
    (setf (herdr-session-resync-pending session) t
          (herdr-session-resync-count session)
          (1+ (herdr-session-resync-count session))
          (herdr-session-last-resync-reason session) reason)
    (herdr-session--mark-degraded
     session reason (or kind 'resync))
    (let* ((context
            (list :connection-generation
                  (herdr-session-connection-generation session)
                  :subscription-epoch
                  (herdr-session-subscription-epoch session)))
           (request
            (append
             (list :kind (or kind 'resync)
                   :reason reason)
             context)))
        (condition-case err
            (cond
             ((herdr-session-resync-port session)
              (funcall (herdr-session-resync-port session)
                       session request))
             ((and (herdr-session-transport session)
                   (herdr-session-subscribed session))
              (herdr-session-reconnect
               session
               (herdr-session-transport session)
               (herdr-session-subscription-params session)
               (herdr-session-subscription-timeout session))))
          (error
           (setf (herdr-session-last-error session) err)))
        request)))

(defun herdr-session--subscription-terminal-in-scope-p
    (session terminal)
  "Return non-nil when TERMINAL matches SESSION's subscription filter."
  (let* ((params (herdr-session-subscription-params session))
         (wanted
          (and params
               (herdr-session--json-get params "terminal")))
         (children-of
          (and params
               (herdr-session--json-get params "children_of")))
         (labels
          (and params
               (herdr-session--json-get params "labels"))))
    (and
     (or (null (herdr-session--nonempty-string-p wanted))
         (equal wanted (plist-get terminal :address)))
     (or (null
          (herdr-session--nonempty-string-p children-of))
         (equal children-of (plist-get terminal :parent)))
     (or (null labels)
         (let (matches)
           (setq matches t)
           (dolist (cell labels)
             (when
                 (not
                  (equal
                   (cdr cell)
                   (cdr
                    (assoc-string
                     (car cell)
                     (plist-get terminal :labels)))))
               (setq matches nil)))
           matches)))))

(defun herdr-session-apply-snapshot
    (session snapshot &optional missed)
  "Transactionally replace SESSION's Terminal facts from SNAPSHOT.
MISSED marks a replacement snapshot received after `missed'.  Documents are
not part of the snapshot and are re-read after commit."
  (unless (herdr-session--json-object-p snapshot)
    (signal 'herdr-session-snapshot-error
            (list "Event snapshot is not an object" snapshot)))
  (let ((seq (herdr-session--json-get snapshot "seq"))
        (terminals
         (herdr-session--json-get snapshot "terminals")))
    (unless (and (integerp seq) (>= seq 0))
      (signal 'herdr-session-snapshot-error
              (list "Event snapshot has invalid seq" seq)))
    (let* ((registry
            (herdr-session--snapshot-registry
             session terminals seq)))
      (setf (herdr-session-terminal-registry session)
            (car registry)
            (herdr-session-terminal-address-index session)
            (cdr registry)
            (herdr-session-seq session) seq
            (herdr-session-last-snapshot-seq session) seq
            (herdr-session-snapshot-count session)
            (1+ (herdr-session-snapshot-count session))
            (herdr-session-state session) 'ready
            (herdr-session-resync-pending session) nil
            (herdr-session-last-transition session)
            (list :kind (if missed 'missed-snapshot 'snapshot)
                  :seq seq
                  :terminal-count
                  (hash-table-count
                   (herdr-session-terminal-registry session)))
            (herdr-session-last-error session) nil)
      ;; Retire all pre-snapshot reads before any observer can reenter.
      (herdr-session--cancel-document-requests session t)
      (when missed
        (setf (herdr-session-missed-count session)
              (1+ (herdr-session-missed-count session))))
      (herdr-session--refresh-model session)
      (let ((context
             (list :connection-generation
                   (herdr-session-connection-generation session)
                   :subscription-epoch
                   (herdr-session-subscription-epoch session))))
        (herdr-session--notify
         session
         'session-snapshot
         (herdr-session-project session)
         nil context)
        (herdr-session--publish-projection session context)
        (herdr-session--request-all-documents session context))
      (herdr-session-terminal-registry session))))

(defun herdr-session-handle-missed (session params)
  "Rebuild SESSION from missed replacement snapshot PARAMS."
  (unless (herdr-session--json-has-p params "terminals")
    (signal 'herdr-session-snapshot-error
            (list "missed notification has no replacement terminals"
                  params)))
  (let ((seq (herdr-session--json-get params "seq")))
    (if (and (integerp seq)
             (< seq (herdr-session-seq session)))
        (herdr-session--stale-event session)
      (herdr-session-apply-snapshot session params t))))

(defun herdr-session--known-terminal-event-p (kind)
  "Return non-nil when KIND is implemented by the Terminal read model."
  (member kind
          '("created" "restarted" "removed"
            "lost" "finished" "status" "turn" "title"
            "labels" "size" "foreground" "keep")))

(defun herdr-session-apply-event (session params)
  "Apply one ordered Terminal event PARAMS through SESSION's event baseline.
Return the changed record, :removed, or nil for stale/malformed events."
  (let* ((seq (herdr-session--json-get params "seq"))
         (address (herdr-session--json-get params "terminal"))
         (kind (herdr-session--json-get params "type"))
         (known
          (herdr-session--known-terminal-event-p kind)))
    (cond
     ((not (and (integerp seq)
                (>= seq 0)
                (herdr-session--nonempty-string-p address)
                (herdr-session--nonempty-string-p kind)))
      (herdr-session--mark-degraded
       session (format "Malformed Terminal event: %S" params)
       'malformed-terminal-event)
      (herdr-session-request-resync
       session
       (format "Malformed Terminal event: %S" params)
       'malformed-terminal-event)
      nil)
     ((<= seq (herdr-session-seq session))
      (herdr-session--stale-event
       session (herdr-session-terminal session address)))
     (t
      ;; EventLines observes a valid envelope's new seq before applying its
      ;; business semantics.  Snapshot baseline remains separate in
      ;; `last-snapshot-seq' and is replaced only by authoritative recovery.
      (setf (herdr-session-seq session) seq)
      (herdr-session--refresh-model session)
      (if (not known)
          (progn
            (herdr-session--mark-degraded
             session (format "Unknown Terminal event type %s" kind)
             'unknown-terminal-event)
            (herdr-session-request-resync
             session
             (format "Unknown Terminal event type %s" kind)
             'unknown-terminal-event)
            nil)
        (let* ((result
                (herdr-session-terminal-apply-event
                 session params))
               (result
                (if (and result (equal kind "labels")
                         (not
                          (herdr-session--subscription-terminal-in-scope-p
                           session result)))
                    (progn
                      (herdr-session--remove-terminal
                       session address)
                      (setf
                       (herdr-session-last-transition session)
                       (list :kind 'labels
                             :terminal
                             (herdr-session--unqualified-address
                              address)
                             :key (plist-get result :key)
                             :filter-removed t
                             :seq seq))
                      nil)
                  result)))
          (cond
           (result result)
           ((and
             (equal kind "labels")
             (plist-get
              (herdr-session-last-transition session)
              :filter-removed))
            (herdr-session--refresh-model session)
            nil)
           (t
            (let ((reason
                   (format "Terminal event %s has no record" kind)))
              (herdr-session-request-resync
               session reason 'missing-terminal-event)
              ;; A synchronous resubscribe attempt may fail and leave its
              ;; intermediate state.  This event remains a missing-record
              ;; recovery until an authoritative snapshot succeeds.
              (unless (eq (herdr-session-state session) 'ready)
                (herdr-session--mark-degraded
                 session reason 'missing-terminal-event)))
            nil))))))))

(defun herdr-session--handle-terminal-notification
    (session params context)
  "Apply Terminal notification PARAMS and publish its transition."
  (let* ((seq (herdr-session--json-get params "seq"))
         (address (herdr-session--json-get params "terminal"))
         (before (herdr-session-seq session))
         (result (herdr-session-apply-event session params)))
    (let ((transition
           (herdr-session-last-transition session)))
      (when (and (integerp seq)
                 (> seq before)
                 (or result
                     (and
                      (eq (plist-get transition :kind) 'labels)
                      (plist-get transition :filter-removed))))
        (let* ((key (plist-get transition :key))
               (agent
                (and (herdr-session-terminal-key-p key)
                     (herdr-session-terminal-agent
                      (herdr-session-terminal-by-key
                       session key)))))
          (herdr-session--notify
           session 'session-terminal-transition
           (list :transition transition
                 :terminal address
                 :key key
                 :record (and (listp result) result)
                 :agent-present (and agent t)
                 :agent (copy-tree agent t)
                 :seq seq
                 :references
                 (herdr-session-reconcile-documents session))
           nil context))
        nil))
    result))

(defun herdr-session--handle-document-event
    (session params)
  "Apply one Core `doc' event PARAMS to SESSION."
  (let* ((data (or (herdr-session--json-get params "data") nil))
         (machine
          (herdr-session--json-value
           (herdr-session--json-get params "machine")))
         (name
          (herdr-session--json-get data "name"))
         (version
          (herdr-session--json-get data "version")))
    (unless (and (herdr-session--nonempty-string-p name)
                 (integerp version)
                 (>= version 0))
      (setf (herdr-session-last-error session)
            (format "Malformed document event: %S" params))
      (setf (herdr-session-state session) 'degraded)
      (herdr-session-request-resync
       session
       (format "Malformed document event: %S" params)
       'malformed-document-event)
      nil)
    (when (and name version)
      (when (and machine
                 (not
                  (plist-get
                   (herdr-session-machine session machine)
                   :core-id)))
        (herdr-session-request-resync
         session
         (format "No permanent machine id for %s" machine)
         'missing-machine-id))
      (let* ((slot
              (herdr-session--ensure-document
               session machine name))
             (pending (herdr-session-app-document-read-ticket slot)))
        (setf (herdr-session-last-document-event-version session)
              version)
        (herdr-session-app-document-mark-dirty slot version)
        (when pending
          (setf (herdr-session-app-document-loading slot) t))
        (if (herdr-session-machine-available-p session machine)
            (progn
              (herdr-session--publish-document-state session slot)
              ;; A write can remain unanswered even after recovery reads
              ;; expire.  Only another read can cover this invalidation.
              (unless (or pending (herdr-session-app-document-read-ticket slot))
                (herdr-session--request-document-get session slot t)))
          (herdr-session-app-document-mark-unavailable
           slot
           (or (plist-get
                (herdr-session-machine session machine)
                :reason)
               "machine unavailable"))
          (herdr-session--publish-document-state session slot))
        (herdr-session--refresh-model session)
        slot))))

(defun herdr-session-handle-notification
    (session message &optional context)
  "Process one parsed JSON-RPC notification MESSAGE in SESSION.
CONTEXT can carry connection generation and subscription epoch."
  (let* ((generation
          (plist-get context :connection-generation))
         (epoch (plist-get context :subscription-epoch))
         (valid
          (herdr-session-context-valid-p
           session
           :connection-generation generation
           :subscription-epoch epoch)))
    (if (not valid)
        (herdr-session--stale-event session)
      (let* ((method (herdr-session--json-get message "method"))
             (params
              (or (herdr-session--json-get message "params") nil))
             (kind
              (herdr-session--json-get params "type")))
        (pcase method
          ("event"
           (cond
            ((equal kind "doc")
             (let ((seq
                    (herdr-session--json-get params "seq")))
               (cond
                ((not (and (integerp seq) (>= seq 0)))
                 (herdr-session-request-resync
                  session
                  (format
                   "Malformed document event without legal seq: %S"
                   params)
                  'malformed-document-event)
                 nil)
                ((herdr-session--advance-seq session seq)
                 (herdr-session--handle-document-event
                  session params)
                 nil)
                (t nil))))
            ((herdr-session--json-get params "terminal")
             (herdr-session--handle-terminal-notification
              session params context))
            (t
             (if (herdr-session--advance-seq
                  session
                  (herdr-session--json-get params "seq"))
                 (progn
                   (herdr-session--mark-degraded
                    session
                    (format "Unknown Session event %S" params)
                    'unknown-session-event)
                   (herdr-session-request-resync
                    session
                    (format "Unknown Session event %S" params)
                    'unknown-session-event))
               nil))))
          ("missed"
           (herdr-session-handle-missed session params))
          ("heartbeat"
           (let ((seq
                  (herdr-session--json-get params "seq")))
             (setf (herdr-session-last-heartbeat-seq session) seq)
             (herdr-session--refresh-model session)
             seq))
          (_
           (setf (herdr-session-last-transition session)
                 (list :kind 'ignored :method method))
           nil))))))

(defun herdr-session--recover-event-error (session err kind)
  "Recover SESSION after event ingress ERR of KIND.
Return the original error form for the Transport callback boundary."
  (setf (herdr-session-last-error session)
        (error-message-string err))
  (herdr-session-request-resync
   session (error-message-string err) kind)
  ;; An immediate resubscribe may itself fail.  Keep the recovery source
  ;; degraded rather than exposing its intermediate subscribing state.
  (unless (eq (herdr-session-state session) 'ready)
    (herdr-session--mark-degraded
     session (error-message-string err) kind))
  err)

(defun herdr-session--consume-event-lines (session context)
  "Consume complete event lines in SESSION under CONTEXT.
Return the first ingress error after recovering and draining later complete
lines, or nil when every line was handled."
  (let (pending first-error)
    ;; Dispatch can reenter and consume queued lines or append a fragment.
    ;; A replacement subscription owns its own input.
    (while (and (apply #'herdr-session-context-valid-p session context)
                (setq pending (herdr-session-event-buffer session))
                (string-match "\n" pending))
      (let* ((at (match-beginning 0))
             (line (substring pending 0 at))
             message)
        ;; Commit framing progress before parsing so one bad complete line can
        ;; never trap the buffer in front of later lines.
        (setf (herdr-session-event-buffer session) (substring pending (1+ at)))
        (unless (string-empty-p (string-trim line))
          (condition-case err
              (progn
                (setq message
                      (json-parse-string
                       (if (multibyte-string-p line)
                           line
                         (decode-coding-string line 'utf-8))
                       :object-type 'alist
                       :array-type 'array
                       :null-object :null
                       :false-object :false))
                (when message
                  (herdr-session-handle-notification
                   session message context)))
            (error
             (unless first-error
               (setq first-error err))
             (herdr-session--recover-event-error
              session err
              (if message
                  'event-apply-error
                'malformed-event-json)))))))
    first-error))

(defun herdr-session-consume-frame (session transport frame)
  "Consume one event-channel FRAME from TRANSPORT in SESSION."
  (let ((kind (plist-get frame :kind-name))
        (context (plist-get frame :context)))
    (cond
     ((not (apply #'herdr-session-context-valid-p session context))
      (herdr-session--stale-event session))
     ((eq kind 'lost)
      (herdr-session-transport-lost session (plist-get frame :reason)))
     ((eq kind 'data)
      (let ((payload (plist-get frame :payload)))
        (setf (herdr-session-event-buffer session)
              (concat
               (herdr-session-event-buffer session)
               payload))
        (let ((ingress-error
               (herdr-session--consume-event-lines
                session context)))
          (condition-case nil
              (herdr-transport-send-credit
               transport
               (plist-get frame :channel)
               (length payload))
            (error nil))
          (when ingress-error
            ;; Preserve the diagnostic expected by Transport consumers while
            ;; keeping the recovery error inside Session's callback.
            (when (herdr-transport-p transport)
              (setf (herdr-transport-callback-error transport)
                    ingress-error)))))))))

(defun herdr-session-unsubscribe (session)
  "Stop SESSION's event subscription without closing its Core."
  (herdr-session--cancel-document-requests session)
  (when (and (herdr-session-transport session)
             (herdr-session-event-channel session))
    (herdr-transport-unregister-channel
     (herdr-session-transport session)
     (herdr-session-event-channel session)))
  (setf (herdr-session-event-channel session) nil
        (herdr-session-subscribed session) nil
        (herdr-session-event-buffer session) "")
  nil)

(defun herdr-session-mark-subscription-failure (session err)
  "Mark SESSION degraded after subscription attempt failure ERR.
Clean up partial subscription state, retain canonical facts and documents,
and keep resync pending for the App supervisor.  Return nil."
  (condition-case nil
      (herdr-session-unsubscribe session)
    (error nil))
  (setf (herdr-session-resync-pending session) t)
  (herdr-session--mark-degraded
   session
   (if (stringp err) err (error-message-string err))
   'subscription-failure)
  nil)

(defun herdr-session--default-subscribe-params (params)
  "Return subscription PARAMS that receive Terminal and doc events."
  (cond
   ((null params) nil)
   ((and (listp params)
         (assoc-string "docs" params))
    params)
   ((and (listp params)
         (or (assoc-string "terminal" params)
             (assoc-string "children_of" params)
             (assoc-string "labels" params)))
    (append
     params
     '(("docs" . ["herdr-app"]))))
   (t params)))

(defun herdr-session--refresh-machine-routes
    (session transport timeout)
  "Refresh permanent machine ids for SESSION from TRANSPORT.
A failed machine-list call retains existing routes and records the error."
  (condition-case err
      (herdr-session--refresh-machines-from-result
       session
       (herdr-transport-call
        transport "machine.list"
        nil
        timeout))
    (error
     (herdr-session-machine-list-failure session err)
     nil)))

(defun herdr-session-subscribe
    (session transport &optional params timeout)
  "Subscribe SESSION to Core events through TRANSPORT.
PARAMS are completed with `docs: [\"herdr-app\"]' when they select
Terminals.  Apply the snapshot transactionally before registering the event
Channel with subscription epoch context."
  (unless (herdr-transport-p transport)
    (signal 'herdr-session-error
            (list "events.subscribe requires a Herdr transport"
                  transport)))
  (herdr-session-unsubscribe session)
  (let ((epoch (1+ (herdr-session-subscription-epoch session))))
    (setf (herdr-session-subscription-epoch session) epoch
          (herdr-session-subscription-params session) params
          (herdr-session-subscription-timeout session) timeout
          (herdr-session-transport session) transport
          (herdr-session-connection-generation session)
          (herdr-transport-connection-generation transport)
          (herdr-session-state session) 'subscribing
          (herdr-session-last-error session) nil)
    (herdr-session--sync-core-from-transport session)
    (let* ((params
            (herdr-session--default-subscribe-params params))
           (result
            (herdr-transport-call
             transport "events.subscribe" (or params nil)
             (or timeout 15)))
           (channel
            (herdr-session--json-get result "channel")))
      (unless (and (integerp channel) (> channel 0))
        (signal 'herdr-session-event-error
                (list "events.subscribe returned no stream channel"
                      channel result)))
      (herdr-session--refresh-machine-routes
       session transport (or timeout 15))
      (herdr-session-apply-snapshot session result nil)
      (let ((context
             (list :connection-generation
                   (herdr-session-connection-generation session)
                   :subscription-epoch epoch)))
        (setf (herdr-session-event-channel session) channel
              (herdr-session-subscribed session) t
              (herdr-session-state session) 'ready)
        (herdr-transport-register-channel
         transport channel
         (lambda (current-transport frame)
           (if (eq (plist-get frame :kind-name) 'lost)
               (herdr-session-consume-frame
                session current-transport
                (plist-put frame :context context))
             (herdr-session-consume-frame
              session current-transport
              (plist-put (copy-sequence frame) :context context))))
         t))
      (herdr-session--refresh-model session)
      result)))

(defun herdr-session-reconnect
    (session transport &optional params timeout)
  "Reconnect SESSION through TRANSPORT and fetch a fresh snapshot.
Terminal and document slots remain until the new facts commit."
  (herdr-session-unsubscribe session)
  (setf (herdr-session-connection-generation session)
        (herdr-transport-connection-generation transport)
        (herdr-session-state session) 'reconnecting
        (herdr-session-event-buffer session) "")
  (herdr-session-subscribe session transport params timeout))

(defun herdr-session-transport-lost (session reason)
  "Mark SESSION lost with REASON while retaining read models."
  (herdr-session--cancel-document-requests session)
  (setf (herdr-session-state session) 'lost
        (herdr-session-event-channel session) nil
        (herdr-session-subscribed session) nil
        (herdr-session-event-buffer session) ""
        (herdr-session-last-error session) reason)
  (let ((local (herdr-session-machine session nil)))
    (when local
      (setf (plist-get local :state) 'unavailable
            (plist-get local :connection-state) 'disconnected
            (plist-get local :reason) reason)))
  (dolist (slot (herdr-session-documents session))
    (herdr-session-app-document-mark-unavailable slot reason))
  (herdr-session--refresh-model session)
  (let ((context
         (list :connection-generation
               (herdr-session-connection-generation session)
               :subscription-epoch
               (herdr-session-subscription-epoch session))))
    (dolist (slot (herdr-session-documents session))
      (herdr-session--publish-document-state
       session slot context))
    (herdr-session--notify
     session 'connection-lost
     (list :reason reason
           :connection-generation
           (herdr-session-connection-generation session)
           :subscription-epoch
           (herdr-session-subscription-epoch session))
     nil context))
  reason)

(defun herdr-session--submit-transport-message (session payload context)
  "Process transport-message PAYLOAD in SESSION under CONTEXT."
  (let ((reply (and (listp payload) (plist-get payload :reply))))
    (cond
     ((and reply (herdr-session--handle-doc-reply session reply))
      t)
     (reply
      (herdr-session-handle-notification
       session reply context))
     ((listp payload)
      (herdr-session-handle-notification session payload context))
     (t nil))))

(cl-defun herdr-session-submit-event (session event)
  "Submit control EVENT to SESSION and return a reducer result."
  (herdr-session--validate-event session event)
  (let* ((type (plist-get event :type))
         (payload (plist-get event :payload))
         (context (plist-get event :context)))
    (when (memq type '(transport/message transport/closed transport/error))
      ;; Before the first subscription only Transport knows the generation.
      (let ((generation (plist-get payload :generation)))
        (when (and (> (herdr-session-connection-generation session) 0)
                   (or (and generation
                            (/= generation (herdr-session-connection-generation session)))
                       (not (apply #'herdr-session-context-valid-p session context))))
          (herdr-session--stale-event session)
          (cl-return-from herdr-session-submit-event
            (list :state (herdr-session-state session) :effects nil)))
        (unless context
          (when generation (setq context (list :connection-generation generation))))))
    ;; Channel zero also carries poll replies and retired requests.
    ;; Only replies still owned by Session are Session events.
    (when (eq type 'transport/message)
      (let ((id (herdr-session--json-get (plist-get payload :reply) "id")))
        (when (and (integerp id)
                   (not (gethash id (herdr-session-pending-document-requests session))))
          (cl-return-from herdr-session-submit-event
            (list :state (herdr-session-state session) :effects nil)))))
    (setf (herdr-session-last-event session) event)
    (pcase type
      ('transport/message
       (herdr-session--submit-transport-message session payload context))
      ((or 'transport/closed 'transport/error)
       (herdr-session-transport-lost
        session (or (plist-get payload :reason) "Core connection closed")))
      ('bridge/lifecycle
       (herdr-session--notify
        session 'bridge-lifecycle payload (plist-get event :correlation-id) context))))
  (list :state (herdr-session-state session) :effects nil))

(defun herdr-session-dispatch (session event)
  "Dispatch EVENT through the SESSION public ingress."
  (herdr-session-submit-event session event))

(provide 'herdr-session-events)

;;; herdr-session-events.el ends here
