;;; herdr-session-terminal.el --- Exact Herdr Terminal read model -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Pure Terminal keying and transition semantics for the Session read model.
;; This module does not own subscriptions, event sequencing, document slots or
;; UI.  `herdr-session' defines the Session record/accessors first, then loads
;; this module; this file never requires `herdr-session' back.

;;; Code:

(require 'cl-lib)

(declare-function herdr-session--json-object-p "herdr-session" (value))
(declare-function herdr-session--json-get
                  "herdr-session" (object key &optional default))
(declare-function herdr-session--json-has-p
                  "herdr-session" (object key))
(declare-function herdr-session--json-set
                  "herdr-session" (object key value))
(declare-function herdr-session--json-remove
                  "herdr-session" (object key))
(declare-function herdr-session--nonempty-string-p
                  "herdr-session" (value))
(declare-function herdr-session--state-symbol
                  "herdr-session" (value &optional default))
(declare-function herdr-session--json-value "herdr-session" (value))
(declare-function herdr-session--mark-degraded
                  "herdr-session" (session reason &optional kind))
(declare-function herdr-session--refresh-model "herdr-session" (session))
(declare-function herdr-session--terminal-core-id
                  "herdr-session" (session address))

(defun herdr-session--unqualified-address (address)
  "Return ADDRESS without a leading machine alias."
  (if (and (stringp address)
           (string-match "\\`[^/]+/\\(.+\\)\\'" address))
      (match-string 1 address)
    address))

(defun herdr-session--created-ms (data)
  "Return DATA's created_ms incarnation timestamp."
  (let ((created (herdr-session--json-get data "created_ms")))
    (unless (eq created :null) created)))

(defun herdr-session-terminal-key (core-id address)
  "Return the stable Terminal key for CORE-ID and ADDRESS."
  (unless (and (herdr-session--nonempty-string-p core-id)
               (herdr-session--nonempty-string-p address))
    (signal 'herdr-session-registry-error
            (list "Terminal key requires Core id and address"
                  core-id address)))
  (list :core-id core-id
        :address (herdr-session--unqualified-address address)))

(defun herdr-session-terminal-key-p (value)
  "Return non-nil when VALUE has the stable Terminal key shape."
  (and (listp value)
       (herdr-session--nonempty-string-p
        (plist-get value :core-id))
       (herdr-session--nonempty-string-p
        (plist-get value :address))))

(defun herdr-session--availability (state pid reason)
  "Return Terminal availability from STATE, PID and REASON."
  (cond
   ((eq state 'finished) 'finished)
   ((and (null pid)
         (herdr-session--nonempty-string-p reason))
    (if (equal reason "spawn_pending")
        'unavailable
      'lost))
   (t 'available)))

(defun herdr-session--snapshot-terminal
    (session snapshot seq &optional existing)
  "Create an exact Terminal record from SNAPSHOT at SEQ.
EXISTING supplies local attach incarnation state for the same stable key.
Terminal `identity' and `created_ms' remain facts, never the key."
  (unless (herdr-session--json-object-p snapshot)
    (signal 'herdr-session-snapshot-error
            (list "Terminal snapshot is not an object" snapshot)))
  (let* ((address (herdr-session--json-get snapshot "address"))
         (core-id
          (herdr-session--terminal-core-id session address)))
    (unless (herdr-session--nonempty-string-p core-id)
      (signal 'herdr-session-snapshot-error
              (list "Session has no Core id for Terminal key" snapshot)))
    (unless (herdr-session--nonempty-string-p address)
      (signal 'herdr-session-snapshot-error
              (list "Terminal snapshot lacks a stable address" snapshot)))
    (let* ((key
            (herdr-session-terminal-key core-id address))
           (state
            (herdr-session--state-symbol
             (herdr-session--json-get snapshot "state") 'live))
           (pid
            (herdr-session--json-value
             (herdr-session--json-get snapshot "pid")))
           (reason
            (herdr-session--json-value
             (herdr-session--json-get snapshot "reason")))
           (created
            (herdr-session--created-ms snapshot)))
      (list :key key
            :core-id core-id
            :address address
            :unqualified-address
            (herdr-session--unqualified-address address)
            :name
            (herdr-session--json-value
             (herdr-session--json-get snapshot "name"))
            :state state
            :availability
            (herdr-session--availability state pid reason)
            :lifecycle-phase
            (if (eq state 'finished) 'finished 'current)
            :reason reason
            :exit-code
            (herdr-session--json-value
             (herdr-session--json-get snapshot "exit_code"))
            :signal
            (herdr-session--json-value
             (herdr-session--json-get snapshot "signal"))
            :pid pid
            :cwd
            (herdr-session--json-value
             (herdr-session--json-get snapshot "cwd"))
            :foreground
            (herdr-session--json-value
             (herdr-session--json-get snapshot "foreground"))
            :cols
            (herdr-session--json-value
             (herdr-session--json-get snapshot "cols"))
            :rows
            (herdr-session--json-value
             (herdr-session--json-get snapshot "rows"))
            :title
            (herdr-session--json-value
             (herdr-session--json-get snapshot "title"))
            :labels
            (herdr-session--json-value
             (herdr-session--json-get snapshot "labels"))
            :status
            (herdr-session--json-value
             (herdr-session--json-get snapshot "status"))
            :status-ms
            (herdr-session--json-value
             (herdr-session--json-get snapshot "status_ms"))
            :records
            (herdr-session--json-value
             (herdr-session--json-get snapshot "records"))
            :reported
            (herdr-session--json-value
             (herdr-session--json-get snapshot "reported"))
            :turn
            (herdr-session--json-value
             (herdr-session--json-get snapshot "turn"))
            :turn-state nil
            :parent
            (herdr-session--json-value
             (herdr-session--json-get snapshot "parent"))
            :created-ms created
            :finished-ms
            (herdr-session--json-value
             (herdr-session--json-get snapshot "finished_ms"))
            :keep
            (herdr-session--json-value
             (herdr-session--json-get snapshot "keep"))
            :argv
            (herdr-session--json-value
             (herdr-session--json-get snapshot "argv"))
            :screen
            (herdr-session--json-value
             (herdr-session--json-get snapshot "screen"))
            :template
            (herdr-session--json-value
             (herdr-session--json-get snapshot "template"))
            :first-message
            (herdr-session--json-value
             (herdr-session--json-get snapshot "first_message"))
            :notify
            (herdr-session--json-value
             (herdr-session--json-get snapshot "notify"))
            :die-with-parent
            (herdr-session--json-value
             (herdr-session--json-get snapshot "die_with_parent"))
            :rm
            (herdr-session--json-value
             (herdr-session--json-get snapshot "rm"))
            :submit
            (herdr-session--json-value
             (herdr-session--json-get snapshot "submit"))
            :stop
            (herdr-session--json-value
             (herdr-session--json-get snapshot "stop"))
            :paste-gap-ms
            (herdr-session--json-value
             (herdr-session--json-get snapshot "paste_gap_ms"))
            :attach-epoch
            (or (plist-get existing :attach-epoch) 0)
            :last-seq seq
            :raw (copy-tree snapshot t)))))

(defun herdr-session-terminals (session)
  "Return SESSION's Terminal records in stable key order."
  (let (records)
    (maphash
     (lambda (_key record) (push record records))
     (herdr-session-terminal-registry session))
    (sort records
          (lambda (left right)
            (let ((left-key (plist-get left :key))
                  (right-key (plist-get right :key)))
              (or
               (string< (or (plist-get left-key :core-id) "")
                        (or (plist-get right-key :core-id) ""))
               (and
                (equal (plist-get left-key :core-id)
                       (plist-get right-key :core-id))
                (string< (or (plist-get left-key :address) "")
                         (or (plist-get right-key :address) "")))))))))

(defun herdr-session-terminal-by-key (session key)
  "Return SESSION's Terminal record for stable KEY."
  (and (herdr-session-terminal-key-p key)
       (gethash key (herdr-session-terminal-registry session))))

(defun herdr-session-terminal (session terminal-id)
  "Return SESSION's Terminal for TERMINAL-ID.

TERMINAL-ID may be a stable key plist or a Core address string.  Addresses
are only a lookup convenience inside the current Core scope."
  (cond
   ((herdr-session-terminal-key-p terminal-id)
    (herdr-session-terminal-by-key session terminal-id))
   ((stringp terminal-id)
    (let ((key
           (gethash terminal-id
                    (herdr-session-terminal-address-index
                     session))))
      (and key
           (gethash key
                    (herdr-session-terminal-registry
                     session)))))
   (t nil)))

(defun herdr-session--index-terminal (session terminal)
  "Add TERMINAL to SESSION's registry and address index."
  (let ((key (plist-get terminal :key))
        (address (plist-get terminal :address)))
    (puthash key terminal
             (herdr-session-terminal-registry session))
    (puthash address key
             (herdr-session-terminal-address-index session))
    (puthash (plist-get terminal :unqualified-address) key
             (herdr-session-terminal-address-index session)))
  terminal)

(defun herdr-session--remove-terminal (session address)
  "Remove Terminal ADDRESS from SESSION and return its stable key."
  (let ((key
         (gethash address
                  (herdr-session-terminal-address-index session))))
    (when key
      (let ((record
             (gethash key
                      (herdr-session-terminal-registry session))))
        (remhash key
                 (herdr-session-terminal-registry session))
        (remhash (plist-get record :address)
                 (herdr-session-terminal-address-index session))
        (remhash (plist-get record :unqualified-address)
                 (herdr-session-terminal-address-index session))))
    key))

(defun herdr-session-terminal-state (terminal)
  "Return TERMINAL's exact Core lifecycle state."
  (and (listp terminal) (plist-get terminal :state)))

(defun herdr-session-terminal-status-word (terminal)
  "Return TERMINAL's exact status word, or nil when it has none.
A string status is its own word.  An object status uses its `state' field.
Only a non-empty string is a valid word."
  (let ((status
         (and (listp terminal) (plist-get terminal :status))))
    (cond
     ((herdr-session--nonempty-string-p status) status)
     ((herdr-session--json-object-p status)
      (let ((word
             (herdr-session--json-get status "state")))
        (and (herdr-session--nonempty-string-p word) word)))
     (t nil))))

(defun herdr-session-terminal-agent (terminal)
  "Return TERMINAL's read-only Agent view, or nil.
Agent identity is the Terminal stable key.  Only a live Terminal with a
valid status word produces an Agent."
  (let ((status-word
         (herdr-session-terminal-status-word terminal))
        (state
         (and (listp terminal) (plist-get terminal :state))))
    (when (and (eq state 'live) status-word)
      (list :key
            (copy-tree (plist-get terminal :key) t)
            :terminal-address
            (plist-get terminal :address)
            :status
            (copy-tree (plist-get terminal :status) t)
            :status-word status-word
            :status-ms
            (plist-get terminal :status-ms)
            :turn
            (plist-get terminal :turn)
            :turn-state
            (plist-get terminal :turn-state)
            :labels
            (copy-tree (plist-get terminal :labels) t)
            :title
            (plist-get terminal :title)
            :cwd
            (plist-get terminal :cwd)
            :terminal-state state))))

(defun herdr-session-agents (session)
  "Return SESSION's read-only Agents in stable Terminal key order."
  (delq nil
        (mapcar #'herdr-session-terminal-agent
                (herdr-session-terminals session))))

(defun herdr-session-terminal-availability (terminal)
  "Return TERMINAL's derived availability."
  (and (listp terminal) (plist-get terminal :availability)))

(defun herdr-session-terminal-identity (terminal)
  "Return TERMINAL's raw `TERM_PROGRAM' identity fact.

This value never identifies a Terminal record."
  (herdr-session--json-get
   (and (listp terminal) (plist-get terminal :raw))
   "identity"))

(defun herdr-session--record-from-raw
    (session raw seq existing &optional phase)
  "Recompute TERMINAL common fields from RAW with SEQ and EXISTING.
PHASE supplies the latest local lifecycle transition."
  (let* ((snapshot
          (herdr-session--snapshot-terminal
           session raw seq existing))
         (snapshot
          (plist-put snapshot :lifecycle-phase
                     (or phase
                         (plist-get snapshot :lifecycle-phase)))))
    snapshot))

(defun herdr-session--apply-event-fields
    (session record kind data seq)
  "Apply standard incremental KIND and DATA to RECORD.
USUAL fields are read from the exact Core event envelope."
  (let* ((key (plist-get record :key))
         (raw (copy-tree (plist-get record :raw) t))
         state pid reason)
    (when (member kind '("lost" "finished"))
      (dolist (field
               '(("reason" . "reason")
                 ("exit_code" . "exit_code")
                 ("signal" . "signal")
                 ("finished_ms" . "finished_ms")))
        (when (herdr-session--json-has-p data (car field))
          (setf (alist-get (cdr field) raw nil nil #'equal)
                (copy-tree
                 (herdr-session--json-get data (car field)) t)))))
    (when (member kind '("status" "turn" "title" "labels" "size"
                         "foreground" "keep"))
      (dolist (field
               '(("status" . "status")
                 ("records" . "records")
                 ("reported" . "reported")
                 ("status_ms" . "status_ms")
                 ("turn" . "turn")
                 ("title" . "title")
                 ("labels" . "labels")
                 ("cols" . "cols")
                 ("rows" . "rows")
                 ("foreground" . "foreground")
                 ("keep" . "keep")))
        (when (herdr-session--json-has-p data (car field))
          (setf (alist-get (cdr field) raw nil nil #'equal)
                (copy-tree
                 (herdr-session--json-get data (car field)) t)))))
    (when (equal kind "foreground")
      (setf (alist-get "foreground" raw nil nil #'equal)
            (if (eq data :null)
                :null
              (copy-tree data t))))
    (when (and (equal kind "status")
               (not (herdr-session--json-has-p data "status_ms")))
      (let ((previous-status-ms
             (plist-get record :status-ms)))
        (when previous-status-ms
          (setf (alist-get "status_ms" raw nil nil #'equal)
                previous-status-ms))))
    (when (equal kind "turn")
      (when (herdr-session--json-has-p data "turn")
        (setf (alist-get "turn" raw nil nil #'equal)
              (herdr-session--json-get data "turn"))))
    (when (equal kind "finished")
      (setq raw (herdr-session--json-set raw "state" "finished"))
      (setq raw (herdr-session--json-remove raw "foreground")))
    (when (equal kind "lost")
      (setq raw (herdr-session--json-set raw "state" "live"))
      (setq raw (herdr-session--json-set raw "pid" :null))
      (setq raw (herdr-session--json-remove raw "foreground")))
    (setq state
          (herdr-session--state-symbol
           (herdr-session--json-get raw "state")
           (plist-get record :state))
          pid
          (herdr-session--json-value
           (herdr-session--json-get raw "pid"))
          reason
          (herdr-session--json-value
           (herdr-session--json-get raw "reason")))
    (let ((next
           (herdr-session--record-from-raw
            session raw seq record (intern kind))))
      (setf (plist-get next :availability)
            (herdr-session--availability state pid reason))
      (when (equal kind "turn")
        (setq next
              (plist-put
               next :turn-state
               (herdr-session--json-value
                (herdr-session--json-get data "state")))))
      (unless (equal kind "turn")
        (setq next
              (plist-put next :turn-state
                         (plist-get record :turn-state))))
      (plist-put next :key key)
      next)))

(defun herdr-session--snapshot-object-with-address
    (address data)
  "Return DATA with Terminal ADDRESS filled in."
  (let ((copy
         (copy-tree
          (if (herdr-session--json-object-p data) data nil)
          t)))
    (unless (herdr-session--json-get copy "address")
      (setq copy
            (cons (cons "address" address) copy)))
    copy))

(defun herdr-session-terminal-apply-event (session params)
  "Apply one validated Terminal event PARAMS to SESSION.
Return the changed record, :removed, or nil for an invalid/unknown event.
Subscription sequence and stale rejection are owned by
`herdr-session-events'."
  (let* ((seq (herdr-session--json-get params "seq"))
         (address (herdr-session--json-get params "terminal"))
         (kind (herdr-session--json-get params "type"))
         (data (or (herdr-session--json-get params "data") nil))
         (record
          (and (herdr-session--nonempty-string-p address)
               (herdr-session-terminal session address))))
    (cond
     ((not (and (integerp seq)
                (>= seq 0)
                (herdr-session--nonempty-string-p address)
                (herdr-session--nonempty-string-p kind)))
      (herdr-session--mark-degraded
       session (format "Malformed Terminal event: %S" params)
       'malformed-terminal-event))
     ((equal kind "removed")
      (if (not record)
          (herdr-session--mark-degraded
           session
           (format "Terminal event removed has no current record %s"
                   address)
           'missing-terminal-event)
        (herdr-session--remove-terminal session address)
        (setf (herdr-session-last-transition session)
              (list :kind 'removed
                    :terminal
                    (herdr-session--unqualified-address address)
                    :seq seq))
        (herdr-session--refresh-model session)
        :removed))
     ((member kind '("created" "restarted"))
      (let* ((raw
              (if (and (herdr-session--json-object-p data)
                       (herdr-session--nonempty-string-p
                        (herdr-session--json-get data "address")))
                  (copy-tree data t)
                (cons
                 (cons "address" address)
                 (if (herdr-session--json-object-p data)
                     (copy-tree data t)
                   nil))))
             (terminal
              (herdr-session--record-from-raw
               session raw seq record
               (intern kind)))
             (terminal
              (if (equal kind "restarted")
                  (plist-put
                   terminal :attach-epoch
                   (1+ (or (and record
                                 (plist-get record :attach-epoch))
                           0)))
                terminal)))
        (when-let* ((old
                     (herdr-session-terminal-by-key
                      session (plist-get terminal :key))))
          (when (equal (plist-get old :address)
                       (plist-get terminal :address))
            (herdr-session--remove-terminal
             session (plist-get old :address))))
        (herdr-session--index-terminal session terminal)
        (setf (herdr-session-last-transition session)
              (list :kind (intern kind)
                    :terminal
                    (plist-get terminal :unqualified-address)
                    :key (plist-get terminal :key)
                    :seq seq))
        (herdr-session--refresh-model session)
        terminal))
     ((equal kind "labels")
      (when-let* ((full-record
                   (herdr-session--json-get data "record")))
        (setq record
              (herdr-session--snapshot-terminal
               session full-record seq record)))
      (let ((updated
             (herdr-session--apply-event-fields
              session record kind data seq)))
        (herdr-session--remove-terminal session address)
        (herdr-session--index-terminal session updated)
        (setf (herdr-session-last-transition session)
              (list :kind 'labels
                    :terminal
                    (plist-get updated :unqualified-address)
                    :key (plist-get updated :key)
                    :seq seq))
        (herdr-session--refresh-model session)
        updated))
     ((member kind
              '("lost" "finished" "status" "turn" "title" "size"
                "foreground" "keep"))
      (if (not record)
          (herdr-session--mark-degraded
           session
           (format "Terminal event %s has no current record %s"
                   kind address)
           'missing-terminal-event)
        (let ((updated
               (herdr-session--apply-event-fields
                session record kind data seq)))
          (puthash (plist-get updated :key) updated
                   (herdr-session-terminal-registry session))
          (setf (herdr-session-last-transition session)
                (list :kind (intern kind)
                      :terminal
                      (plist-get updated :unqualified-address)
                      :key (plist-get updated :key)
                      :availability
                      (plist-get updated :availability)
                      :seq seq))
          (herdr-session--refresh-model session)
          updated)))
     (t
      (herdr-session--mark-degraded
       session (format "Unknown Terminal event type %s" kind)
       'unknown-terminal-event)))))

(provide 'herdr-session-terminal)

;;; herdr-session-terminal.el ends here
