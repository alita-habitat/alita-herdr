;;; herdr-runtime.el --- Herdr serial runtime and effect seam -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; The runtime owns the control-plane queue, serial drain loop, state commit
;; seam and typed-effect execution.  Layers own their records; the runtime only
;; calls commit functions registered by the composition root.

;;; Code:

(require 'cl-lib)
(require 'herdr-event)

(define-error 'herdr-runtime-error "Herdr runtime error")
(define-error 'herdr-runtime-singleton-error
  "A Herdr runtime is already active"
  'herdr-runtime-error)
(define-error 'herdr-runtime-recursive-drain
  "Recursive Herdr runtime drain is forbidden"
  'herdr-runtime-error)
(define-error 'herdr-runtime-unregistered
  "Herdr runtime seam is not registered"
  'herdr-runtime-error)
(define-error 'herdr-runtime-duplicate-registration
  "Duplicate Herdr runtime registration"
  'herdr-runtime-error)

(defconst herdr-runtime-state-owners
  '(transport session terminal-engine bridge layout)
  "Canonical state owners accepted by the runtime commit seam.")

(defconst herdr-runtime-dispatch-owners
  (cons 'runtime herdr-runtime-state-owners)
  "Allowed dispatch targets, including the runtime control boundary.")

(cl-defstruct (herdr-runtime (:constructor herdr-runtime--make))
  id
  session-id
  queue
  draining
  drain-count
  next-event-id
  dispatches
  state-committers
  local-effects
  ports
  bindings
  seen-event-ids
  errors
  last-result)

(defvar herdr-runtime-error-hook nil
  "Hook run after the runtime isolates a dispatch or effect error.

Each function receives two arguments: the runtime and an error plist.")

(defvar herdr-runtime--active nil
  "The one active production runtime, or nil.")

(defun herdr-runtime-create (&optional id session-id)
  "Create an unregistered runtime named ID for logical SESSION-ID.

Factory access is public so isolated contract tests can construct a
runtime.  Production code must use `herdr-runtime-initialize'."
  (let ((runtime (herdr-runtime--make
                  :id (or id (gensym "herdr-runtime-"))
                  :session-id session-id
                  :queue nil
                  :draining nil
                  :drain-count 0
                  :next-event-id 1
                  :dispatches nil
                  :state-committers nil
                  :local-effects nil
                  :ports nil
                  :bindings nil
                  :seen-event-ids (make-hash-table :test #'eql)
                  :errors nil
                  :last-result nil)))
    runtime))

(defun herdr-runtime-initialize (&optional session-id)
  "Create the single production runtime for SESSION-ID.

Signal `herdr-runtime-singleton-error' if another runtime is active."
  (when herdr-runtime--active
    (signal 'herdr-runtime-singleton-error
            (list "Stop the active Herdr runtime before initializing another")))
  (let ((runtime (herdr-runtime-create nil session-id)))
    (setq herdr-runtime--active runtime)
    runtime))

(defun herdr-runtime-active-p (&optional runtime)
  "Return non-nil when RUNTIME is the active production runtime."
  (if runtime
      (eq runtime herdr-runtime--active)
    (not (null herdr-runtime--active))))

(defun herdr-runtime-shutdown (runtime)
  "Stop RUNTIME and release its registrations.

Shutdown is idempotent and clears the singleton only when RUNTIME owns
it.  A runtime cannot be shut down from inside its own drain loop."
  (when (herdr-runtime-draining runtime)
    (signal 'herdr-runtime-error
            (list "Cannot shut down while the event queue is draining")))
  (when (eq runtime herdr-runtime--active)
    (setq herdr-runtime--active nil))
  (setf (herdr-runtime-queue runtime) nil
        (herdr-runtime-dispatches runtime) nil
        (herdr-runtime-state-committers runtime) nil
        (herdr-runtime-local-effects runtime) nil
        (herdr-runtime-ports runtime) nil
        (herdr-runtime-bindings runtime) nil
        (herdr-runtime-errors runtime) nil
        (herdr-runtime-last-result runtime) nil
        (herdr-runtime-seen-event-ids runtime)
        (make-hash-table :test #'eql))
  nil)

(defun herdr-runtime-set-session-id (runtime session-id)
  "Bind RUNTIME to stable SESSION-ID once.

Return SESSION-ID when already bound to the same value; reject changes."
  (unless (and session-id
               (or (symbolp session-id)
                   (stringp session-id)
                   (and (integerp session-id) (> session-id 0))))
    (signal 'herdr-runtime-error
            (list "Invalid logical session identifier" session-id)))
  (cond
   ((null (herdr-runtime-session-id runtime))
    (setf (herdr-runtime-session-id runtime) session-id))
   ((not (equal (herdr-runtime-session-id runtime) session-id))
    (signal 'herdr-runtime-error
            (list "Runtime already belongs to another logical session"
                  session-id))))
  session-id)

(defun herdr-runtime-allocate-event-id (runtime)
  "Return and advance the next event identifier owned by RUNTIME."
  (let ((event-id (herdr-runtime-next-event-id runtime)))
    (setf (herdr-runtime-next-event-id runtime) (1+ event-id))
    event-id))

(defun herdr-runtime-register-dispatch (runtime event-type owner callback)
  "Register CALLBACK for EVENT-TYPE with canonical state OWNER."
  (unless (memq owner herdr-runtime-dispatch-owners)
    (signal 'herdr-runtime-error
            (list "Dispatch target is not an allowed control target" owner)))
  (unless (and (symbolp event-type) event-type (functionp callback))
    (signal 'herdr-runtime-error
            (list "Dispatch registration requires an event type and function"
                  event-type callback)))
  (when (assq event-type (herdr-runtime-dispatches runtime))
    (signal 'herdr-runtime-duplicate-registration
            (list "Event type already has a dispatcher" event-type)))
  (push (cons event-type
              (list :owner owner :callback callback))
        (herdr-runtime-dispatches runtime))
  callback)

(defun herdr-runtime-register-state-committer (runtime owner callback)
  "Register CALLBACK as the state commit function for canonical OWNER.

CALLBACK receives the new state value and writes it only to its owning
record.  The runtime does not keep a second canonical state copy."
  (unless (memq owner herdr-runtime-state-owners)
    (signal 'herdr-runtime-error
            (list "Invalid state owner" owner)))
  (unless (functionp callback)
    (signal 'herdr-runtime-error
            (list "State committer must be a function" owner)))
  (when (assq owner (herdr-runtime-state-committers runtime))
    (signal 'herdr-runtime-duplicate-registration
            (list "State owner already has a committer" owner)))
  (push (cons owner callback) (herdr-runtime-state-committers runtime))
  callback)

(defun herdr-runtime-register-local-effect (runtime handler callback)
  "Register CALLBACK for local effect HANDLER."
  (unless (and (symbolp handler) handler (functionp callback))
    (signal 'herdr-runtime-error
            (list "Local effect registration requires an identifier and function"
                  handler callback)))
  (when (assq handler (herdr-runtime-local-effects runtime))
    (signal 'herdr-runtime-duplicate-registration
            (list "Local effect already registered" handler)))
  (push (cons handler callback) (herdr-runtime-local-effects runtime))
  callback)

(defun herdr-runtime-register-port (runtime port callback)
  "Register typed request PORT with CALLBACK."
  (unless (and (symbolp port) port (functionp callback))
    (signal 'herdr-runtime-error
            (list "Port registration requires an identifier and function"
                  port callback)))
  (when (assq port (herdr-runtime-ports runtime))
    (signal 'herdr-runtime-duplicate-registration
            (list "Typed port already registered" port)))
  (push (cons port callback) (herdr-runtime-ports runtime))
  callback)

(defun herdr-runtime-commit-state (runtime owner state)
  "Commit STATE through the registered committer for canonical OWNER."
  (let ((entry (assq owner (herdr-runtime-state-committers runtime))))
    (unless entry
      (signal 'herdr-runtime-unregistered
              (list "No state committer for owner" owner)))
    (funcall (cdr entry) state)
    state))

(defun herdr-runtime-submit (runtime event)
  "Validate and enqueue control EVENT on RUNTIME.

If no drain is active, drain immediately.  If a callback submits another
event during draining, the child is only queued.  Duplicate event IDs
are rejected."
  (herdr-event-validate event)
  (let ((event-id (plist-get event :event-id)))
    (when (gethash event-id (herdr-runtime-seen-event-ids runtime))
      (signal 'herdr-runtime-error
              (list "Duplicate event identifier" event-id)))
    (puthash event-id t (herdr-runtime-seen-event-ids runtime)))
  (setf (herdr-runtime-queue runtime)
        (nconc (herdr-runtime-queue runtime) (list event)))
  (unless (herdr-runtime-draining runtime)
    (herdr-runtime-drain runtime))
  event)

(defun herdr-runtime-drain (runtime)
  "Drain RUNTIME serially until its queue is empty.

Direct recursive calls signal `herdr-runtime-recursive-drain'.  Callback
errors are isolated, recorded and do not prevent later events from
being handled."
  (when (herdr-runtime-draining runtime)
    (signal 'herdr-runtime-recursive-drain
            (list "Drain already active for runtime"
                  (herdr-runtime-id runtime))))
  (setf (herdr-runtime-draining runtime) t
        (herdr-runtime-last-result runtime) nil)
  (cl-incf (herdr-runtime-drain-count runtime))
  (unwind-protect
      (let ((results nil))
        (while (herdr-runtime-queue runtime)
          (let ((event (pop (herdr-runtime-queue runtime))))
            (push (herdr-runtime--dispatch-one runtime event) results)))
        (setf (herdr-runtime-last-result runtime) (nreverse results))
        (herdr-runtime-last-result runtime))
    (setf (herdr-runtime-draining runtime) nil)))

(defun herdr-runtime--record-error (runtime phase event err)
  "Record isolated ERR from PHASE while handling EVENT."
  (let ((detail (list :phase phase
                      :event-id (and (listp event)
                                     (plist-get event :event-id))
                      :condition (car err)
                      :message (error-message-string err))))
    (push detail (herdr-runtime-errors runtime))
    (condition-case hook-error
        (run-hook-with-args 'herdr-runtime-error-hook runtime detail)
      (error
       (push (list :phase 'error-hook
                   :condition (car hook-error)
                   :message (error-message-string hook-error))
             (herdr-runtime-errors runtime))))
    detail))

(defun herdr-runtime--dispatch-one (runtime event)
  "Dispatch one validated EVENT and isolate callback failures."
  (condition-case err
      (let ((entry (assq (plist-get event :type)
                         (herdr-runtime-dispatches runtime))))
        (unless entry
          (signal 'herdr-runtime-unregistered
                  (list "No dispatcher for event type"
                        (plist-get event :type))))
        (let* ((registration (cdr entry))
               (owner (plist-get registration :owner))
               (result (funcall (plist-get registration :callback) event)))
          (herdr-runtime--apply-result runtime owner event result)))
    (error
     (herdr-runtime--record-error runtime 'dispatch event err)
     nil)))

(defun herdr-runtime--apply-result (runtime owner event result)
  "Apply reducer RESULT from OWNER for EVENT."
  (let ((committed nil)
        (effects nil))
    (when (and (listp result) (plist-member result :state))
      (setq committed (herdr-runtime-commit-state
                       runtime owner (plist-get result :state))))
    (when (and (listp result) (plist-member result :effects))
      (setq effects (plist-get result :effects)))
    (when effects
      (herdr-runtime-execute-effects runtime effects))
    (list :event-id (plist-get event :event-id)
          :state committed
          :effects effects)))

(defun herdr-runtime-execute-effect (runtime effect)
  "Execute one validated typed EFFECT on RUNTIME."
  (herdr-event-validate-effect effect)
  (pcase (plist-get effect :kind)
    ('local
     (let* ((handler (plist-get effect :handler))
            (entry (assq handler (herdr-runtime-local-effects runtime))))
       (unless entry
         (signal 'herdr-runtime-unregistered
                 (list "Local effect handler is not registered" handler)))
       (funcall (cdr entry) runtime (plist-get effect :payload))))
    ('publish
     (let* ((event (plist-get effect :event))
            (target (plist-get effect :target))
            (entry (assq (plist-get event :type)
                         (herdr-runtime-dispatches runtime))))
       (unless (and entry
                    (eq (plist-get (cdr entry) :owner) target))
         (signal 'herdr-runtime-unregistered
                 (list "Publish target does not own this event type" target
                       (plist-get event :type))))
       (herdr-runtime-submit runtime event)))
    ('request
     (let* ((port (plist-get effect :port))
            (entry (assq port (herdr-runtime-ports runtime))))
       (unless entry
         (signal 'herdr-runtime-unregistered
                 (list "Typed port is not registered" port)))
       (funcall (cdr entry) runtime (plist-get effect :request))))))

(defun herdr-runtime-execute-effects (runtime effects)
  "Execute typed EFFECTS on RUNTIME with per-effect error isolation."
  (let ((pending (if (and (listp effects)
                          (plist-member effects :kind))
                     (list effects)
                   effects))
        (results nil))
    (while pending
      (let ((effect (pop pending)))
        (condition-case err
            (push (herdr-runtime-execute-effect runtime effect) results)
          (error
           (push (herdr-runtime--record-error runtime 'effect effect err)
                 results)))))
    (nreverse results)))

(provide 'herdr-runtime)

;;; herdr-runtime.el ends here
