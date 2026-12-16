;;; herdr-terminal-bridge.el --- Herdr terminal bridge -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; The bridge owns one Core terminal's attach view, generation, data-plane
;; ports and outbound source context.  Terminal bytes move directly between
;; the bridge and engine; lifecycle observations become control descriptors.

;;; Code:

(require 'cl-lib)
(require 'herdr-terminal-engine)

(define-error 'herdr-terminal-bridge-error
  "Herdr terminal-bridge error")
(define-error 'herdr-terminal-bridge-state-error
  "Invalid Herdr terminal-bridge state"
  'herdr-terminal-bridge-error)
(define-error 'herdr-terminal-bridge-unconfigured
  "Herdr terminal-bridge port is not configured"
  'herdr-terminal-bridge-error)

(defconst herdr-terminal-bridge-valid-states
  '(unattached attaching attached detached lost ended)
  "Allowed states for a bridge's view of one Core terminal.")

(defconst herdr-terminal-bridge-valid-sources
  '(user automatic)
  "Valid sources for bridge outbound input.")

(defvar herdr-terminal-bridge-outbound-source 'user
  "Dynamically bound source for bytes entering the bridge send port.")

(cl-defstruct (herdr-terminal-bridge
               (:constructor herdr-terminal-bridge--make))
  terminal-id
  terminal-identity
  session-id
  state
  attach-epoch
  connection-generation
  engine
  feed-port
  send-port
  resize-port
  credit-port
  lifecycle-port
  cleanup-port
  received-bytes
  sent-bytes
  credited-bytes
  last-lifecycle)

(cl-defun herdr-terminal-bridge-create
    (terminal-id
     &key session-id terminal-identity connection-generation
          feed-port send-port resize-port credit-port lifecycle-port
          cleanup-port)
  "Create an unattached bridge for TERMINAL-ID in SESSION-ID.

TERMINAL-IDENTITY is the stable Core address and defaults to
TERMINAL-ID.  FEED-PORT receives (BRIDGE BYTES) when no engine is
attached.  SEND-PORT receives (BRIDGE BYTES SOURCE).  RESIZE-PORT
receives (BRIDGE COLUMNS ROWS).  CREDIT-PORT receives
(BRIDGE CONSUMED-BYTES).  LIFECYCLE-PORT receives a control descriptor
(BRIDGE DESCRIPTOR).  CLEANUP-PORT runs after an ended engine has been
closed."
  (unless terminal-id
    (signal 'herdr-terminal-bridge-error
            (list "Terminal identifier is required")))
  (unless session-id
    (signal 'herdr-terminal-bridge-error
            (list "Session identifier is required")))
  (unless (or (null connection-generation)
              (and (integerp connection-generation)
                   (> connection-generation 0)))
    (signal 'herdr-terminal-bridge-error
            (list "Connection generation must be a positive integer"
                  connection-generation)))
  (dolist (port (list feed-port send-port resize-port credit-port
                      lifecycle-port cleanup-port))
    (unless (or (null port) (functionp port))
      (signal 'herdr-terminal-bridge-error
              (list "Bridge ports must be functions or nil" port))))
  (herdr-terminal-bridge--make
   :terminal-id terminal-id
   :terminal-identity (or terminal-identity terminal-id)
   :session-id session-id
   :state 'unattached
   :attach-epoch 0
   :connection-generation connection-generation
   :engine nil
   :feed-port feed-port
   :send-port send-port
   :resize-port resize-port
   :credit-port credit-port
   :lifecycle-port lifecycle-port
   :cleanup-port cleanup-port
   :received-bytes 0
   :sent-bytes 0
   :credited-bytes 0
   :last-lifecycle nil))

(defun herdr-terminal-bridge--epoch-current-p (bridge epoch)
  "Return non-nil when optional EPOCH matches BRIDGE's attach epoch."
  (or (null epoch)
      (equal epoch (herdr-terminal-bridge-attach-epoch bridge))))

(defun herdr-terminal-bridge--publish
    (bridge operation &optional payload-additions)
  "Publish OPERATION for BRIDGE with optional PAYLOAD-ADDITIONS."
  (let* ((state (herdr-terminal-bridge-state bridge))
         (payload
          (append (list :terminal-id
                        (herdr-terminal-bridge-terminal-id bridge)
                        :terminal-identity
                        (herdr-terminal-bridge-terminal-identity bridge)
                        :operation operation
                        :state state)
                  payload-additions))
         (descriptor
          (list :type 'bridge/lifecycle
                :source 'terminal-bridge
                :session-id (herdr-terminal-bridge-session-id bridge)
                :payload payload
                :context
                (list :terminal-identity
                      (herdr-terminal-bridge-terminal-identity bridge)
                      :terminal-id
                      (herdr-terminal-bridge-terminal-id bridge)
                      :attach-epoch
                      (herdr-terminal-bridge-attach-epoch bridge)
                      :connection-generation
                      (herdr-terminal-bridge-connection-generation bridge)))))
    (setf (herdr-terminal-bridge-last-lifecycle bridge) descriptor)
    (when-let* ((port (herdr-terminal-bridge-lifecycle-port bridge)))
      (funcall port bridge descriptor))
    descriptor))

(defun herdr-terminal-bridge--transition
    (bridge state operation &optional payload-additions)
  "Transition BRIDGE to STATE and publish OPERATION."
  (setf (herdr-terminal-bridge-state bridge) state)
  (herdr-terminal-bridge--publish bridge operation payload-additions))

(defun herdr-terminal-bridge-attach (bridge &optional engine)
  "Begin attach for BRIDGE with optional ENGINE.

Valid starting states are unattached, detached and lost.  Attach always
increments the epoch and invalidates callbacks carrying the prior
epoch.  It does not perform the Core `terminal.attach` request."
  (unless (memq (herdr-terminal-bridge-state bridge)
                '(unattached detached lost))
    (signal 'herdr-terminal-bridge-state-error
            (list 'attach (herdr-terminal-bridge-state bridge))))
  (when (and engine (not (herdr-terminal-engine-p engine)))
    (signal 'herdr-terminal-bridge-error
            (list "Attach engine is not a Herdr terminal engine" engine)))
  (when (and engine
             (herdr-terminal-bridge-engine bridge)
             (not (eq engine (herdr-terminal-bridge-engine bridge))))
    (signal 'herdr-terminal-bridge-state-error
            (list "Cannot replace an existing terminal view while attaching"
                  (herdr-terminal-engine-id
                   (herdr-terminal-bridge-engine bridge))
                  (herdr-terminal-engine-id engine))))
  (when engine
    (setf (herdr-terminal-bridge-engine bridge) engine))
  (setf (herdr-terminal-bridge-attach-epoch bridge)
        (1+ (herdr-terminal-bridge-attach-epoch bridge)))
  (herdr-terminal-bridge--transition bridge 'attaching 'attach))

(defun herdr-terminal-bridge-attached (bridge &optional epoch)
  "Mark BRIDGE attached after its channel is ready.
An EPOCH that does not match the current attach returns nil."
  (when (herdr-terminal-bridge--epoch-current-p bridge epoch)
    (unless (eq (herdr-terminal-bridge-state bridge) 'attaching)
      (signal 'herdr-terminal-bridge-state-error
              (list 'attached (herdr-terminal-bridge-state bridge))))
    (herdr-terminal-bridge--transition bridge 'attached 'attached)))

(defun herdr-terminal-bridge--require-attached (bridge operation)
  "Require BRIDGE attached for OPERATION."
  (unless (eq (herdr-terminal-bridge-state bridge) 'attached)
    (signal 'herdr-terminal-bridge-state-error
            (list operation (herdr-terminal-bridge-state bridge)))))

(defun herdr-terminal-bridge-credit (bridge consumed-bytes &optional epoch)
  "Return CONSUMED-BYTES to Core after BRIDGE's engine consumed them.
An old EPOCH is discarded and returns nil."
  (when (herdr-terminal-bridge--epoch-current-p bridge epoch)
    (herdr-terminal-bridge--require-attached bridge 'credit)
    (unless (and (integerp consumed-bytes) (>= consumed-bytes 0))
      (signal 'herdr-terminal-bridge-error
              (list "Consumed byte count must be a nonnegative integer"
                    consumed-bytes)))
    (when-let* ((port (herdr-terminal-bridge-credit-port bridge)))
      (funcall port bridge consumed-bytes))
    (cl-incf (herdr-terminal-bridge-credited-bytes bridge) consumed-bytes)
    consumed-bytes))

(defun herdr-terminal-bridge-feed (bridge bytes &optional epoch)
  "Feed program BYTES directly to BRIDGE's engine.

The credit callback runs only after the engine successfully consumes
the complete byte string.  An old EPOCH is discarded.  Return consumed
bytes, or nil for a stale callback."
  (when (herdr-terminal-bridge--epoch-current-p bridge epoch)
    (herdr-terminal-bridge--require-attached bridge 'feed)
    (unless (stringp bytes)
      (signal 'herdr-terminal-bridge-error
              (list "Terminal output must be a string" bytes)))
    (let ((consumed
           (if-let* ((engine (herdr-terminal-bridge-engine bridge)))
               (herdr-terminal-engine-feed engine bytes)
             (let ((port (herdr-terminal-bridge-feed-port bridge)))
               (unless port
                 (signal 'herdr-terminal-bridge-unconfigured '(feed-port)))
               (funcall port bridge bytes)
               (length bytes)))))
      (cl-incf (herdr-terminal-bridge-received-bytes bridge) consumed)
      (herdr-terminal-bridge-credit bridge consumed epoch)
      consumed)))

(defun herdr-terminal-bridge--accept-outbound
    (bridge bytes source &optional epoch)
  "Accept engine outbound BYTES from SOURCE for BRIDGE.
This is the data-plane callback; it never submits a Runtime event."
  (when (and (herdr-terminal-bridge--epoch-current-p bridge epoch)
             (eq (herdr-terminal-bridge-state bridge) 'attached))
    (unless (stringp bytes)
      (signal 'herdr-terminal-bridge-error
              (list "Terminal input must be a string" bytes)))
    (unless (memq source herdr-terminal-bridge-valid-sources)
      (signal 'herdr-terminal-bridge-error
              (list "Invalid terminal input source" source)))
    (let ((port (herdr-terminal-bridge-send-port bridge)))
      (unless port
        (signal 'herdr-terminal-bridge-unconfigured '(send-port)))
      (funcall port bridge bytes source))
    (cl-incf (herdr-terminal-bridge-sent-bytes bridge) (length bytes))
    (length bytes)))

(defun herdr-terminal-bridge-from-engine
    (bridge bytes source &optional epoch)
  "Send engine-produced BYTES through BRIDGE with SOURCE.

This is the data-plane return port used by the composition root.  It
does not feed BYTES back through the terminal engine."
  (herdr-terminal-bridge--accept-outbound
   bridge bytes source epoch))

(defun herdr-terminal-bridge-send (bridge bytes &optional source epoch)
  "Send BYTES from BRIDGE to its engine or send port.

SOURCE defaults to the dynamic `herdr-terminal-bridge-outbound-source'
and is never inferred from BYTES.  EPOCH may guard an asynchronous
caller; a stale epoch is discarded without invoking a port."
  (when (herdr-terminal-bridge--epoch-current-p bridge epoch)
    (herdr-terminal-bridge--require-attached bridge 'send)
    (unless (stringp bytes)
      (signal 'herdr-terminal-bridge-error
              (list "Terminal input must be a string" bytes)))
    (let ((source (or source herdr-terminal-bridge-outbound-source)))
      (unless (memq source herdr-terminal-bridge-valid-sources)
        (signal 'herdr-terminal-bridge-error
                (list "Invalid terminal input source" source)))
      (if-let* ((engine (herdr-terminal-bridge-engine bridge)))
          (progn
            (let ((herdr-terminal-engine-outbound-source source))
              (herdr-terminal-engine-send engine bytes source))
            (length bytes))
        (herdr-terminal-bridge--accept-outbound
         bridge bytes source epoch)))))

(defun herdr-terminal-bridge-send-user (bridge bytes &optional epoch)
  "Send user input BYTES through BRIDGE."
  (herdr-terminal-bridge-send bridge bytes 'user epoch))

(defun herdr-terminal-bridge-send-automatic (bridge bytes &optional epoch)
  "Send known terminal-generated BYTES through BRIDGE as automatic input."
  (herdr-terminal-bridge-send bridge bytes 'automatic epoch))

(defun herdr-terminal-bridge-call-automatic (function)
  "Call zero-argument FUNCTION with outbound source bound to automatic."
  (unless (functionp function)
    (signal 'herdr-terminal-bridge-error
            (list "Automatic source wrapper requires a function" function)))
  (let ((herdr-terminal-bridge-outbound-source 'automatic)
        (herdr-terminal-engine-outbound-source 'automatic))
    (funcall function)))

(defun herdr-terminal-bridge-resize
    (bridge columns rows &optional epoch)
  "Resize BRIDGE to COLUMNS by ROWS through engine and resize port.
A stale EPOCH returns nil."
  (when (herdr-terminal-bridge--epoch-current-p bridge epoch)
    (herdr-terminal-bridge--require-attached bridge 'resize)
    (unless (and (integerp columns) (> columns 0)
                 (integerp rows) (> rows 0))
      (signal 'herdr-terminal-bridge-error
              (list "Bridge dimensions must be positive integers"
                    columns rows)))
    (when-let* ((engine (herdr-terminal-bridge-engine bridge)))
      (herdr-terminal-engine-resize engine columns rows))
    (let ((port (herdr-terminal-bridge-resize-port bridge)))
      (unless port
        (signal 'herdr-terminal-bridge-unconfigured '(resize-port)))
      (funcall port bridge columns rows))
    (cons columns rows)))

(defun herdr-terminal-bridge-detach (bridge &optional epoch)
  "Detach BRIDGE's view without terminating the Core terminal.
The engine and terminal-owned view remain available for reattach."
  (when (herdr-terminal-bridge--epoch-current-p bridge epoch)
    (unless (memq (herdr-terminal-bridge-state bridge)
                  '(attaching attached))
      (signal 'herdr-terminal-bridge-state-error
              (list 'detach (herdr-terminal-bridge-state bridge))))
    (setf (herdr-terminal-bridge-attach-epoch bridge)
          (1+ (herdr-terminal-bridge-attach-epoch bridge)))
    (herdr-terminal-bridge--transition bridge 'detached 'detach)))

(defun herdr-terminal-bridge-lost (bridge &optional epoch reason)
  "Mark BRIDGE lost without terminating the Core terminal or view.
The next attach must increment the epoch and establish a new channel."
  (when (herdr-terminal-bridge--epoch-current-p bridge epoch)
    (unless (memq (herdr-terminal-bridge-state bridge)
                  '(attaching attached))
      (signal 'herdr-terminal-bridge-state-error
              (list 'lost (herdr-terminal-bridge-state bridge))))
    (setf (herdr-terminal-bridge-attach-epoch bridge)
          (1+ (herdr-terminal-bridge-attach-epoch bridge)))
    (herdr-terminal-bridge--transition
     bridge 'lost 'lost (and reason (list :reason reason)))))

(defun herdr-terminal-bridge-restarted (bridge &optional epoch reason)
  "Record a Core process restart for BRIDGE and invalidate its old stream.
The terminal identity and engine view are retained.  An attached or
attaching view becomes `lost'; detached and unattached views retain
their state.  An old EPOCH is discarded."
  (when (herdr-terminal-bridge--epoch-current-p bridge epoch)
    (unless (memq (herdr-terminal-bridge-state bridge)
                  '(unattached attaching attached detached lost))
      (signal 'herdr-terminal-bridge-state-error
              (list 'restarted (herdr-terminal-bridge-state bridge))))
    (setf (herdr-terminal-bridge-attach-epoch bridge)
          (1+ (herdr-terminal-bridge-attach-epoch bridge)))
    (if (memq (herdr-terminal-bridge-state bridge)
              '(unattached detached))
        (herdr-terminal-bridge--publish
         bridge 'restarted
         (append (list :reason reason)
                 (list :state-after-restart
                       (herdr-terminal-bridge-state bridge))))
      (herdr-terminal-bridge--transition
       bridge 'lost 'restarted (and reason (list :reason reason))))))

(defun herdr-terminal-bridge-ended (bridge &optional epoch reason)
  "End BRIDGE after Core confirms terminal termination.
`ended' is terminal and idempotent.  The engine is closed and the
terminal-owned cleanup port runs only here, not on detach or lost."
  (when (herdr-terminal-bridge--epoch-current-p bridge epoch)
    (if (eq (herdr-terminal-bridge-state bridge) 'ended)
        'ended
      (setf (herdr-terminal-bridge-attach-epoch bridge)
            (1+ (herdr-terminal-bridge-attach-epoch bridge)))
      (setf (herdr-terminal-bridge-state bridge) 'ended)
      (unwind-protect
          (unwind-protect
              (herdr-terminal-bridge--publish
               bridge 'ended (and reason (list :reason reason)))
            (unwind-protect
                (when-let* ((engine (herdr-terminal-bridge-engine bridge)))
                  (herdr-terminal-engine-close engine))
              (when-let* ((port (herdr-terminal-bridge-cleanup-port bridge)))
                (funcall port bridge))))
        (setf (herdr-terminal-bridge-engine bridge) nil))
      'ended)))

(defun herdr-terminal-bridge-close (bridge &optional epoch)
  "Close BRIDGE after Core confirms termination.
This compatibility spelling delegates to
`herdr-terminal-bridge-ended'."
  (herdr-terminal-bridge-ended bridge epoch))

(provide 'herdr-terminal-bridge)

;;; herdr-terminal-bridge.el ends here
