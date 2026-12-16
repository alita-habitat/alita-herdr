;;; herdr-terminal-host.el --- Layout-neutral terminal host registry -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; The Terminal Host is the narrow, Layout-neutral registry between stable
;; Session Terminal keys and the Terminal Bridge/Engine data plane.  Layout
;; owns Pane Host windows, focus, Space/Tab state and Emacs window placement.
;; This module owns only the terminal-backed attachments that those windows
;; request:
;;
;;   stable Terminal key -> bridge / engine / terminal buffer
;;   visible Pane key     -> one host-owned attachment
;;
;; The registry never creates, selects, splits or deletes an Emacs window.
;; It never reads terminal bytes to infer an input source: user and automatic
;; input stay explicit through the existing Bridge wrappers.
;;
;; Engine and bridge creation can be replaced through injected factory ports.
;; Unit tests therefore run with a real Bridge/Engine and a fake engine adapter
;; without requiring Ghostel.  Production composition passes the Ghostel
;; adapter (through `:engine-adapter') and transport ports.
;;
;; The public state names are:
;;
;;   inactive  registered, no active Pane attachment
;;   attaching Bridge attach started, channel not confirmed yet
;;   attached  Bridge channel confirmed
;;   detached  left the active Tab; engine and buffer are retained
;;   lost      Core/connection/buffer lost; Pane mapping and buffer retained
;;   ended     terminal terminated; the entry is removed
;;
;; Stale transaction generations and stale attach epochs are discarded.  An
;; activation with an old transaction generation does not mutate the registry.
;; A confirmation or detach carrying an old attach epoch is ignored.

;;; Code:

(require 'cl-lib)
(require 'herdr-terminal-engine)
(require 'herdr-terminal-bridge)

(define-error 'herdr-terminal-host-error
  "Herdr terminal-host error")
(define-error 'herdr-terminal-host-state-error
  "Invalid Herdr terminal-host state"
  'herdr-terminal-host-error)
(define-error 'herdr-terminal-host-buffer-error
  "Invalid Herdr terminal-host buffer identity"
  'herdr-terminal-host-error)
(define-error 'herdr-terminal-host-port-error
  "Herdr terminal-host port is not configured"
  'herdr-terminal-host-error)

(defconst herdr-terminal-host-valid-states
  '(inactive attaching attached detached lost ended)
  "Public attachment states held by a terminal host entry.")

(defconst herdr-terminal-host-valid-sources
  '(user automatic)
  "Sources accepted for terminal-host outbound input.")

(cl-defstruct (herdr-terminal-host
               (:constructor herdr-terminal-host--make))
  id
  session-id
  create-bridge
  create-engine
  buffer-of
  engine-adapter
  send-port
  credit-port
  resize-port
  cleanup-port
  bridge-lifecycle-port
  event-port
  confirm-attach
  default-columns
  default-rows
  generation
  entries
  attachment-table
  buffers
  active-tab-key
  attach-count
  detach-count
  ended-count
  resize-count
  cleanup-count
  event-count
  closed
  last-event
  last-error
  last-bridge-lifecycle)

(cl-defstruct (herdr-terminal-host--entry
               (:constructor herdr-terminal-host--entry-make))
  terminal-key
  terminal-id
  session-id
  state
  bridge
  engine
  buffer
  connection-generation
  attach-epoch
  attach-generation
  pane-key
  tab-key
  columns
  rows
  applied-columns
  applied-rows
  reason
  attach-count
  detach-count
  resize-count
  owned)

;;; Small validation helpers

(defun herdr-terminal-host--nonempty-string-p (value)
  "Return non-nil when VALUE is a non-empty string."
  (and (stringp value) (> (length value) 0)))

(defun herdr-terminal-host-terminal-key-p (value)
  "Return non-nil when VALUE has the Session stable Terminal key shape."
  (and (listp value)
       (herdr-terminal-host--nonempty-string-p
        (plist-get value :core-id))
       (herdr-terminal-host--nonempty-string-p
        (plist-get value :address))))

(defun herdr-terminal-host--require-terminal-key (terminal-key)
  "Signal unless TERMINAL-KEY is a stable Session Terminal key."
  (unless (herdr-terminal-host-terminal-key-p terminal-key)
    (signal 'herdr-terminal-host-error
            (list "Invalid stable Terminal key" terminal-key)))
  terminal-key)

(defun herdr-terminal-host--require-dimensions (columns rows)
  "Signal unless COLUMNS and ROWS are positive integers."
  (unless (and (integerp columns) (> columns 0)
               (integerp rows) (> rows 0))
    (signal 'herdr-terminal-host-error
            (list "Terminal-host dimensions must be positive integers"
                  columns rows)))
  (cons columns rows))

(defun herdr-terminal-host--function-or-nil-p (value)
  "Return non-nil when VALUE is nil or callable."
  (or (null value) (functionp value)))

(defun herdr-terminal-host--ensure-open (host operation)
  "Require HOST open for OPERATION."
  (unless (herdr-terminal-host-p host)
    (signal 'herdr-terminal-host-error
            (list "Expected a Herdr terminal host" host)))
  (when (herdr-terminal-host-closed host)
    (signal 'herdr-terminal-host-state-error
            (list operation 'closed)))
  host)

(defun herdr-terminal-host--ensure-host (host)
  "Require HOST to be a terminal host, without requiring it to be open."
  (unless (herdr-terminal-host-p host)
    (signal 'herdr-terminal-host-error
            (list "Expected a Herdr terminal host" host)))
  host)

(defun herdr-terminal-host--generation-current-p (host generation)
  "Return non-nil when GENERATION is nil or matches HOST's generation."
  (or (null generation)
      (equal generation (herdr-terminal-host-generation host))))

(defun herdr-terminal-host--stale-result (host generation)
  "Return a stale activation result for HOST and GENERATION."
  (list :status 'stale
        :generation (herdr-terminal-host-generation host)
        :requested-generation generation
        :attachments
        (herdr-terminal-host-attachments host
                                         (herdr-terminal-host-active-tab-key host))))

;;; Host record and factory ports

(cl-defun herdr-terminal-host-create
    (&key id session-id create-bridge create-engine buffer-of
          engine-adapter send-port credit-port resize-port cleanup-port
          bridge-lifecycle-port event-port confirm-attach
          (default-columns 80) (default-rows 24))
  "Create a Layout-neutral Terminal Host registry.

The caller supplies ID and SESSION-ID.  CREATE-BRIDGE and CREATE-ENGINE are
optional one-argument factory functions receiving a construction plist; the
defaults call `herdr-terminal-bridge-create' and
`herdr-terminal-engine-create'.  BUFFER-OF reads a terminal-owned buffer from
an engine and defaults to `herdr-terminal-engine-owned-buffer'.

SEND-PORT receives (HOST TERMINAL-KEY BYTES SOURCE), CREDIT-PORT receives
(HOST TERMINAL-KEY CONSUMED-BYTES), RESIZE-PORT receives
(HOST TERMINAL-KEY COLUMNS ROWS) and CLEANUP-PORT receives
(HOST TERMINAL-KEY).  BRIDGE-LIFECYCLE-PORT receives
(HOST TERMINAL-KEY BRIDGE DESCRIPTOR) for every Bridge lifecycle descriptor;
EVENT-PORT receives (HOST EVENT).  CONFIRM-ATTACH is an
optional synchronous test/integration helper: it receives (HOST VIEW) and a
non-nil return confirms the attach immediately."
  (unless id
    (signal 'herdr-terminal-host-error
            (list "Terminal-host identifier is required")))
  (dolist (port (list create-bridge create-engine buffer-of send-port
                      credit-port resize-port cleanup-port
                      bridge-lifecycle-port event-port confirm-attach))
    (unless (herdr-terminal-host--function-or-nil-p port)
      (signal 'herdr-terminal-host-error
              (list "Terminal-host ports must be functions or nil" port))))
  (herdr-terminal-host--require-dimensions default-columns default-rows)
  (herdr-terminal-host--make
   :id id
   :session-id session-id
   :create-bridge (or create-bridge
                      #'herdr-terminal-host--default-create-bridge)
   :create-engine (or create-engine
                      #'herdr-terminal-host--default-create-engine)
   :buffer-of (or buffer-of
                  #'herdr-terminal-engine-owned-buffer)
   :engine-adapter engine-adapter
   :send-port send-port
   :credit-port credit-port
   :resize-port resize-port
   :cleanup-port cleanup-port
   :bridge-lifecycle-port bridge-lifecycle-port
   :event-port event-port
   :confirm-attach confirm-attach
   :default-columns default-columns
   :default-rows default-rows
   :generation 0
   :entries (make-hash-table :test #'equal)
   :attachment-table (make-hash-table :test #'equal)
   :buffers (make-hash-table :test #'eq)
   :active-tab-key nil
   :attach-count 0
   :detach-count 0
   :ended-count 0
   :resize-count 0
   :cleanup-count 0
   :event-count 0
   :closed nil
   :last-event nil
   :last-error nil
   :last-bridge-lifecycle nil))

(defun herdr-terminal-host-advance-generation (host)
  "Advance HOST's transaction generation and return the new value."
  (herdr-terminal-host--ensure-open host 'advance-generation)
  (setf (herdr-terminal-host-generation host)
        (1+ (herdr-terminal-host-generation host))))

(defun herdr-terminal-host-closed-p (host)
  "Return non-nil when HOST has been stopped."
  (and (herdr-terminal-host-p host)
       (herdr-terminal-host-closed host)))

(defun herdr-terminal-host--effective-session-id (host spec)
  "Return the effective Session id for HOST and SPEC."
  (or (plist-get spec :session-id)
      (herdr-terminal-host-session-id host)
      (signal 'herdr-terminal-host-error
              '("Terminal host requires a Session id"))))

(defun herdr-terminal-host--effective-terminal-id (terminal-key spec)
  "Return the Core Terminal id for TERMINAL-KEY and SPEC."
  (or (plist-get spec :terminal-id)
      (plist-get terminal-key :address)))

(defun herdr-terminal-host--default-create-bridge (host spec)
  "Create the default Bridge for HOST from construction SPEC."
  (let ((terminal-key (plist-get spec :terminal-key))
        (terminal-id (plist-get spec :terminal-id))
        (session-id (plist-get spec :session-id))
        (connection-generation (plist-get spec :connection-generation)))
    (herdr-terminal-bridge-create
     terminal-id
     :session-id session-id
     :terminal-identity terminal-key
     :connection-generation connection-generation
     :send-port
     (lambda (bridge bytes source)
       (herdr-terminal-host--bridge-send
        host terminal-key bridge bytes source))
     :credit-port
     (lambda (bridge consumed)
       (herdr-terminal-host--bridge-credit
        host terminal-key bridge consumed))
     :resize-port
     (lambda (bridge columns rows)
       (herdr-terminal-host--bridge-resize
        host terminal-key bridge columns rows))
     :cleanup-port
     (lambda (bridge)
       (herdr-terminal-host--bridge-cleanup
        host terminal-key bridge))
     :lifecycle-port
     (lambda (bridge descriptor)
       (herdr-terminal-host--bridge-lifecycle
        host terminal-key bridge descriptor)))))

(defun herdr-terminal-host--default-create-engine (host spec)
  "Create the default Engine for HOST from construction SPEC."
  (herdr-terminal-engine-create
   :id (plist-get spec :terminal-id)
   :input-callback (plist-get spec :input-callback)
   :columns (plist-get spec :columns)
   :rows (plist-get spec :rows)
   :buffer-name (plist-get spec :buffer-name)
   :adapter (or (plist-get spec :adapter)
                (herdr-terminal-host-engine-adapter host))))

;;; Bridge data-plane ports

(defun herdr-terminal-host--bridge-send (host terminal-key _bridge bytes source)
  "Forward BRIDGE outbound BYTES for TERMINAL-KEY with SOURCE."
  (let ((port (herdr-terminal-host-send-port host)))
    (unless port
      (signal 'herdr-terminal-host-port-error
              (list terminal-key 'send-port)))
    (funcall port host terminal-key bytes source)))

(defun herdr-terminal-host--bridge-credit (host terminal-key _bridge consumed)
  "Forward BRIDGE credit CONSUMED for TERMINAL-KEY."
  (let ((port (herdr-terminal-host-credit-port host)))
    (when port
      (funcall port host terminal-key consumed))))

(defun herdr-terminal-host--bridge-resize (host terminal-key _bridge columns rows)
  "Forward BRIDGE resize COLUMNS and ROWS for TERMINAL-KEY."
  (let ((port (herdr-terminal-host-resize-port host)))
    (unless port
      (signal 'herdr-terminal-host-port-error
              (list terminal-key 'resize-port)))
    (funcall port host terminal-key columns rows)))

(defun herdr-terminal-host--bridge-cleanup (host terminal-key _bridge)
  "Forward BRIDGE cleanup for TERMINAL-KEY."
  (let ((port (herdr-terminal-host-cleanup-port host)))
    (when port
      (funcall port host terminal-key))))

(defun herdr-terminal-host--bridge-lifecycle (host terminal-key bridge descriptor)
  "Record BRIDGE lifecycle DESCRIPTOR for TERMINAL-KEY and forward it."
  (setf (herdr-terminal-host-last-bridge-lifecycle host)
        (list :terminal-key terminal-key
              :descriptor descriptor))
  (when-let* ((port (herdr-terminal-host-bridge-lifecycle-port host)))
    (funcall port host terminal-key bridge descriptor))
  descriptor)

;;; Events and queries

(defun herdr-terminal-host--publish (host kind entry &optional additions)
  "Publish a host lifecycle event of KIND for ENTRY with ADDITIONS.
Event-port failures are recorded but never corrupt registry state."
  (let* ((event
          (append
           (list :type 'herdr-terminal-host/lifecycle
                 :host-id (herdr-terminal-host-id host)
                 :kind kind
                 :terminal-key
                 (and entry
                      (herdr-terminal-host--entry-terminal-key entry))
                 :terminal-id
                 (and entry
                      (herdr-terminal-host--entry-terminal-id entry))
                 :state
                 (and entry
                      (herdr-terminal-host--entry-state entry))
                 :pane-key
                 (and entry
                      (herdr-terminal-host--entry-pane-key entry))
                 :tab-key
                 (and entry
                      (herdr-terminal-host--entry-tab-key entry))
                 :attach-epoch
                 (and entry
                      (herdr-terminal-host--entry-attach-epoch entry))
                 :connection-generation
                 (and entry
                      (herdr-terminal-host--entry-connection-generation
                       entry))
                 :attach-generation
                 (and entry
                      (herdr-terminal-host--entry-attach-generation entry)))
           additions))
         (port (herdr-terminal-host-event-port host)))
    (setf (herdr-terminal-host-last-event host) event)
    (cl-incf (herdr-terminal-host-event-count host))
    (when port
      (condition-case err
          (funcall port host event)
        (error
         (setf (herdr-terminal-host-last-error host) err))))
    event))

(defun herdr-terminal-host--entry-view (entry)
  "Return public view data for ENTRY."
  (when entry
    (list :terminal-key
          (herdr-terminal-host--entry-terminal-key entry)
          :terminal-id
          (herdr-terminal-host--entry-terminal-id entry)
          :session-id
          (herdr-terminal-host--entry-session-id entry)
          :state (herdr-terminal-host--entry-state entry)
          :connection-generation
          (herdr-terminal-host--entry-connection-generation entry)
          :attach-epoch
          (herdr-terminal-host--entry-attach-epoch entry)
          :attach-generation
          (herdr-terminal-host--entry-attach-generation entry)
          :pane-key (herdr-terminal-host--entry-pane-key entry)
          :tab-key (herdr-terminal-host--entry-tab-key entry)
          :visible
          (and (herdr-terminal-host--entry-pane-key entry) t)
          :columns (herdr-terminal-host--entry-columns entry)
          :rows (herdr-terminal-host--entry-rows entry)
          :applied-columns
          (herdr-terminal-host--entry-applied-columns entry)
          :applied-rows
          (herdr-terminal-host--entry-applied-rows entry)
          :buffer (herdr-terminal-host--entry-buffer entry)
          :bridge (herdr-terminal-host--entry-bridge entry)
          :engine (herdr-terminal-host--entry-engine entry)
          :reason (herdr-terminal-host--entry-reason entry)
          :attach-count (herdr-terminal-host--entry-attach-count entry)
          :detach-count (herdr-terminal-host--entry-detach-count entry)
          :resize-count (herdr-terminal-host--entry-resize-count entry)
          :owned (herdr-terminal-host--entry-owned entry))))

(defun herdr-terminal-host--entry (host terminal-key)
  "Return HOST's entry for TERMINAL-KEY, or nil."
  (gethash terminal-key (herdr-terminal-host-entries host)))

(defun herdr-terminal-host-resolve (host terminal-key)
  "Resolve stable TERMINAL-KEY to HOST's engine, buffer and bridge view.
The return value is a plist; nil means the key is not registered."
  (herdr-terminal-host--ensure-host host)
  (herdr-terminal-host--entry-view
   (herdr-terminal-host--entry host terminal-key)))

(defun herdr-terminal-host-view (host terminal-key)
  "Return HOST's public view for TERMINAL-KEY, or nil."
  (herdr-terminal-host-resolve host terminal-key))

(defun herdr-terminal-host-terminal-buffer (host terminal-key)
  "Return HOST's terminal-owned buffer for TERMINAL-KEY."
  (plist-get (herdr-terminal-host-view host terminal-key) :buffer))

(defun herdr-terminal-host-terminal-bridge (host terminal-key)
  "Return HOST's Bridge for TERMINAL-KEY."
  (plist-get (herdr-terminal-host-view host terminal-key) :bridge))

(defun herdr-terminal-host-terminal-engine (host terminal-key)
  "Return HOST's Engine for TERMINAL-KEY."
  (plist-get (herdr-terminal-host-view host terminal-key) :engine))

(defun herdr-terminal-host-terminal-state (host terminal-key)
  "Return HOST's attachment state for TERMINAL-KEY."
  (plist-get (herdr-terminal-host-view host terminal-key) :state))

(defun herdr-terminal-host-attachment (host pane-key)
  "Return HOST's visible attachment for PANE-KEY, or nil."
  (herdr-terminal-host--ensure-host host)
  (herdr-terminal-host--entry-view
   (gethash pane-key (herdr-terminal-host-attachment-table host))))

(defun herdr-terminal-host-attachments (host &optional tab-key)
  "Return HOST's visible attachments, optionally restricted to TAB-KEY.
Ordering is deterministic by printed Pane key."
  (herdr-terminal-host--ensure-host host)
  (let (rows)
    (maphash
     (lambda (_pane entry)
       (when (or (null tab-key)
                 (equal tab-key
                        (herdr-terminal-host--entry-tab-key entry)))
         (push (herdr-terminal-host--entry-view entry) rows)))
     (herdr-terminal-host-attachment-table host))
    (sort rows
          (lambda (left right)
            (string<
             (prin1-to-string (plist-get left :pane-key))
             (prin1-to-string (plist-get right :pane-key)))))))

(defun herdr-terminal-host-stats (host)
  "Return HOST's registry and lifecycle counters."
  (herdr-terminal-host--ensure-host host)
  (list :entries (hash-table-count (herdr-terminal-host-entries host))
        :attachments
        (hash-table-count (herdr-terminal-host-attachment-table host))
        :buffers (hash-table-count (herdr-terminal-host-buffers host))
        :active-tab-key (herdr-terminal-host-active-tab-key host)
        :generation (herdr-terminal-host-generation host)
        :attach-count (herdr-terminal-host-attach-count host)
        :detach-count (herdr-terminal-host-detach-count host)
        :ended-count (herdr-terminal-host-ended-count host)
        :resize-count (herdr-terminal-host-resize-count host)
        :cleanup-count (herdr-terminal-host-cleanup-count host)
        :event-count (herdr-terminal-host-event-count host)
        :closed (herdr-terminal-host-closed host)))

;;; Buffer identity

(defun herdr-terminal-host--engine-buffer (host entry)
  "Return ENTRY's engine-owned buffer through HOST's buffer port."
  (let* ((engine (herdr-terminal-host--entry-engine entry))
         (reader (herdr-terminal-host-buffer-of host))
         (buffer (and engine (funcall reader engine))))
    (unless (or (null buffer) (bufferp buffer))
      (signal 'herdr-terminal-host-buffer-error
              (list "Buffer port did not return a buffer"
                    (herdr-terminal-host--entry-terminal-key entry)
                    buffer)))
    buffer))

(defun herdr-terminal-host--claim-buffer (host entry buffer)
  "Claim live BUFFER for ENTRY, rejecting a foreign terminal owner."
  (unless (bufferp buffer)
    (signal 'herdr-terminal-host-buffer-error
            (list "Terminal buffer must be a buffer"
                  (herdr-terminal-host--entry-terminal-key entry)
                  buffer)))
  (let* ((terminal-key
          (herdr-terminal-host--entry-terminal-key entry))
         (owner (gethash buffer (herdr-terminal-host-buffers host))))
    (when (and owner (not (equal owner terminal-key)))
      (signal 'herdr-terminal-host-buffer-error
              (list "Terminal buffer is already owned by another Terminal"
                    terminal-key owner buffer)))
    (puthash buffer terminal-key (herdr-terminal-host-buffers host))
    (setf (herdr-terminal-host--entry-buffer entry) buffer))
  buffer)

(defun herdr-terminal-host--refresh-entry-buffer (host entry strict)
  "Refresh ENTRY's buffer identity from its engine.
With STRICT, signal unless the engine currently owns a live buffer.  A
changed buffer object is always an identity error; the stable terminal
buffer is never silently replaced."
  (let* ((terminal-key
          (herdr-terminal-host--entry-terminal-key entry))
         (buffer (herdr-terminal-host--engine-buffer host entry))
         (stored (herdr-terminal-host--entry-buffer entry)))
    (when (and stored buffer (not (eq stored buffer)))
      (signal 'herdr-terminal-host-buffer-error
              (list "Terminal buffer identity changed" terminal-key
                    stored buffer)))
    (when (and strict
               (not (and buffer (buffer-live-p buffer))))
      (signal 'herdr-terminal-host-buffer-error
              (list "Terminal engine has no live buffer"
                    terminal-key buffer)))
    (when (and buffer (buffer-live-p buffer))
      (herdr-terminal-host--claim-buffer host entry buffer))
    buffer))

;;; Connection generation

(defun herdr-terminal-host--refresh-connection-generation
    (host entry generation)
  "Apply core connection GENERATION to ENTRY.
A generation older than the recorded one is stale.  A newer generation
invalidates an active Bridge channel and leaves the entry visible/lost so
the caller can attach with the new connection."
  (cond
   ((null generation) entry)
   ((not (and (integerp generation) (> generation 0)))
    (signal 'herdr-terminal-host-error
            (list "Connection generation must be a positive integer"
                  generation)))
   ((and (herdr-terminal-host--entry-connection-generation entry)
         (= generation
            (herdr-terminal-host--entry-connection-generation entry)))
    entry)
   ((and (herdr-terminal-host--entry-connection-generation entry)
         (< generation
            (herdr-terminal-host--entry-connection-generation entry)))
    :stale)
   (t
    (let ((bridge (herdr-terminal-host--entry-bridge entry))
          (state (herdr-terminal-host--entry-state entry)))
      (when (and bridge
                 (memq (herdr-terminal-bridge-state bridge)
                       '(attaching attached)))
        (condition-case err
            (herdr-terminal-bridge-lost
             bridge
             (herdr-terminal-host--entry-attach-epoch entry)
             'connection-generation-changed)
          (error
           (setf (herdr-terminal-host-last-error host) err)))
        (setf (herdr-terminal-host--entry-attach-epoch entry)
              (herdr-terminal-bridge-attach-epoch bridge)
              (herdr-terminal-host--entry-state entry) 'lost
              (herdr-terminal-host--entry-reason entry)
              'connection-generation-changed)
        (herdr-terminal-host--publish
         host 'lost entry '(:reason connection-generation-changed)))
      (when bridge
        (setf (herdr-terminal-bridge-connection-generation bridge)
              generation))
      (setf (herdr-terminal-host--entry-connection-generation entry)
            generation)
      (when (eq state 'lost)
        (setf (herdr-terminal-host--entry-state entry) 'lost))
      entry))))

;;; View creation

(defun herdr-terminal-host--build-spec (host terminal-key spec)
  "Return the effective construction plist for TERMINAL-KEY and SPEC."
  (let* ((columns (or (plist-get spec :columns)
                      (herdr-terminal-host-default-columns host)))
         (rows (or (plist-get spec :rows)
                   (herdr-terminal-host-default-rows host))))
    (herdr-terminal-host--require-dimensions columns rows)
    (list :host host
          :terminal-key terminal-key
          :terminal-id
          (herdr-terminal-host--effective-terminal-id
           terminal-key spec)
          :terminal-identity terminal-key
          :session-id
          (herdr-terminal-host--effective-session-id host spec)
          :connection-generation
          (plist-get spec :connection-generation)
          :columns columns
          :rows rows
          :buffer-name (plist-get spec :buffer-name)
          :adapter (or (plist-get spec :adapter)
                       (herdr-terminal-host-engine-adapter host)))))

(defun herdr-terminal-host--update-desired-dimensions (entry spec)
  "Update ENTRY's desired dimensions from SPEC.
Missing dimensions keep their prior value; provided dimensions must be
positive integers."
  (dolist (field '(:columns :rows))
    (let ((value (plist-get spec field)))
      (when value
        (unless (and (integerp value) (> value 0))
          (signal 'herdr-terminal-host-error
                  (list "Terminal-host dimensions must be positive integers"
                        (plist-get spec :columns)
                        (plist-get spec :rows))))
        (if (eq field :columns)
            (setf (herdr-terminal-host--entry-columns entry) value)
          (setf (herdr-terminal-host--entry-rows entry) value)))))
  entry)

(defun herdr-terminal-host--create-entry (host terminal-key spec strict)
  "Create and register an entry for TERMINAL-KEY from SPEC.
STRICT rejects a missing live engine buffer.  On failure the entry and
any partially-created engine are rolled back."
  (let* ((base (herdr-terminal-host--build-spec host terminal-key spec))
         (entry
          (herdr-terminal-host--entry-make
           :terminal-key terminal-key
           :terminal-id (plist-get base :terminal-id)
           :session-id (plist-get base :session-id)
           :state 'inactive
           :bridge nil
           :engine nil
           :buffer nil
           :connection-generation
           (plist-get base :connection-generation)
           :attach-epoch 0
           :attach-generation 0
           :pane-key nil
           :tab-key nil
           :columns (plist-get base :columns)
           :rows (plist-get base :rows)
           :applied-columns (plist-get base :columns)
           :applied-rows (plist-get base :rows)
           :reason nil
           :attach-count 0
           :detach-count 0
           :resize-count 0
           :owned t))
         bridge engine buffer)
    (puthash terminal-key entry
             (herdr-terminal-host-entries host))
    (condition-case err
        (progn
          (setq bridge
                (funcall (herdr-terminal-host-create-bridge host)
                         host base))
          (unless (herdr-terminal-bridge-p bridge)
            (signal 'herdr-terminal-host-error
                    (list "Bridge factory did not return a bridge"
                          terminal-key bridge)))
          (setf (herdr-terminal-host--entry-bridge entry) bridge)
          (let* ((input-callback
                  (lambda (bytes source)
                    (herdr-terminal-bridge-from-engine
                     bridge bytes source
                     (herdr-terminal-host--entry-attach-epoch entry))))
                 (engine-spec
                  (plist-put (copy-sequence base)
                             :input-callback input-callback)))
            (setq engine
                  (funcall (herdr-terminal-host-create-engine host)
                           host engine-spec))
            (unless (herdr-terminal-engine-p engine)
              (signal 'herdr-terminal-host-error
                      (list "Engine factory did not return an engine"
                            terminal-key engine)))
            (setf (herdr-terminal-host--entry-engine entry) engine)
            (setq buffer
                  (herdr-terminal-host--engine-buffer host entry))
            (cond
             ((and buffer (buffer-live-p buffer))
              (herdr-terminal-host--claim-buffer host entry buffer)
              (setf (herdr-terminal-host--entry-state entry) 'inactive))
             ((null buffer)
              ;; A buffer-less engine is a valid view (headless adapters and
              ;; tests).  Only a buffer that existed and died is an identity
              ;; failure.
              (when strict
                (signal 'herdr-terminal-host-buffer-error
                        (list "Terminal engine has no live buffer"
                              terminal-key buffer)))
              (setf (herdr-terminal-host--entry-state entry) 'inactive))
             (strict
              (setf (herdr-terminal-host--entry-buffer entry) buffer)
              (signal 'herdr-terminal-host-buffer-error
                      (list "Terminal engine has no live buffer"
                            terminal-key buffer)))
             (t
              (setf (herdr-terminal-host--entry-buffer entry) buffer
                    (herdr-terminal-host--entry-state entry) 'lost
                    (herdr-terminal-host--entry-reason entry)
                    'buffer-missing))))
          entry)
      (error
       (remhash terminal-key
                (herdr-terminal-host-entries host))
       (when (and engine
                  (herdr-terminal-engine-p engine)
                  (not (eq (herdr-terminal-engine-state engine) 'closed)))
         (ignore-errors (herdr-terminal-engine-close engine)))
       (signal (car err) (cdr err))))))

(defun herdr-terminal-host--ensure-view (host terminal-key spec strict)
  "Return or create ENTRY for TERMINAL-KEY from SPEC.
STRICT requires a live terminal buffer.  Returns `:stale' when SPEC's
connection generation is older than the recorded one."
  (herdr-terminal-host--require-terminal-key terminal-key)
  (let ((entry (herdr-terminal-host--entry host terminal-key)))
    (if (null entry)
        (herdr-terminal-host--create-entry
         host terminal-key spec strict)
      (let ((terminal-id (plist-get spec :terminal-id)))
        (when (and terminal-id
                   (not (equal terminal-id
                               (herdr-terminal-host--entry-terminal-id
                                entry))))
          (signal 'herdr-terminal-host-state-error
                  (list "Terminal key maps to a different Core Terminal"
                        terminal-key
                        (herdr-terminal-host--entry-terminal-id entry)
                        terminal-id))))
      (let ((refreshed
             (herdr-terminal-host--refresh-connection-generation
              host entry (plist-get spec :connection-generation))))
        (if (eq refreshed :stale)
            :stale
          (herdr-terminal-host--update-desired-dimensions entry spec)
          (herdr-terminal-host--refresh-entry-buffer host entry strict)
          entry)))))

(cl-defun herdr-terminal-host-register-view
    (host terminal-key
          &key terminal-id session-id connection-generation
               buffer-name columns rows adapter (strict-buffer t))
  "Register or reuse the terminal view for stable TERMINAL-KEY.

The Bridge and Engine are created at most once per key.  Later calls
reuse the same bridge, engine and terminal buffer; only a newer
connection generation or explicit dimensions change the view.  A stale
connection generation returns the current view unchanged.  ADAPTER is
forwarded to the Engine factory.  STRICT-BUFFER requires a live
terminal-owned buffer; callers with headless Engine adapters pass nil
and take the buffer-less view."
  (herdr-terminal-host--ensure-open host 'register-view)
  (let* ((spec (list :terminal-id terminal-id
                     :session-id session-id
                     :connection-generation connection-generation
                     :buffer-name buffer-name
                     :columns columns
                     :rows rows
                     :adapter adapter))
         (result
          (herdr-terminal-host--ensure-view
           host terminal-key spec (and strict-buffer t))))
    (if (eq result :stale)
        (herdr-terminal-host-view host terminal-key)
      (herdr-terminal-host--entry-view result))))

;;; Pane request normalisation and attachment state

(defun herdr-terminal-host--normalize-panes (_host panes)
  "Validate and return PANES for HOST in deterministic request order.
Each Pane appears at most once.  When several Pane entries reference the
same Terminal, the first entry wins; the Bridge has one attach channel
per Terminal.  All input is validated before any registry mutation."
  (unless (listp panes)
    (signal 'herdr-terminal-host-error
            (list "Pane request must be a list" panes)))
  (let ((pane-keys (make-hash-table :test #'equal))
        (terminal-keys (make-hash-table :test #'equal))
        result)
    (dolist (spec panes)
      (unless (listp spec)
        (signal 'herdr-terminal-host-error
                (list "Pane request entry must be a plist" spec)))
      (let ((pane-key (plist-get spec :pane-key))
            (terminal-key (plist-get spec :terminal-key))
            (connection-generation
             (plist-get spec :connection-generation)))
        (unless pane-key
          (signal 'herdr-terminal-host-error
                  (list "Pane request entry requires a Pane key" spec)))
        (herdr-terminal-host--require-terminal-key terminal-key)
        (when (gethash pane-key pane-keys)
          (signal 'herdr-terminal-host-error
                  (list "Pane request contains a duplicate Pane key"
                        pane-key)))
        (puthash pane-key t pane-keys)
        (when connection-generation
          (unless (and (integerp connection-generation)
                       (> connection-generation 0))
            (signal 'herdr-terminal-host-error
                    (list "Connection generation must be a positive integer"
                          connection-generation))))
        (dolist (field '(:columns :rows))
          (let ((value (plist-get spec field)))
            (when value
              (unless (and (integerp value) (> value 0))
                (signal 'herdr-terminal-host-error
                        (list "Terminal-host dimensions must be positive integers"
                              (plist-get spec :columns)
                              (plist-get spec :rows)))))))
        (unless (gethash terminal-key terminal-keys)
          (puthash terminal-key t terminal-keys)
          (push (copy-sequence spec) result))))
    (nreverse result)))

(defun herdr-terminal-host--detach-entry (host entry &optional preserve-lost)
  "Detach and unmap ENTRY while retaining its engine and buffer.
PRESERVE-LOST keeps an already-lost state instead of reporting detached."
  (let* ((pane-key (herdr-terminal-host--entry-pane-key entry))
         (tab-key (herdr-terminal-host--entry-tab-key entry))
         (prior-state (herdr-terminal-host--entry-state entry))
         (bridge (herdr-terminal-host--entry-bridge entry)))
    (when (and bridge
               (memq (herdr-terminal-bridge-state bridge)
                     '(attaching attached)))
      (condition-case err
          (herdr-terminal-bridge-detach
           bridge
           (herdr-terminal-host--entry-attach-epoch entry))
        (error
         (setf (herdr-terminal-host-last-error host) err)))
      (setf (herdr-terminal-host--entry-attach-epoch entry)
            (herdr-terminal-bridge-attach-epoch bridge)))
    (setf (herdr-terminal-host--entry-state entry)
          (if (and preserve-lost (eq prior-state 'lost))
              'lost
            'detached)
          (herdr-terminal-host--entry-attach-generation entry) 0
          (herdr-terminal-host--entry-pane-key entry) nil
          (herdr-terminal-host--entry-tab-key entry) nil)
    (when pane-key
      (remhash pane-key
               (herdr-terminal-host-attachment-table host)))
    (when (memq prior-state '(attaching attached lost))
      (cl-incf (herdr-terminal-host--entry-detach-count entry))
      (cl-incf (herdr-terminal-host-detach-count host))
      (herdr-terminal-host--publish
       host 'detach entry
       (list :prior-state prior-state
             :pane-key pane-key
             :tab-key tab-key)))
    entry))

(defun herdr-terminal-host--apply-resize (host entry)
  "Apply ENTRY's desired dimensions when the Bridge is attached."
  (when (and (eq (herdr-terminal-host--entry-state entry) 'attached)
             (herdr-terminal-host--entry-pane-key entry))
    (let ((columns (herdr-terminal-host--entry-columns entry))
          (rows (herdr-terminal-host--entry-rows entry))
          (bridge (herdr-terminal-host--entry-bridge entry)))
      (cond
       ((null bridge)
        (signal 'herdr-terminal-host-state-error
                (list 'resize 'missing-bridge
                      (herdr-terminal-host--entry-terminal-key entry))))
       ((not (eq (herdr-terminal-bridge-state bridge) 'attached))
        ;; The entry still records an attachment the Bridge no longer has.
        :deferred)
       ((and (= columns
                (herdr-terminal-host--entry-applied-columns entry))
             (= rows
                (herdr-terminal-host--entry-applied-rows entry)))
        :unchanged)
       (t
        (let ((applied
               (herdr-terminal-bridge-resize
                bridge columns rows
                (herdr-terminal-host--entry-attach-epoch entry))))
          (if (null applied)
              :stale
            (setf (herdr-terminal-host--entry-applied-columns entry)
                  columns
                  (herdr-terminal-host--entry-applied-rows entry)
                  rows)
            (cl-incf (herdr-terminal-host--entry-resize-count entry))
            (cl-incf (herdr-terminal-host-resize-count host))
            (herdr-terminal-host--publish
             host 'resize entry
             (list :columns columns :rows rows))
            applied)))))))

(defun herdr-terminal-host--attach-entry (host entry spec generation)
  "Attach ENTRY to the Pane described by SPEC under GENERATION."
  (let ((pane-key (plist-get spec :pane-key))
        (tab-key (plist-get spec :tab-key))
        (bridge-state (and (herdr-terminal-host--entry-bridge entry)
                           (herdr-terminal-bridge-state
                            (herdr-terminal-host--entry-bridge entry)))))
    (herdr-terminal-host--update-desired-dimensions entry spec)
    (cond
     ((and (eq (herdr-terminal-host--entry-state entry) 'attached)
           (eq bridge-state 'attached)
           (equal pane-key
                  (herdr-terminal-host--entry-pane-key entry))
           (equal tab-key
                  (herdr-terminal-host--entry-tab-key entry)))
      (setf (herdr-terminal-host--entry-attach-generation entry)
            generation)
      (herdr-terminal-host--apply-resize host entry)
      entry)
     ((and (eq (herdr-terminal-host--entry-state entry) 'attaching)
           (eq bridge-state 'attaching)
           (equal pane-key
                  (herdr-terminal-host--entry-pane-key entry))
           (equal tab-key
                  (herdr-terminal-host--entry-tab-key entry))
           (equal generation
                  (herdr-terminal-host--entry-attach-generation entry)))
      entry)
     (t
      (when (and (herdr-terminal-host--entry-pane-key entry)
                 (not (and (equal pane-key
                                  (herdr-terminal-host--entry-pane-key
                                   entry))
                           (equal tab-key
                                  (herdr-terminal-host--entry-tab-key
                                   entry)))))
        (herdr-terminal-host--detach-entry
         host entry
         (eq (herdr-terminal-host--entry-state entry) 'lost)))
      (when (memq bridge-state
                  '(attaching attached))
        (herdr-terminal-host--detach-entry host entry nil))
      (let ((buffer
             (herdr-terminal-host--refresh-entry-buffer host entry nil)))
        (if (and buffer (not (buffer-live-p buffer)))
            (progn
              (setf (herdr-terminal-host--entry-state entry) 'lost
                    (herdr-terminal-host--entry-reason entry)
                    'buffer-missing
                    (herdr-terminal-host--entry-pane-key entry) pane-key
                    (herdr-terminal-host--entry-tab-key entry) tab-key
                    (herdr-terminal-host--entry-attach-generation entry)
                    generation)
              (puthash pane-key entry
                       (herdr-terminal-host-attachment-table host))
              (herdr-terminal-host--publish
               host 'lost entry '(:reason buffer-missing))
              entry)
          (let ((bridge (herdr-terminal-host--entry-bridge entry))
                (engine (herdr-terminal-host--entry-engine entry)))
            (unless bridge
              (signal 'herdr-terminal-host-state-error
                      (list 'attach 'missing-bridge
                            (herdr-terminal-host--entry-terminal-key
                             entry))))
            (when (eq (herdr-terminal-bridge-state bridge) 'ended)
              (signal 'herdr-terminal-host-state-error
                      (list 'attach 'ended
                            (herdr-terminal-host--entry-terminal-key
                             entry))))
            (when (memq (herdr-terminal-bridge-state bridge)
                        '(attaching attached))
              (herdr-terminal-bridge-detach
               bridge
               (herdr-terminal-bridge-attach-epoch bridge)))
            (herdr-terminal-bridge-attach bridge engine)
            (setf (herdr-terminal-host--entry-attach-epoch entry)
                  (herdr-terminal-bridge-attach-epoch bridge)
                  (herdr-terminal-host--entry-attach-generation entry)
                  generation
                  (herdr-terminal-host--entry-state entry) 'attaching
                  (herdr-terminal-host--entry-reason entry) nil
                  (herdr-terminal-host--entry-pane-key entry) pane-key
                  (herdr-terminal-host--entry-tab-key entry) tab-key)
            (puthash pane-key entry
                     (herdr-terminal-host-attachment-table host))
            (cl-incf (herdr-terminal-host--entry-attach-count entry))
            (cl-incf (herdr-terminal-host-attach-count host))
            (herdr-terminal-host--publish host 'attach entry)
            (let ((confirm
                   (herdr-terminal-host-confirm-attach host)))
              (when (and confirm
                         (funcall confirm
                                  host
                                  (herdr-terminal-host--entry-view
                                   entry)))
                (herdr-terminal-host-attached
                 host
                 (herdr-terminal-host--entry-terminal-key entry)
                 (herdr-terminal-host--entry-attach-epoch entry)
                 generation)))
            entry)))))))

;;; Activation and confirmation

(cl-defun herdr-terminal-host-activate-tab
    (host tab-key panes &optional generation)
  "Make TAB-KEY the active Tab and attach PANES.

Every PANE is a plist with `:pane-key', `:terminal-key' and optional
`:columns', `:rows', `:connection-generation', `:terminal-id',
`:session-id' and `:buffer-name'.  Views are created or reused through
the host factory ports.  Attachments outside PANES, or in another Tab,
are detached while their engine and buffer are retained.  The same call
is idempotent for an unchanged Pane set.

GENERATION guards a Space/Tab transaction: a stale generation returns
`:status stale' and changes nothing."
  (herdr-terminal-host--ensure-open host 'activate-tab)
  (unless (herdr-terminal-host--generation-current-p host generation)
    (cl-return-from herdr-terminal-host-activate-tab
      (herdr-terminal-host--stale-result host generation)))
  (let* ((generation (herdr-terminal-host-generation host))
         (specs (herdr-terminal-host--normalize-panes host panes))
         (by-terminal (make-hash-table :test #'equal))
         (ensured (make-hash-table :test #'equal))
         skipped)
    (dolist (spec specs)
      (puthash (plist-get spec :terminal-key) spec by-terminal))
    ;; Create/reuse all requested views before changing visible mappings.
    (dolist (spec specs)
      (let* ((terminal-key (plist-get spec :terminal-key))
             (entry
              (herdr-terminal-host--ensure-view
               host terminal-key spec nil)))
        (if (eq entry :stale)
            (push terminal-key skipped)
          (puthash terminal-key entry ensured))))
    ;; Detach every visible attachment that is not retained by this request.
    (let (snapshot)
      (maphash
       (lambda (pane-key entry)
         (push (cons pane-key entry) snapshot))
       (herdr-terminal-host-attachment-table host))
      (dolist (pair snapshot)
        (let* ((pane-key (car pair))
               (entry (cdr pair))
               (terminal-key
                (herdr-terminal-host--entry-terminal-key entry))
               (spec (gethash terminal-key by-terminal)))
          (unless (and spec
                       (equal pane-key (plist-get spec :pane-key))
                       (equal tab-key
                              (herdr-terminal-host--entry-tab-key entry)))
            (herdr-terminal-host--detach-entry
             host entry
             (eq (herdr-terminal-host--entry-state entry) 'lost))))))
    (setf (herdr-terminal-host-active-tab-key host) tab-key)
    (dolist (spec specs)
      (let* ((terminal-key (plist-get spec :terminal-key))
             (entry (gethash terminal-key ensured)))
        (when entry
          (herdr-terminal-host--attach-entry
           host entry
           (plist-put (copy-sequence spec) :tab-key tab-key)
           generation))))
    (list :status 'active
          :generation generation
          :tab-key tab-key
          :attachments
          (herdr-terminal-host-attachments host tab-key)
          :skipped (nreverse skipped))))

(defun herdr-terminal-host-attached
    (host terminal-key &optional attach-epoch generation)
  "Confirm the attach for TERMINAL-KEY at ATTACH-EPOCH.
GENERATION defaults to HOST's current transaction generation.  A stale
generation, stale epoch or non-attaching Bridge returns `:stale' and
leaves state untouched.  Duplicate confirmations are idempotent."
  (herdr-terminal-host--ensure-open host 'attached)
  (let ((entry (herdr-terminal-host--entry host terminal-key)))
    (cond
     ((null entry) nil)
     ((eq (herdr-terminal-host--entry-state entry) 'ended) nil)
     (t
      (let* ((effective-generation
              (or generation
                  (herdr-terminal-host-generation host)))
             (effective-epoch
              (or attach-epoch
                  (herdr-terminal-host--entry-attach-epoch entry)))
             (bridge (herdr-terminal-host--entry-bridge entry)))
        (cond
         ((not (equal effective-generation
                      (herdr-terminal-host-generation host)))
          :stale)
         ((not (equal effective-generation
                      (herdr-terminal-host--entry-attach-generation
                       entry)))
          :stale)
         ((not (equal effective-epoch
                      (herdr-terminal-host--entry-attach-epoch entry)))
          :stale)
         ((eq (herdr-terminal-host--entry-state entry) 'attached)
          (herdr-terminal-host--apply-resize host entry)
          (herdr-terminal-host--entry-view entry))
         ((not (eq (herdr-terminal-host--entry-state entry) 'attaching))
          :stale)
         ((or (null bridge)
              (not (memq (herdr-terminal-bridge-state bridge)
                         '(attaching attached)))
              (null (herdr-terminal-bridge-attached
                     bridge effective-epoch)))
          :stale)
         (t
          (setf (herdr-terminal-host--entry-state entry) 'attached
                (herdr-terminal-host--entry-reason entry) nil)
          (herdr-terminal-host--publish host 'attach entry)
          (herdr-terminal-host--apply-resize host entry)
          (herdr-terminal-host--entry-view entry))))))))

;;; Lifecycle transitions

(defun herdr-terminal-host-lost
    (host terminal-key &optional attach-epoch reason generation)
  "Mark TERMINAL-KEY lost and retain its engine, buffer and Pane mapping.
A duplicate lost observation is idempotent.  A stale attach epoch or an
explicit stale GENERATION returns `:stale' without mutating the entry."
  (herdr-terminal-host--ensure-open host 'lost)
  (let ((entry (herdr-terminal-host--entry host terminal-key)))
    (cond
     ((null entry) nil)
     ((eq (herdr-terminal-host--entry-state entry) 'lost)
      (herdr-terminal-host--entry-view entry))
     ((eq (herdr-terminal-host--entry-state entry) 'ended) nil)
     ((and generation
           (not (herdr-terminal-host--generation-current-p
                 host generation)))
      :stale)
     (t
      (let ((effective-epoch
             (or attach-epoch
                 (herdr-terminal-host--entry-attach-epoch entry)))
            (bridge (herdr-terminal-host--entry-bridge entry)))
        (if (and attach-epoch
                 (not (equal effective-epoch
                             (herdr-terminal-host--entry-attach-epoch
                              entry))))
            :stale
          (when (and bridge
                     (memq (herdr-terminal-bridge-state bridge)
                           '(attaching attached)))
            (condition-case err
                (herdr-terminal-bridge-lost
                 bridge effective-epoch reason)
              (error
               (setf (herdr-terminal-host-last-error host) err)))
            (setf (herdr-terminal-host--entry-attach-epoch entry)
                  (herdr-terminal-bridge-attach-epoch bridge)))
          (setf (herdr-terminal-host--entry-state entry) 'lost
                (herdr-terminal-host--entry-reason entry) reason
                (herdr-terminal-host--entry-attach-generation entry) 0)
          (herdr-terminal-host--publish
           host 'lost entry (list :reason reason))
          (herdr-terminal-host--entry-view entry)))))))

(defun herdr-terminal-host-restarted
    (host terminal-key &optional attach-epoch reason)
  "Record a Core restart for TERMINAL-KEY and retain the Engine view.
A stale attach epoch returns `:stale' without mutating the entry."
  (herdr-terminal-host--ensure-open host 'restarted)
  (let ((entry (herdr-terminal-host--entry host terminal-key)))
    (cond
     ((null entry) nil)
     ((eq (herdr-terminal-host--entry-state entry) 'ended) nil)
     (t
      (let ((effective-epoch
             (or attach-epoch
                 (herdr-terminal-host--entry-attach-epoch entry)))
            (bridge (herdr-terminal-host--entry-bridge entry)))
        (cond
         ((and attach-epoch
               (not (equal effective-epoch
                           (herdr-terminal-host--entry-attach-epoch
                            entry))))
          :stale)
         ((null bridge) nil)
         (t
          (herdr-terminal-bridge-restarted
           bridge effective-epoch reason)
          (setf (herdr-terminal-host--entry-attach-epoch entry)
                (herdr-terminal-bridge-attach-epoch bridge)
                (herdr-terminal-host--entry-attach-generation entry) 0)
          (when (eq (herdr-terminal-bridge-state bridge) 'lost)
            (setf (herdr-terminal-host--entry-state entry) 'lost
                  (herdr-terminal-host--entry-reason entry) reason))
          (herdr-terminal-host--publish
           host 'restarted entry (list :reason reason))
          (herdr-terminal-host--entry-view entry))))))))

(defun herdr-terminal-host-attach-failed
    (host terminal-key attach-epoch reason &optional generation)
  "Mark a failed attach for TERMINAL-KEY at ATTACH-EPOCH as lost.
The Pane mapping and terminal buffer are retained for retry."
  (herdr-terminal-host--ensure-open host 'attach-failed)
  (let* ((entry (herdr-terminal-host--entry host terminal-key))
         (effective-generation
          (or generation
              (herdr-terminal-host-generation host))))
    (cond
     ((null entry) nil)
     ((not (eq (herdr-terminal-host--entry-state entry) 'attaching))
      :stale)
     ((not (equal effective-generation
                  (herdr-terminal-host-generation host)))
      :stale)
     ((not (equal effective-generation
                  (herdr-terminal-host--entry-attach-generation entry)))
      :stale)
     ((not (equal attach-epoch
                  (herdr-terminal-host--entry-attach-epoch entry)))
      :stale)
     (t
      (herdr-terminal-host-lost
       host terminal-key attach-epoch
       (or reason 'attach-failed)
       effective-generation)))))

(defun herdr-terminal-host-detach-terminal
    (host terminal-key &optional attach-epoch generation)
  "Detach TERMINAL-KEY from its Pane, retaining the engine and buffer.
An explicit stale epoch or stale GENERATION returns `:stale'."
  (herdr-terminal-host--ensure-open host 'detach-terminal)
  (let ((entry (herdr-terminal-host--entry host terminal-key)))
    (cond
     ((null entry) nil)
     ((and generation
           (not (herdr-terminal-host--generation-current-p
                 host generation)))
      :stale)
     ((and attach-epoch
           (not (equal attach-epoch
                       (herdr-terminal-host--entry-attach-epoch entry))))
      :stale)
     ((memq (herdr-terminal-host--entry-state entry)
            '(detached inactive))
      (herdr-terminal-host--entry-view entry))
     (t
      (herdr-terminal-host--detach-entry host entry nil)
      (herdr-terminal-host--entry-view entry)))))

(defun herdr-terminal-host-deactivate-tab (host tab-key &optional generation)
  "Detach every visible attachment belonging to TAB-KEY.
Engines and buffers remain alive.  Repeating the call is idempotent."
  (herdr-terminal-host--ensure-open host 'deactivate-tab)
  (if (not (herdr-terminal-host--generation-current-p host generation))
      (list :status 'stale
            :generation (herdr-terminal-host-generation host)
            :requested-generation generation
            :tab-key tab-key)
    (let (snapshot detached)
      (maphash
       (lambda (pane-key entry)
         (when (equal tab-key
                      (herdr-terminal-host--entry-tab-key entry))
           (push (cons pane-key entry) snapshot)))
       (herdr-terminal-host-attachment-table host))
      (dolist (pair snapshot)
        (push (herdr-terminal-host--entry-terminal-key (cdr pair))
              detached)
        (herdr-terminal-host--detach-entry
         host (cdr pair)
         (eq (herdr-terminal-host--entry-state (cdr pair)) 'lost)))
      (when (equal tab-key
                   (herdr-terminal-host-active-tab-key host))
        (setf (herdr-terminal-host-active-tab-key host) nil))
      (list :status 'deactivated
            :tab-key tab-key
            :detached
            (sort (nreverse detached)
                  (lambda (left right)
                    (string< (prin1-to-string left)
                             (prin1-to-string right))))))))

(cl-defun herdr-terminal-host-reattach
    (host terminal-key
          &key pane-key tab-key columns rows generation)
  "Reattach a retained TERMINAL-KEY view to its Pane.
PANE-KEY and TAB-KEY default to the entry's last visible mapping; columns
and rows default to the current desired size.  A stale GENERATION returns
`:stale'.  An attached, unchanged view is an idempotent no-op."
  (herdr-terminal-host--ensure-open host 'reattach)
  (let ((entry (herdr-terminal-host--entry host terminal-key)))
    (cond
     ((null entry) nil)
     ((not (herdr-terminal-host--generation-current-p host generation))
      :stale)
     (t
      (let* ((pane-key (or pane-key
                           (herdr-terminal-host--entry-pane-key entry)))
             (tab-key (or tab-key
                          (herdr-terminal-host--entry-tab-key entry)
                          (herdr-terminal-host-active-tab-key host)))
             (effective-columns
              (or columns
                  (herdr-terminal-host--entry-columns entry)))
             (effective-rows
              (or rows
                  (herdr-terminal-host--entry-rows entry))))
        (unless pane-key
          (signal 'herdr-terminal-host-error
                  (list "Reattach requires a Pane key"
                        terminal-key)))
        (unless tab-key
          (signal 'herdr-terminal-host-error
                  (list "Reattach requires a Tab key"
                        terminal-key)))
        (herdr-terminal-host--require-dimensions
         effective-columns effective-rows)
        (herdr-terminal-host--attach-entry
         host entry
         (list :pane-key pane-key
               :terminal-key terminal-key
               :tab-key tab-key
               :columns effective-columns
               :rows effective-rows)
         (or generation
             (herdr-terminal-host-generation host)))
        (herdr-terminal-host--entry-view entry))))))

;;; Resize and input

(defun herdr-terminal-host-resize
    (host pane-key columns rows &optional generation)
  "Resize the visible attachment for PANE-KEY to COLUMNS by ROWS.

Returns `:unchanged' when the Pane already has these applied dimensions,
`:deferred' when the Bridge is not attached yet (the size is applied after
confirmation), `:stale' for a stale GENERATION, and (COLUMNS . ROWS) when
the resize reached the Bridge.  Nil means no such visible Pane.  Invalid
dimensions signal before any state changes."
  (herdr-terminal-host--ensure-open host 'resize)
  (herdr-terminal-host--require-dimensions columns rows)
  (if (not (herdr-terminal-host--generation-current-p host generation))
      :stale
    (let ((entry
           (gethash pane-key
                    (herdr-terminal-host-attachment-table host))))
      (cond
       ((null entry) nil)
       (t
        (herdr-terminal-host--update-desired-dimensions
         entry (list :columns columns :rows rows))
        (pcase (herdr-terminal-host--entry-state entry)
          ('attached
           (if (and (= columns
                       (herdr-terminal-host--entry-applied-columns
                        entry))
                    (= rows
                       (herdr-terminal-host--entry-applied-rows entry)))
               :unchanged
             (or (herdr-terminal-host--apply-resize host entry)
                 :deferred)))
          ((or 'attaching 'lost) :deferred)
          (_ :deferred)))))))

(defun herdr-terminal-host-request-resize
    (host terminal-key columns rows &optional attach-epoch)
  "Forward a window-requested size for TERMINAL-KEY to the resize port.

The Engine keeps reporting its applied size: only the resize port runs.
Return (COLUMNS . ROWS) when the port accepted the request, `:stale' for
an old ATTACH-EPOCH, and nil when the entry is not attached."
  (herdr-terminal-host--ensure-open host 'request-resize)
  (herdr-terminal-host--require-dimensions columns rows)
  (let* ((entry (herdr-terminal-host--entry host terminal-key))
         (bridge (and entry
                      (herdr-terminal-host--entry-bridge entry))))
    (cond
     ((null entry) nil)
     ((and attach-epoch
           (not (equal attach-epoch
                       (herdr-terminal-host--entry-attach-epoch entry))))
      :stale)
     ((not (eq (herdr-terminal-host--entry-state entry) 'attached)) nil)
     ((or (null bridge)
          (not (eq (herdr-terminal-bridge-state bridge) 'attached)))
      nil)
     (t
      (herdr-terminal-host--bridge-resize
       host terminal-key bridge columns rows)
      (cons columns rows)))))

(defun herdr-terminal-host-send
    (host terminal-key bytes &optional source generation)
  "Send BYTES to TERMINAL-KEY through its Bridge with explicit SOURCE.
SOURCE defaults to the Bridge's dynamic outbound source, never to bytes
sniffing, and must be `user' or `automatic'.  A stale GENERATION returns
`:stale'.  The entry must be attached."
  (herdr-terminal-host--ensure-open host 'send)
  (unless (stringp bytes)
    (signal 'herdr-terminal-host-error
            (list "Terminal input must be a string" bytes)))
  (if (not (herdr-terminal-host--generation-current-p host generation))
      :stale
    (let* ((entry (herdr-terminal-host--entry host terminal-key))
           (source (or source herdr-terminal-bridge-outbound-source))
           (bridge (and entry
                        (herdr-terminal-host--entry-bridge entry))))
      (unless entry
        (signal 'herdr-terminal-host-error
                (list "Unknown Terminal key" terminal-key)))
      (unless (memq source herdr-terminal-host-valid-sources)
        (signal 'herdr-terminal-host-error
                (list "Invalid terminal input source" source)))
      (unless (eq (herdr-terminal-host--entry-state entry) 'attached)
        (signal 'herdr-terminal-host-state-error
                (list 'send
                      (herdr-terminal-host--entry-state entry))))
      (unless bridge
        (signal 'herdr-terminal-host-state-error
                (list 'send 'missing-bridge terminal-key)))
      (herdr-terminal-bridge-send
       bridge bytes source
       (herdr-terminal-host--entry-attach-epoch entry)))))

(defun herdr-terminal-host-send-user (host terminal-key bytes &optional generation)
  "Send user input BYTES to TERMINAL-KEY."
  (herdr-terminal-host-send
   host terminal-key bytes 'user generation))

(defun herdr-terminal-host-send-automatic
    (host terminal-key bytes &optional generation)
  "Send known terminal-generated BYTES to TERMINAL-KEY as automatic input."
  (herdr-terminal-host-send
   host terminal-key bytes 'automatic generation))

(defun herdr-terminal-host-call-automatic (host function)
  "Call zero-argument FUNCTION with Bridge/Engine outbound source automatic."
  (herdr-terminal-host--ensure-open host 'call-automatic)
  (herdr-terminal-bridge-call-automatic function))

(defun herdr-terminal-host-feed
    (host terminal-key bytes &optional attach-epoch)
  "Feed program BYTES to TERMINAL-KEY's Engine through its Bridge.
An old ATTACH-EPOCH is discarded by the Bridge.  The entry must be
attached; unknown keys signal."
  (herdr-terminal-host--ensure-open host 'feed)
  (let* ((entry (herdr-terminal-host--entry host terminal-key))
         (bridge (and entry
                      (herdr-terminal-host--entry-bridge entry))))
    (unless entry
      (signal 'herdr-terminal-host-error
              (list "Unknown Terminal key" terminal-key)))
    (unless bridge
      (signal 'herdr-terminal-host-state-error
              (list 'feed 'missing-bridge terminal-key)))
    (herdr-terminal-bridge-feed
     bridge bytes
     (or attach-epoch
         (herdr-terminal-host--entry-attach-epoch entry)))))

;;; Ended and cleanup

(defun herdr-terminal-host-ended
    (host terminal-key &optional attach-epoch reason generation)
  "End TERMINAL-KEY after Core confirms termination.

The matching Pane mapping and registry entry are removed.  `ended' is
idempotent; a stale epoch or explicit stale GENERATION returns `:stale'
without removing the current attachment.  This never kills a user buffer."
  (herdr-terminal-host--ensure-open host 'ended)
  (let ((entry (herdr-terminal-host--entry host terminal-key)))
    (cond
     ((null entry) 'ended)
     ((and generation
           (not (herdr-terminal-host--generation-current-p
                 host generation)))
      :stale)
     ((and attach-epoch
           (not (equal attach-epoch
                       (herdr-terminal-host--entry-attach-epoch entry))))
      :stale)
     ((eq (herdr-terminal-host--entry-state entry) 'ended) 'ended)
     (t
      (let* ((bridge (herdr-terminal-host--entry-bridge entry))
             (engine (herdr-terminal-host--entry-engine entry))
             (buffer (herdr-terminal-host--entry-buffer entry))
             (pane-key (herdr-terminal-host--entry-pane-key entry))
             (effective-epoch
              (or attach-epoch
                  (herdr-terminal-host--entry-attach-epoch entry)))
             stale)
        (condition-case err
            (cond
             (bridge
              (unless (herdr-terminal-bridge-ended
                       bridge effective-epoch reason)
                (setq stale t)))
             ((and engine
                   (herdr-terminal-engine-p engine)
                   (not (eq (herdr-terminal-engine-state engine)
                            'closed)))
              (herdr-terminal-engine-close engine)))
          (error
           ;; Bridge ended already closed the engine under unwind-protect;
           ;; registry cleanup must still complete.
           (setf (herdr-terminal-host-last-error host) err)))
        (if stale
            :stale
          (progn
            (when (and bridge
                       (herdr-terminal-engine-p engine)
                       (not (eq (herdr-terminal-engine-state engine)
                                'closed)))
              (ignore-errors (herdr-terminal-engine-close engine)))
            (when pane-key
              (remhash pane-key
                       (herdr-terminal-host-attachment-table host)))
            (remhash terminal-key
                     (herdr-terminal-host-entries host))
            (when (and buffer
                       (eq (gethash buffer
                                    (herdr-terminal-host-buffers host))
                           terminal-key))
              (remhash buffer
                       (herdr-terminal-host-buffers host)))
            (setf (herdr-terminal-host--entry-state entry) 'ended
                  (herdr-terminal-host--entry-pane-key entry) nil
                  (herdr-terminal-host--entry-tab-key entry) nil)
            (cl-incf (herdr-terminal-host-ended-count host))
            (herdr-terminal-host--publish
             host 'ended entry
             (list :reason reason :buffer buffer))
            'ended)))))))

(defun herdr-terminal-host-stop (host)
  "Stop HOST and release every host-owned terminal attachment.

Each registered terminal is ended through its Bridge, closing the
terminal-owned engine buffer.  User buffers, foreign side windows and
Pane Host windows are never touched.  Repeating the call is idempotent."
  (unless (herdr-terminal-host-p host)
    (signal 'herdr-terminal-host-error
            (list "Expected a Herdr terminal host" host)))
  (if (herdr-terminal-host-closed host)
      (list :status 'closed
            :terminals 0
            :attachments 0)
    (let* ((keys
            (let (values)
              (maphash (lambda (key _entry) (push key values))
                       (herdr-terminal-host-entries host))
              values))
           (attachments
            (hash-table-count
             (herdr-terminal-host-attachment-table host))))
      (dolist (terminal-key keys)
        (condition-case err
            (herdr-terminal-host-ended host terminal-key nil 'stop)
          (error
           (setf (herdr-terminal-host-last-error host) err)
           (let ((entry
                  (herdr-terminal-host--entry host terminal-key)))
             (when entry
               (let ((engine
                      (herdr-terminal-host--entry-engine entry)))
                 (when (and engine
                            (herdr-terminal-engine-p engine)
                            (not (eq (herdr-terminal-engine-state engine)
                                     'closed)))
                   (ignore-errors
                     (herdr-terminal-engine-close engine))))
               (let ((pane
                      (herdr-terminal-host--entry-pane-key entry)))
                 (when pane
                   (remhash pane
                            (herdr-terminal-host-attachment-table host))))
               (remhash terminal-key
                        (herdr-terminal-host-entries host)))))))
      ;; Defensive sweep: never leave a host-owned engine alive.
      (maphash
       (lambda (_key entry)
         (let ((engine (herdr-terminal-host--entry-engine entry)))
           (when (and engine
                      (herdr-terminal-engine-p engine)
                      (not (eq (herdr-terminal-engine-state engine)
                               'closed)))
             (ignore-errors (herdr-terminal-engine-close engine)))))
       (herdr-terminal-host-entries host))
      (clrhash (herdr-terminal-host-entries host))
      (clrhash (herdr-terminal-host-attachment-table host))
      (clrhash (herdr-terminal-host-buffers host))
      (setf (herdr-terminal-host-active-tab-key host) nil
            (herdr-terminal-host-closed host) t)
      (cl-incf (herdr-terminal-host-cleanup-count host))
      (herdr-terminal-host--publish
       host 'cleanup nil
       (list :terminals (length keys)
             :attachments attachments))
      (list :status 'stopped
            :terminals (length keys)
            :attachments attachments
            :cleanup-count
            (herdr-terminal-host-cleanup-count host)))))

(defun herdr-terminal-host-cleanup (host)
  "Idempotently clean HOST's terminal-owned attachments.
Compatibility spelling for `herdr-terminal-host-stop'."
  (herdr-terminal-host-stop host))

(provide 'herdr-terminal-host)

;;; herdr-terminal-host.el ends here
