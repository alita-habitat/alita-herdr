;;; herdr-app.el --- Herdr composition root and binding manifest -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; The app is the only composition root.  It creates the one runtime, session
;; and active layout, registers narrow dispatch/commit handlers, and installs
;; control edges from the single static binding manifest.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'herdr-event)
(require 'herdr-runtime)
(require 'herdr-transport)
(require 'herdr-session)
(require 'herdr-session-pane-projection)
(require 'herdr-session-pane-mutation)
(require 'herdr-terminal-engine)
(require 'herdr-terminal-bridge)
(require 'herdr-terminal-host)
(require 'herdr-layout)
(require 'herdr-layout-window-commands)
(require 'herdr-commands)
(require 'herdr-commands-visibility)
(herdr-commands-visibility-install)

(declare-function ghostel-ensure-module "ghostel-module-install" ())
(declare-function herdr-ghostel-compat-disable "herdr-ghostel-compat" ())
(declare-function herdr-ghostel-compat-disable-command-prefix
                  "herdr-ghostel-compat" ())
(declare-function herdr-ghostel-compat-enable "herdr-ghostel-compat" ())
(declare-function herdr-ghostel-compat-enable-command-prefix
                  "herdr-ghostel-compat" ())
(declare-function herdr-ghostel-display-configure-buffer
                  "herdr-ghostel-display" (&optional buffer-or-name))
(declare-function herdr-ghostel-display-unconfigure-buffer
                  "herdr-ghostel-display" (&optional buffer-or-name))
(declare-function herdr-layout-space-close-descriptor
                  "herdr-layout" (layout space-key))

(define-error 'herdr-app-error "Herdr application contract error")
(define-error 'herdr-app-already-initialized
  "Herdr application is already initialized"
  'herdr-app-error)
(define-error 'herdr-app-connection-error
  "Herdr connection lifecycle error"
  'herdr-app-error)
(define-error 'herdr-app-terminal-error
  "Herdr terminal integration error"
  'herdr-app-error)
(define-error 'herdr-binding-error "Herdr binding contract error")
(define-error 'herdr-binding-unregistered
  "Herdr binding is not in the manifest or is inactive"
  'herdr-binding-error)
(define-error 'herdr-binding-duplicate
  "Duplicate Herdr binding lifecycle"
  'herdr-binding-error)
(define-error 'herdr-binding-stale
  "Herdr binding generation is stale"
  'herdr-binding-error)

(defconst herdr-app-lifecycle-interval 0.5
  "Seconds between App lifecycle supervisor ticks.")

(defconst herdr-app-sync-check-interval 10.0
  "Seconds per unanswered poll observation, matching the RPC timeout.")

(defconst herdr-app-sync-crossing-limit 4
  "Allow two pairs of checks for segmented backlog per unanswered poll.")

(defconst herdr-app-pane-transaction-recovery-delay 10.0
  "Seconds before the supervisor reads back an unresolved Pane transaction.
The existing App supervisor performs the read; no per-Pane timer exists.")


(defconst herdr-app-allowed-lifecycles
  '(connection layout terminal watch runtime)
  "Lifecycle scopes used to install and remove control bindings.")

(defconst herdr-app-binding-manifest
  '((:id transport-message
     :source transport
     :target session
     :lifecycle connection
     :event-types (transport/message))
    (:id transport-closed
     :source transport
     :target session
     :lifecycle connection
     :event-types (transport/closed))
    (:id transport-error
     :source transport
     :target session
     :lifecycle connection
     :event-types (transport/error))
    (:id session-notification
     :source session
     :target layout
     :lifecycle layout
     :event-types (session/notification))
    (:id bridge-lifecycle
     :source terminal-bridge
     :target session
     :lifecycle terminal
     :event-types (bridge/lifecycle))
    (:id layout-focus-hook
     :source emacs-focus
     :target layout
     :lifecycle layout
     :event-types (layout/focus))
    (:id layout-interaction-hook
     :source emacs-side-window
     :target layout
     :lifecycle layout
     :event-types (layout/interaction-intent))
    (:id layout-file-notify
     :source emacs-file-notify
     :target layout
     :lifecycle watch
     :event-types (layout/file-notify))
    (:id layout-space-intent
     :source app
     :target layout
     :lifecycle layout
     :event-types (layout/space-intent))
    (:id command-submit
     :source commands
     :target runtime
     :lifecycle runtime
     :event-types (command/submit)))
  "The sole static manifest of cross-layer control bindings.")

(cl-defstruct (herdr-app-attachment
               (:constructor herdr-app--attachment-make))
  terminal-id
  terminal-key
  bridge
  channel
  epoch
  connection-generation
  automatic-input-p
  resize-notifications-p
  resumed)

(cl-defstruct (herdr-app (:constructor herdr-app--make))
  runtime
  session
  layout
  transport
  terminal-host
  terminal-attachments
  pane-host-visible-terminal-keys
  pane-host-sync-in-flight
  pane-layout-write
  notification-count
  last-notification
  connection-options
  last-error
  lifecycle-timer
  lifecycle-running-p
  lifecycle-generation
  supervisor-tick-count
  subscription-in-flight
  reconnect-in-flight
  reconnect-pending-p
  reconnect-not-before
  reconnect-failures
  machine-list-in-flight
  machine-poll-pending-p
  reattach-candidates
  reattach-in-flight
  pane-transactions
  pane-transaction-active
  pending-tab-selects
  disconnect-requested-p
  ever-connected-p
  last-reconnect-error)

(defvar herdr-app--instance nil
  "The single active Herdr application, or nil.")

(defvar herdr-app--ghostel-module-ready nil
  "Non-nil after Herdr ensured the Ghostel native module in this process.")

(defun herdr-app--plist-p (value)
  "Return non-nil when VALUE is a proper keyword property list."
  (let ((tail value)
        (valid t))
    (while (and valid tail)
      (if (not (and (consp tail)
                    (keywordp (car tail))
                    (consp (cdr tail))))
          (setq valid nil)
        (setq tail (cddr tail))))
    valid))

(defun herdr-app-binding-spec (binding-id)
  "Return the manifest specification for BINDING-ID, or nil."
  (cl-find binding-id herdr-app-binding-manifest
           :key (lambda (spec) (plist-get spec :id))
           :test #'eq))

(defun herdr-app-validate-binding (spec)
  "Validate static binding SPEC against the sole manifest and return it.

Unknown IDs, mismatched source/target/lifecycle and unauthorized event
types all signal `herdr-binding-error'."
  (unless (herdr-app--plist-p spec)
    (signal 'herdr-binding-error (list "Binding spec must be a plist" spec)))
  (let* ((binding-id (plist-get spec :id))
         (canonical (and binding-id (herdr-app-binding-spec binding-id))))
    (unless canonical
      (signal 'herdr-binding-unregistered
              (list "Binding ID is absent from the manifest" binding-id)))
    (dolist (field '(:source :target :lifecycle :event-types))
      (unless (equal (plist-get spec field) (plist-get canonical field))
        (signal 'herdr-binding-error
                (list "Binding differs from its canonical manifest entry"
                      binding-id field
                      (plist-get spec field)
                      (plist-get canonical field)))))
    (unless (memq (plist-get canonical :lifecycle)
                  herdr-app-allowed-lifecycles)
      (signal 'herdr-binding-error
              (list "Binding has an unknown lifecycle"
                    (plist-get canonical :lifecycle))))
    (let ((types (plist-get canonical :event-types)))
      (unless (and types
                   (cl-every (lambda (type)
                               (and (symbolp type) type (not (keywordp type))))
                             types))
        (signal 'herdr-binding-error
                (list "Binding event types are malformed" types))))
    spec))

(defun herdr-app-binding-valid-p (spec)
  "Return non-nil when SPEC is a valid manifest binding."
  (condition-case nil
      (progn
        (herdr-app-validate-binding spec)
        t)
    (herdr-binding-error nil)))

(defun herdr-app-edge-allowed-p (source target event-type)
  "Return non-nil when SOURCE may publish EVENT-TYPE to TARGET."
  (not
   (null
    (cl-find-if
     (lambda (spec)
       (and (eq source (plist-get spec :source))
            (eq target (plist-get spec :target))
            (memq event-type (plist-get spec :event-types))))
     herdr-app-binding-manifest))))

(defun herdr-app--active-bindings-for-id (runtime binding-id scope-id)
  "Return active RUNTIME bindings for BINDING-ID and optional SCOPE-ID."
  (cl-remove-if-not
   (lambda (binding)
     (and (eq (plist-get binding :id) binding-id)
          (or (null scope-id)
              (equal (plist-get binding :scope-id) scope-id))))
   (herdr-runtime-bindings runtime)))

(defun herdr-app-install-binding
    (runtime binding-id &optional generation scope-id)
  "Install the manifest binding BINDING-ID on RUNTIME.

GENERATION defaults to 1.  SCOPE-ID identifies a connection, layout,
terminal or watch.  Runtime-global bindings use the root scope.  A
second installation with the same ID and scope signals
`herdr-binding-duplicate'."
  (unless (herdr-runtime-p runtime)
    (signal 'herdr-binding-error
            (list "Binding requires a Herdr runtime" runtime)))
  (let* ((spec (herdr-app-binding-spec binding-id))
         (generation (or generation 1))
         (lifecycle
          (progn
            (herdr-app-validate-binding spec)
            (plist-get spec :lifecycle)))
         (scope-id (cond
                    ((eq lifecycle 'runtime) (or scope-id 'root))
                    (scope-id scope-id)
                    (t
                     (signal 'herdr-binding-error
                             (list "Lifecycle binding requires a scope"
                                   binding-id lifecycle))))))
    (unless (and (integerp generation) (> generation 0))
      (signal 'herdr-binding-error
              (list "Binding generation must be a positive integer"
                    generation)))
    (when (herdr-app--active-bindings-for-id runtime binding-id scope-id)
      (signal 'herdr-binding-duplicate
              (list "Binding already installed for scope"
                    binding-id scope-id)))
    (let ((binding (list :id binding-id
                         :lifecycle lifecycle
                         :scope-id scope-id
                         :generation generation
                         :source (plist-get spec :source)
                         :target (plist-get spec :target)
                         :event-types (copy-sequence
                                       (plist-get spec :event-types)))))
      (push binding (herdr-runtime-bindings runtime))
      binding)))

(defun herdr-app-bind
    (runtime binding-id &optional generation scope-id)
  "Alias for `herdr-app-install-binding'."
  (herdr-app-install-binding runtime binding-id generation scope-id))

(defun herdr-app--one-active-binding (runtime binding-id scope-id)
  "Return exactly one active binding for ID and SCOPE-ID."
  (let ((matches (herdr-app--active-bindings-for-id
                  runtime binding-id scope-id)))
    (cond
     ((null matches)
      (signal 'herdr-binding-unregistered
              (list "Binding is not active" binding-id scope-id)))
     ((and (null scope-id) (cdr matches))
      (signal 'herdr-binding-error
              (list "Multiple lifecycle scopes require an explicit scope"
                    binding-id)))
     ((car matches)))))

(defun herdr-app--event-generation (event lifecycle)
  "Return the EVENT context generation associated with LIFECYCLE."
  (let ((key (pcase lifecycle
               ('connection :connection-generation)
               ('layout :layout-generation)
               ('terminal :attach-epoch)
               ('watch :watch-generation)
               (_ nil))))
    (and key (herdr-event-context-ref event key))))

(defun herdr-app-dispatch-binding
    (runtime binding-id event &optional generation scope-id)
  "Validate EVENT against active BINDING-ID and submit it to RUNTIME.

GENERATION is the caller's expected lifecycle generation.  A matching
generation in the event context is also checked.  Mismatches signal
`herdr-binding-stale'.  Unregistered edges, wrong sources and event
types outside the manifest are rejected before queueing."
  (herdr-event-validate event)
  (let* ((spec (or (herdr-app-binding-spec binding-id)
                   (signal 'herdr-binding-unregistered
                           (list "Unknown binding ID" binding-id))))
         (binding (herdr-app--one-active-binding
                   runtime binding-id scope-id))
         (lifecycle (plist-get spec :lifecycle))
         (binding-generation (plist-get binding :generation))
         (event-generation
          (herdr-app--event-generation event lifecycle)))
    (unless (eq (plist-get event :source) (plist-get spec :source))
      (signal 'herdr-binding-error
              (list "Event source is not allowed for binding"
                    binding-id (plist-get event :source))))
    (unless (memq (plist-get event :type)
                  (plist-get binding :event-types))
      (signal 'herdr-binding-error
              (list "Event type is not allowed for binding"
                    binding-id (plist-get event :type))))
    (when (and generation (not (equal generation binding-generation)))
      (signal 'herdr-binding-stale
              (list "Caller generation does not match binding"
                    binding-id generation binding-generation)))
    (when (and event-generation
               (not (equal event-generation binding-generation)))
      (signal 'herdr-binding-stale
              (list "Event generation does not match binding"
                    binding-id event-generation binding-generation)))
    (when (and (herdr-runtime-session-id runtime)
               (not (equal (plist-get event :session-id)
                           (herdr-runtime-session-id runtime))))
      (signal 'herdr-binding-error
              (list "Binding event belongs to another session"
                    binding-id (plist-get event :session-id))))
    (herdr-runtime-submit runtime event)))

(defun herdr-app-submit-binding
    (runtime binding-id payload &optional correlation-id context
             generation scope-id)
  "Build and submit a safe event through active BINDING-ID.

The manifest supplies source and event type.  PAYLOAD, CORRELATION-ID
and CONTEXT cross unchanged.  GENERATION and SCOPE-ID select and
validate the active lifecycle."
  (let* ((spec (or (herdr-app-binding-spec binding-id)
                   (signal 'herdr-binding-unregistered
                           (list "Unknown binding ID" binding-id))))
         (session-id (or (herdr-runtime-session-id runtime)
                         (signal 'herdr-app-error
                                 (list "Runtime has no session identifier"))))
         (event (herdr-event-create
                 :event-id (herdr-runtime-allocate-event-id runtime)
                 :type (car (plist-get spec :event-types))
                 :source (plist-get spec :source)
                 :session-id session-id
                 :correlation-id correlation-id
                 :payload payload
                 :context context)))
    (herdr-app-dispatch-binding
     runtime binding-id event generation scope-id)))

(defun herdr-app-active ()
  "Return the one active Herdr application, or nil."
  herdr-app--instance)

(defun herdr-app--ensure-active (app)
  "Require APP to be the active application."
  (unless (and app
               (eq app herdr-app--instance)
               (herdr-app-active-p))
    (signal 'herdr-app-error
            (list "Herdr application is not active" app)))
  app)

(defun herdr-app--descriptor-event (runtime descriptor)
  "Complete control DESCRIPTOR with a Runtime event ID for RUNTIME."
  (herdr-event-create
   :event-id (herdr-runtime-allocate-event-id runtime)
   :type (plist-get descriptor :type)
   :source (plist-get descriptor :source)
   :session-id (plist-get descriptor :session-id)
   :correlation-id (plist-get descriptor :correlation-id)
   :payload (plist-get descriptor :payload)
   :context (plist-get descriptor :context)))

(defun herdr-app-dispatch-descriptor
    (runtime binding-id descriptor &optional generation scope-id)
  "Complete DESCRIPTOR and dispatch it through BINDING-ID.

The descriptor may omit only the event ID.  GENERATION and SCOPE-ID
select the frozen binding lifecycle."
  (herdr-app-dispatch-binding
   runtime binding-id
   (herdr-app--descriptor-event runtime descriptor)
   generation scope-id))

(defun herdr-app--layout-root-scope (app)
  "Return APP's Layout lifecycle scope."
  (herdr-layout-id (herdr-app-layout app)))

(defun herdr-app--layout-watch-scope (app)
  "Return APP's independent file-watch lifecycle scope."
  (list 'layout-watch (herdr-app--layout-root-scope app)))

(defun herdr-app--ensure-layout-watch-binding (app generation)
  "Ensure APP has the file-notify binding for GENERATION."
  (let* ((runtime (herdr-app-runtime app))
         (scope (herdr-app--layout-watch-scope app))
         (existing
          (herdr-app--active-bindings-for-id
           runtime 'layout-file-notify scope)))
    (when (and existing
               (not (equal generation
                           (plist-get (car existing) :generation))))
      (herdr-app-unbind-binding
       runtime 'layout-file-notify scope)
      (setq existing nil))
    (unless existing
      (herdr-app-install-binding
       runtime 'layout-file-notify generation scope))
    scope))

(defun herdr-app-sync-layout-watch-lifecycle
    (app &optional generation)
  "Reconcile APP's file-notify binding with Layout's desired watches.

GENERATION defaults to 1 or the generation of an existing watch
binding.  No active desired directory releases the watch binding."
  (herdr-app--ensure-active app)
  (let* ((layout (herdr-app-layout app))
         (runtime (herdr-app-runtime app))
         (scope (herdr-app--layout-watch-scope app))
         (existing
          (herdr-app--active-bindings-for-id
           runtime 'layout-file-notify scope))
         (generation
          (or generation
              (and existing
                   (plist-get (car existing) :generation))
              1))
         (desired (herdr-layout-watch-directories layout)))
    (if desired
        (herdr-app--ensure-layout-watch-binding app generation)
      (herdr-app-unbind-binding
       runtime 'layout-file-notify scope))
    (herdr-layout-active-watch-directories layout)))

(defun herdr-app--layout-event-port
    (app type payload context)
  "Route Layout event TYPE, PAYLOAD and CONTEXT through frozen bindings."
  (herdr-app--ensure-active app)
  (let* ((runtime (herdr-app-runtime app))
         (session-id (herdr-runtime-session-id runtime))
         descriptor)
    (pcase type
      ('layout/focus
       (setq descriptor
             (list :type 'layout/focus
                   :source 'emacs-focus
                   :session-id session-id
                   :payload payload
                   :context context))
       (herdr-app-dispatch-descriptor
        runtime 'layout-focus-hook descriptor 1
        (herdr-app--layout-root-scope app)))
      ('layout/interaction-intent
       (setq descriptor
             (list :type 'layout/interaction-intent
                   :source 'emacs-side-window
                   :session-id session-id
                   :payload payload
                   :context context))
       (herdr-app-dispatch-descriptor
        runtime 'layout-interaction-hook descriptor 1
        (herdr-app--layout-root-scope app)))
      ('layout/file-notify
       (let* ((generation
               (or (plist-get context :watch-generation) 1))
              (scope
               (herdr-app--ensure-layout-watch-binding
                app generation)))
         (setq descriptor
               (list :type 'layout/file-notify
                     :source 'emacs-file-notify
                     :session-id session-id
                     :payload payload
                     :context context))
         (prog1
             (herdr-app-dispatch-descriptor
              runtime 'layout-file-notify descriptor generation scope)
           (unless (herdr-layout-watch-directories
                    (herdr-app-layout app))
             (herdr-app-unbind-binding
              runtime 'layout-file-notify scope)))))
      ('layout/space-close-request
       (herdr-app--space-close-request
        app payload))
      (_
       (signal 'herdr-app-error
               (list "Unsupported Layout event port type" type))))))

(defun herdr-app-show-tree (app &optional root)
  "Show APP's existing file tree at optional ROOT and focus its window."
  (herdr-app--ensure-active app)
  (herdr-layout-show-tree (herdr-app-layout app) root))

(defun herdr-app-hide-tree (app)
  "Hide APP's existing file tree and restore its pre-tree focus."
  (herdr-app--ensure-active app)
  (herdr-layout-hide-tree (herdr-app-layout app)))

(defun herdr-app-close-tree (app)
  "Close APP's Layout-owned tree and release watches/timer."
  (herdr-app--ensure-active app)
  (prog1
      (herdr-layout-close-tree (herdr-app-layout app))
    (herdr-app-sync-layout-watch-lifecycle app)))

(defun herdr-app--sync-layout-terminals (app)
  "Project APP Session's canonical read model into Layout."
  (herdr-layout-sync-projection
   (herdr-app-layout app)
   (herdr-app--session-data-with-pane-projection
    (herdr-app-session app)
    (herdr-session-project (herdr-app-session app))
    'session-projection)))

(defun herdr-app-terminal-candidates (app)
  "Return read-only selectable terminal IDs from APP's Layout windows."
  (herdr-app--ensure-active app)
  (let (terminal-ids)
    (dolist (mapping
             (herdr-layout-window-registry
              (herdr-app-layout app)))
      (let ((window (plist-get mapping :window))
            (terminal-id (plist-get mapping :terminal-id)))
        (when (and terminal-id (window-live-p window))
          (push terminal-id terminal-ids))))
    (nreverse
     (delete-dups terminal-ids))))

(defun herdr-app--layout-visible-p (app)
  "Return non-nil when APP's Layout tree is visible."
  (plist-get
   (herdr-layout-ui-tree
    (herdr-layout-ui-state (herdr-app-layout app)))
   :visible))

(defun herdr-app--any-layout-frame-active-p ()
  "Return non-nil when any live frame has Layout mode enabled."
  (cl-find-if #'herdr-layout-frame-mode-active-p
              (frame-list)))

(defun herdr-app--command-effect-toggle-tree (app _payload)
  "Execute toggle-tree command effect for APP."
  (if (herdr-app--layout-visible-p app)
      (herdr-app-hide-tree app)
    (condition-case err
        (herdr-app-show-tree app nil)
      (user-error
       ;; Runtime isolates effect errors, so show the actionable message here.
       (message "%s" (error-message-string err))
       (signal (car err) (cdr err))))))

(defun herdr-app--command-effect-side-window-toggle (app _payload)
  "Execute side-window-toggle command effect for APP."
  (herdr-layout-side-window-toggle
   (herdr-app-layout app) (selected-frame)))

(defun herdr-app--command-effect-follow-tree (app _payload)
  "Execute follow-tree command effect for APP."
  (herdr-layout-follow (herdr-app-layout app)))

(defun herdr-app--command-effect-pin-tree (app _payload)
  "Execute pin-tree command effect for APP."
  (herdr-layout-pin (herdr-app-layout app)))

(defun herdr-app--command-effect-select-terminal (app payload)
  "Execute select-terminal command effect for APP."
  (let* ((terminal-id (plist-get payload :terminal-id))
         (mapping
          (cl-find-if
           (lambda (candidate)
             (and (equal terminal-id
                         (plist-get candidate :terminal-id))
                  (window-live-p (plist-get candidate :window))))
           (herdr-layout-window-registry
            (herdr-app-layout app)))))
    (unless mapping
      (signal 'herdr-app-terminal-error
              (list "Terminal has no live Layout window" terminal-id)))
    (herdr-layout-focus-window
     (herdr-app-layout app) (plist-get mapping :window))))

(defun herdr-app--command-effect-open-file (_app payload)
  "Open command PAYLOAD's file or directory through Emacs."
  (let ((path (plist-get payload :path))
        (kind (plist-get payload :kind)))
    (unless (file-exists-p path)
      (signal 'herdr-app-error
              (list "Command path no longer exists" path)))
    (pcase kind
      ('file (find-file path))
      ('directory (dired path))
      (_
       (signal 'herdr-app-error
               (list "Unknown command file kind" kind))))))

(defun herdr-app--command-effect-enable-layout (app _payload)
  "Enable Layout mode for APP's selected frame."
  (when (eq (selected-frame) nil)
    (signal 'herdr-app-error '("No selected frame for Layout mode")))
  (herdr-layout-activate-frame
   (herdr-app-layout app) (selected-frame)))

(defun herdr-app--command-effect-disable-layout (app _payload)
  "Disable Layout mode for APP's selected frame."
  (herdr-layout-deactivate-frame (selected-frame))
  (unless (herdr-app--any-layout-frame-active-p)
    (herdr-app-hide-tree app)))

(defun herdr-app--terminal-address-p (value)
  "Return non-nil when VALUE is a usable Core Terminal address."
  (and (stringp value) (not (string-empty-p value))))

(defun herdr-app--kill-terminal (transport address)
  "Kill Core Terminal ADDRESS through TRANSPORT.
The synchronous `terminal.kill' runs after the shared structure is
already removed or when a creation must be rolled back.  A kill failure
is logged but never resurrects the document change."
  (when (and (herdr-transport-p transport)
             (eq (herdr-transport-state transport) 'connected))
    (condition-case err
        (herdr-transport-call
         transport "terminal.kill"
         `(("terminal" . ,address)) 10)
      (error
       (setf (herdr-app-last-error
              (herdr-app-active))
             err)
       (message "Herdr terminal.kill failed: %s"
                (error-message-string err))))))

(defun herdr-app--new-space-id (kind)
  "Return a fresh client-generated Space/Tab/Pane id for KIND.
IDs are opaque strings like the Herdr App generates before writing the
document; KIND is `space', `tab' or `pane'."
  (format "%s-%d-%d"
          kind (float-time) (random most-positive-fixnum)))

(defun herdr-app--document-with-space
    (raw space-id name folder tab-id tab-name pane-id address)
  "Return a `herdr-app' RAW document with one new Space appended.
The Space carries a first Tab whose root is a row with a single
Terminal block referencing the real Core ADDRESS.  Unknown document
fields are preserved because the value is built from RAW."
  (let* ((spaces-cell
          (or (assoc-string "spaces" raw)
              (progn
                (setq raw (cons (cons "spaces" []) raw))
                (car raw))))
         (spaces (append (cdr spaces-cell) nil))
         (block
          (list
           (cons "id" pane-id)
           (cons "type" "block")
           (cons "size" (list (cons "weight" 1)))
           (cons "content"
                 (list (cons "terminal" address)))))
         (root
          (list
           (cons "id" tab-id)
           (cons "type" "row")
           (cons "children" (vector block))))
         (tab
          (list
           (cons "id" tab-id)
           (cons "name" tab-name)
           (cons "root" root)))
         (space
          (list
           (cons "id" space-id)
           (cons "name" name)
           (cons "folder" folder)
           (cons "tabs" (vector tab)))))
    (setcdr spaces-cell (vconcat spaces (vector space)))
    raw))

(defun herdr-app--document-with-tab
    (raw space-id tab-id tab-name pane-id address)
  "Return a `herdr-app' RAW document with one Tab appended to SPACE-ID.
The Tab carries a first Terminal block referencing the real Core ADDRESS.
Unknown document fields are preserved because VALUE is built from RAW."
  (let* ((raw (copy-tree raw t))
         (spaces-cell (assoc-string "spaces" raw))
         (spaces (append (cdr spaces-cell) nil))
         (space
          (cl-find-if
           (lambda (entry)
             (equal space-id (cdr (assoc-string "id" entry))))
           spaces))
         (tabs-cell (and space (assoc-string "tabs" space))))
    (unless (and spaces-cell space tabs-cell)
      (signal 'herdr-app-error
              (list "Space is absent from the shared document"
                    space-id)))
    (let* ((block
            (list
             (cons "id" pane-id)
             (cons "type" "block")
             (cons "size" (list (cons "weight" 1)))
             (cons "content"
                   (list (cons "terminal" address)))))
           (root
            (list
             (cons "id" tab-id)
             (cons "type" "row")
             (cons "children" (vector block))))
           (tab
            (list
             (cons "id" tab-id)
             (cons "name" tab-name)
             (cons "root" root)))
           (tabs (append (cdr tabs-cell) nil)))
      (setcdr tabs-cell (vconcat tabs (vector tab)))
      raw)))

(defun herdr-app--document-set-name-cell (object name)
  "Set OBJECT's JSON `name' cell to NAME and return OBJECT."
  (let ((cell (assoc-string "name" object)))
    (if cell
        (setcdr cell name)
      (setcdr object (cons (cons "name" name) (cdr object)))
      (setcar object (cons "name" name))))
  object)

(defun herdr-app--document-space-by-id (raw space-id)
  "Return RAW's Space object with SPACE-ID, or nil."
  (let ((spaces (cdr (assoc-string "spaces" raw))))
    (cl-find-if
     (lambda (space)
       (equal space-id (cdr (assoc-string "id" space))))
     (append spaces nil))))

(defun herdr-app--document-rename-space (raw space-id name)
  "Return RAW with SPACE-ID renamed to NAME, preserving every other field."
  (let* ((raw (copy-tree raw t))
         (space (herdr-app--document-space-by-id raw space-id)))
    (unless space
      (signal 'herdr-app-error
              (list "Space is absent from the shared document" space-id)))
    (herdr-app--document-set-name-cell space name)
    raw))

(defun herdr-app--document-rename-tab (raw space-id tab-id name)
  "Return RAW with TAB-ID in SPACE-ID renamed to NAME.
The Tab object, root and Terminal references are preserved."
  (let* ((raw (copy-tree raw t))
         (space (herdr-app--document-space-by-id raw space-id))
         (tabs (and space (cdr (assoc-string "tabs" space))))
         (tab
          (and tabs
               (cl-find-if
                (lambda (entry)
                  (equal tab-id (cdr (assoc-string "id" entry))))
                (append tabs nil)))))
    (unless tab
      (signal 'herdr-app-error
              (list "Tab is absent from the shared document"
                    space-id tab-id)))
    (herdr-app--document-set-name-cell tab name)
    raw))

(defun herdr-app--document-without-space (raw space-id)
  "Return a `herdr-app' RAW document with SPACE-ID removed.
Unknown fields and other Spaces are preserved."
  (let ((spaces-cell (assoc-string "spaces" raw)))
    (when spaces-cell
      (setcdr
       spaces-cell
       (vconcat
        (cl-remove-if
         (lambda (space)
           (let ((id-cell (assoc-string "id" space)))
             (equal space-id (and id-cell (cdr id-cell)))))
         (append (cdr spaces-cell) nil)))))
    raw))

(defun herdr-app--space-new-folder (payload)
  "Return the new Space folder from PAYLOAD or the current directory."
  (let ((folder (plist-get payload :folder)))
    (expand-file-name
     (or (and (stringp folder)
              (not (string-empty-p folder))
              folder)
         default-directory))))

(defun herdr-app--command-effect-space-new (app payload)
  "Execute space-new command PAYLOAD for APP.

The command errors unless the selected frame runs Herdr Layout mode.
The real flow aligns with Herdr App `space.new': a terminal is started
first through `terminal.run', then Space, first Tab and Terminal Pane
are committed as one CAS write of `doc:herdr-app'.  The Space tab
appears only after the Session publishes the new document; a failure
kills the started Terminal and leaves the tab-bar untouched."
  (herdr-app--ensure-active app)
  (let* ((frame (selected-frame))
         (layout (herdr-app-layout app))
         (session (herdr-app-session app))
         (transport (herdr-app-transport app)))
    (unless (herdr-layout-frame-mode-active-p frame)
      (signal 'herdr-app-error
              (list
               "Herdr Layout mode is not enabled in this frame"
               frame)))
    (when (herdr-layout-space-create-pending-p layout frame)
      (signal 'herdr-app-error
              (list "A Space creation is already in progress"
                    frame)))
    (let* ((name (or (plist-get payload :name)
                     (file-name-nondirectory
                      (directory-file-name
                       (herdr-app--space-new-folder payload)))))
           (folder (herdr-app--space-new-folder payload))
           (space-id (herdr-app--new-space-id "space"))
           (tab-id (herdr-app--new-space-id "tab"))
           (pane-id (herdr-app--new-space-id "pane"))
           (tab-name "main")
           (machine-id
            (herdr-session-core-id session))
           (slot
            (herdr-session-document
             session nil herdr-session-document-name))
           (version
            (and slot
                 (herdr-session-app-document-version slot)))
           (raw-value
            (and slot
                 (herdr-session-app-document-raw-value slot))))
      (unless (and (herdr-app--terminal-address-p machine-id)
                   (integerp version))
        (signal 'herdr-app-error
                (list
                 "Space creation needs a ready herdr-app document"
                 version)))
      (let* ((result
              (herdr-transport-call
               transport "terminal.run"
               `(("argv" . [,(or (getenv "SHELL") "/bin/sh")])
                 ("cwd" . ,folder)
                 ("size" .
                  (("cols" . 80) ("rows" . 24)))
                 ("display" . ,(herdr-app--terminal-display)))
               15))
            (address
             (and result
                  (herdr-transport-json-get
                   result "address"))))
        (unless (herdr-app--terminal-address-p address)
          (signal 'herdr-app-error
                  (list "terminal.run returned no address"
                        result)))
        (herdr-app--submit-space-intent
         app
         (list
          :operation 'create
          :frame frame
          :machine nil
          :machine-id machine-id
          :document-name herdr-session-document-name
          :space-id space-id
          :name name
          :folder folder
          :tab-id tab-id
          :tab-name tab-name
          :version version
          :terminal-address address))
        (let ((value
               (herdr-app--document-with-space
                raw-value space-id name folder
                tab-id tab-name pane-id address)))
          (condition-case err
              (herdr-session-request-document-set
               session nil herdr-session-document-name
               value version)
            (error
             ;; The intent reducer clears the pending marker and emits
             ;; create-failed, which kills the just-started Terminal.
             (herdr-app--submit-space-intent
              app
              (list
               :operation 'cancel
               :frame frame
               :machine-id machine-id
               :space-id space-id
               :terminal-address address))
             (signal (car err) (cdr err)))))))))


(defun herdr-app--pending-tab-select-add
    (app machine-id space-id tab-id frame)
  "Remember that TAB-ID in MACHINE-ID/SPACE-ID should be selected when loaded."
  (setf (herdr-app-pending-tab-selects app)
        (cons (list :machine-id (copy-tree machine-id t)
                    :space-id (copy-tree space-id t)
                    :tab-id (copy-tree tab-id t)
                    :frame frame)
              (cl-remove-if
               (lambda (entry)
                 (equal tab-id (plist-get entry :tab-id)))
               (herdr-app-pending-tab-selects app)))))

(defun herdr-app--pending-tab-select-remove (app tab-id)
  "Forget pending Tab selection for TAB-ID."
  (setf (herdr-app-pending-tab-selects app)
        (cl-remove-if
         (lambda (entry)
           (equal tab-id (plist-get entry :tab-id)))
         (herdr-app-pending-tab-selects app))))

;;; Terminal Pane lifecycle transactions

(defun herdr-app--pane-slot-for-machine-id (session machine-id)
  "Return SESSION's `herdr-app' slot scoped by MACHINE-ID.
A local slot without a stored id is matched through the Session Core id."
  (let ((core-id (herdr-session-core-id session)))
    (or
     (cl-find-if
      (lambda (slot)
        (and
         (equal (herdr-session-app-document-name slot)
                herdr-session-document-name)
         (equal machine-id
                (or (herdr-session-app-document-machine-id slot)
                    (and (null
                          (herdr-session-app-document-machine slot))
                         core-id)))))
      (herdr-session-documents session))
     (herdr-session-document
      session nil herdr-session-document-name))))

(defun herdr-app--pane-key-for-frame (app frame)
  "Return the focused Terminal Pane key on FRAME for APP.
A selected Pane Host Window wins; otherwise Layout's remembered focused Pane
is the fallback for a command invoked while an ordinary buffer is selected."
  (let* ((frame (or frame (selected-frame)))
         (window (and (frame-live-p frame)
                      (frame-selected-window frame)))
         (view (and (frame-live-p frame)
                    (herdr-layout-frame-view
                     (herdr-app-layout app) frame))))
    (or (and window
             (herdr-layout-pane-host-window-pane-key window))
        (and view
             (herdr-layout-frame-view-focused-pane view)))))

(defun herdr-app--pane-target (app &optional pane-key frame)
  "Return APP's Terminal Pane target for PANE-KEY on FRAME.
The result carries the stable document scope, the exact Terminal address and
the Terminal CWD used by `terminal.run'."
  (herdr-app--ensure-active app)
  (let* ((frame (or frame (selected-frame)))
         (session (herdr-app-session app))
         (pane-key (or pane-key
                       (herdr-app--pane-key-for-frame app frame)))
         (projection (herdr-session-pane-projection session))
         (pane (and pane-key
                    (herdr-session-pane-projection-pane
                     projection pane-key))))
    (unless pane
      (signal 'herdr-app-terminal-error
              (list "No Terminal Pane is focused"
                    pane-key frame)))
    (unless (eq (plist-get pane :content-type) 'terminal)
      (signal 'herdr-app-terminal-error
              (list "Focused Pane is not a Terminal Pane" pane-key)))
    (let* ((address (plist-get pane :terminal-address))
           (space-key (plist-get pane :space-key))
           (space
            (herdr-session-pane-projection-space
             projection space-key))
           (machine-id (plist-get pane-key :machine-id))
           (slot
            (herdr-app--pane-slot-for-machine-id
             session machine-id))
           (raw (and slot
                     (herdr-session-app-document-raw-value slot)))
           (version (and slot
                         (herdr-session-app-document-version slot))))
      (unless (herdr-app--terminal-address-p address)
        (signal 'herdr-app-terminal-error
                (list "Focused Pane has no Terminal address"
                      pane-key)))
      (unless (and slot raw
                   (eq (herdr-session-app-document-status slot)
                       'ready)
                   (integerp version))
        (signal 'herdr-app-error
                (list "Pane mutation needs a ready herdr-app document"
                      machine-id version)))
      (let ((facts (plist-get pane :terminal-facts)))
        (list :frame frame
              :pane-key (copy-tree pane-key t)
              :space-key (copy-tree space-key t)
              :pane pane
              :space space
              :machine
              (herdr-session-app-document-machine slot)
              :document-name
              (herdr-session-app-document-name slot)
              :machine-id
              (or (herdr-session-app-document-machine-id slot)
                  machine-id)
              :space-id (plist-get pane :space-id)
              :tab-id (plist-get pane :tab-id)
              :pane-id (plist-get pane :pane-id)
              :terminal-address address
              :terminal-facts facts
              :cwd (or (plist-get facts :cwd)
                       (and (stringp (plist-get space :folder))
                            (not (string-empty-p
                                  (plist-get space :folder)))
                            (plist-get space :folder))
                       default-directory)
              :raw raw
              :version version)))))

(defun herdr-app--pane-run-terminal (app target)
  "Start a fresh Core Terminal for TARGET through `terminal.run'.
The new Terminal never reuses the target address and never clones its buffer.
Return the Core address."
  (let* ((transport (herdr-app-transport app))
         (cwd (plist-get target :cwd))
         (result
          ;; Do not send NAME.  Herdr App's core.run path omits it and lets
          ;; Core assign/display names.  A directory basename is not globally
          ;; unique and triggers name_taken when two live Terminals share it.
          (herdr-transport-call
           transport "terminal.run"
           `(("argv" . [,(or (getenv "SHELL") "/bin/sh")])
             ("cwd" . ,cwd)
             ("size" . (("cols" . 80) ("rows" . 24)))
             ("display" . ,(herdr-app--terminal-display)))
           15))
         (address
          (and result
               (herdr-transport-json-get result "address"))))
    (unless (herdr-app--terminal-address-p address)
      (signal 'herdr-app-terminal-error
              (list "terminal.run returned no address" result)))
    address))

(defun herdr-app--write-document (session machine machine-id name value version)
  "Submit VALUE at VERSION for NAME, binding remote MACHINE to MACHINE-ID."
  (if machine
      (herdr-session-request-document-set
       session machine name value version machine-id)
    (herdr-session-request-document-set session nil name value version)))

(defun herdr-app--write-command-document (session slot machine-id value version)
  "Write a command result VALUE derived from SLOT at VERSION for MACHINE-ID."
  (let ((alias (herdr-session-app-document-machine slot))
        (owner (herdr-session-app-document-machine-id slot)))
    (when (and owner (not (equal owner machine-id)))
      (signal 'herdr-app-error (list "Document owner changed" machine-id)))
    (if owner
        (herdr-app--write-document
         session alias machine-id herdr-session-document-name value version)
      (herdr-session-request-document-set
       session machine-id herdr-session-document-name value version))))

(defun herdr-app--command-effect-tab-new (app payload)
  "Execute tab-new command PAYLOAD for APP.
The real flow matches Herdr App `tab.new': start a Terminal through
`terminal.run', then append a Tab whose first Pane references that Terminal
through one CAS write of `doc:herdr-app'.  The Tab is selected only after
the authoritative document containing it is loaded."
  (herdr-app--ensure-active app)
  (let* ((frame (selected-frame))
         (session (herdr-app-session app))
         (transport (herdr-app-transport app)))
    (unless (herdr-layout-frame-mode-active-p frame)
      (signal 'herdr-app-error
              (list
               "Herdr Layout mode is not enabled in this frame"
               frame)))
    (let* ((space-key
            (or (plist-get payload :space-key)
                (herdr-layout-current-space-key frame)))
           (machine-id (plist-get space-key :machine-id))
           (space-id (plist-get space-key :space-id))
           (projection (herdr-session-pane-projection session))
           (space
            (and machine-id space-id
                 (herdr-session-pane-projection-space
                  projection space-key)))
           (slot
            (and machine-id
                 (herdr-app--pane-slot-for-machine-id
                  session machine-id)))
           (version
            (and slot
                 (herdr-session-app-document-version slot)))
           (raw-value
            (and slot
                 (herdr-session-app-document-raw-value slot))))
      (unless (and machine-id space-id space)
        (signal 'herdr-app-error
                (list "Tab creation needs an existing Space"
                      space-key)))
      (unless (and slot
                   raw-value
                   (eq (herdr-session-app-document-status slot) 'ready)
                   (integerp version))
        (signal 'herdr-app-error
                (list "Tab creation needs a ready herdr-app document"
                      machine-id version)))
      (let* ((tab-id (herdr-app--new-space-id "tab"))
             (pane-id (herdr-app--new-space-id "pane"))
             (name (string-trim (or (plist-get payload :name) "")))
             (folder
              (expand-file-name
               (or (and (plist-get payload :folder)
                        (not (string-empty-p
                              (plist-get payload :folder)))
                        (plist-get payload :folder))
                   (and (stringp (plist-get space :folder))
                        (not (string-empty-p
                              (plist-get space :folder)))
                        (plist-get space :folder))
                   default-directory)))
             (address
              (herdr-app--pane-run-terminal app (list :cwd folder))))
        (herdr-app--pending-tab-select-add
         app machine-id space-id tab-id frame)
        (condition-case err
            (herdr-app--write-command-document
             session slot machine-id
             (herdr-app--document-with-tab
              raw-value space-id tab-id name pane-id address)
             version)
          (error
           (herdr-app--pending-tab-select-remove app tab-id)
           (herdr-app--kill-terminal transport address)
           (signal (car err) (cdr err))))))))

(defun herdr-app--command-effect-space-rename (app payload)
  "Rename the Space named by PAYLOAD through one document CAS write."
  (herdr-app--ensure-active app)
  (let* ((session (herdr-app-session app))
         (space-key (plist-get payload :space-key))
         (machine-id (plist-get space-key :machine-id))
         (space-id (plist-get space-key :space-id))
         (name (or (plist-get payload :name) ""))
         (slot (and machine-id
                    (herdr-app--pane-slot-for-machine-id
                     session machine-id)))
         (version (and slot (herdr-session-app-document-version slot)))
         (raw (and slot (herdr-session-app-document-raw-value slot))))
    (unless (and (stringp name)
                 (herdr-app--terminal-address-p machine-id)
                 (stringp space-id)
                 slot raw (integerp version)
                 (eq (herdr-session-app-document-status slot) 'ready))
      (signal 'herdr-app-error
              (list "Space rename needs a ready herdr-app document"
                    space-key version)))
    (herdr-app--write-command-document
     session slot machine-id
     (herdr-app--document-rename-space raw space-id name)
     version)))

(defun herdr-app--command-effect-tab-rename (app payload)
  "Rename the Tab named by PAYLOAD through one document CAS write."
  (herdr-app--ensure-active app)
  (let* ((session (herdr-app-session app))
         (tab-key (plist-get payload :tab-key))
         (machine-id (plist-get tab-key :machine-id))
         (space-id (plist-get tab-key :space-id))
         (tab-id (plist-get tab-key :tab-id))
         (name (or (plist-get payload :name) ""))
         (slot (and machine-id
                    (herdr-app--pane-slot-for-machine-id
                     session machine-id)))
         (version (and slot (herdr-session-app-document-version slot)))
         (raw (and slot (herdr-session-app-document-raw-value slot))))
    (unless (and (stringp name)
                 (herdr-app--terminal-address-p machine-id)
                 (stringp space-id)
                 (stringp tab-id)
                 slot raw (integerp version)
                 (eq (herdr-session-app-document-status slot) 'ready))
      (signal 'herdr-app-error
              (list "Tab rename needs a ready herdr-app document"
                    tab-key version)))
    (herdr-app--write-command-document
     session slot machine-id
     (herdr-app--document-rename-tab raw space-id tab-id name)
     version)))

(defun herdr-app--pane-transaction-for-terminal-p (app address)
  "Return non-nil when APP already queues a transaction for ADDRESS."
  (or (let ((active
             (herdr-app-pane-transaction-active app)))
        (and active
             (equal address
                    (plist-get active :terminal-address))))
      (cl-find-if
       (lambda (transaction)
         (equal address
                (plist-get transaction :terminal-address)))
       (herdr-app-pane-transactions app))))

(defun herdr-app--pane-transaction-notification-p (transaction data)
  "Return non-nil when DATA belongs to TRANSACTION's document slot."
  (and (equal (plist-get transaction :document-name)
              (plist-get data :name))
       (equal (plist-get transaction :machine)
              (plist-get data :machine))
       (equal (plist-get transaction :machine-id)
              (plist-get data :machine-id))))

(defun herdr-app--pane-transaction-present-p (transaction raw)
  "Return non-nil when TRANSACTION's target is present in RAW."
  (pcase (plist-get transaction :kind)
    ('split
     (herdr-session-pane-mutation-pane-present-p
      raw
      (plist-get transaction :space-id)
      (plist-get transaction :tab-id)
      (plist-get transaction :new-pane-id)
      (plist-get transaction :terminal-address)))
    ('close
     (herdr-session-pane-mutation-pane-present-p
      raw
      (plist-get transaction :space-id)
      (plist-get transaction :tab-id)
      (plist-get transaction :pane-id)))
    ('finished
     (not
      (null
       (herdr-session-pane-mutation-terminal-references
        raw (plist-get transaction :terminal-address)))))
    (_ nil)))

(defun herdr-app--pane-transaction-error-string (error)
  "Return ERROR as a readable string."
  (cond
   ((null error) "unknown error")
   ((stringp error) error)
   ((and (consp error)
         (memq (car error) '(error user-error)))
    (error-message-string error))
   (t (format "%S" error))))

(defun herdr-app--terminal-finished-p (app address)
  "Return non-nil when APP's exact Terminal facts mark ADDRESS finished."
  (let ((record
         (herdr-session-terminal
          (herdr-app-session app) address)))
    (eq (plist-get record :state) 'finished)))

(defun herdr-app--finish-pane-transaction (app result &optional error)
  "Finish APP's active Pane transaction with RESULT.
RESULT is `accepted', `uncertain' or `failed'.  Uncertain outcomes leave
Terminals alone.  An accepted split focuses the new Pane.  An accepted
explicit close kills its Terminal only after document acceptance.
A failed split kills the newly started Terminal.  Then the next queued
transaction starts."
  (let ((transaction
         (herdr-app-pane-transaction-active app)))
    (setf (herdr-app-pane-transaction-active app) nil)
    (when transaction
      (pcase result
        ('accepted
         (pcase (plist-get transaction :kind)
           ('split
            (let ((frame (plist-get transaction :frame))
                  (pane-key
                   (plist-get transaction :new-pane-key)))
              (when (and (frame-live-p frame) pane-key)
                (condition-case nil
                    (herdr-layout-pane-host-focus-pane
                     frame pane-key)
                  (error nil)))))
           ('close
            (herdr-app--kill-terminal
             (herdr-app-transport app)
             (plist-get transaction :terminal-address)))))
        ('uncertain
         (setf (herdr-app-last-error app) error)
         (message "Herdr Pane %s outcome unknown: %s"
                  (plist-get transaction :kind) error))
        ('failed
         (setf (herdr-app-last-error app) error)
         (when (eq (plist-get transaction :kind) 'split)
           (herdr-app--kill-terminal
            (herdr-app-transport app)
            (plist-get transaction :terminal-address)))
         ;; A failed explicit close whose Terminal already finished must not
         ;; leave a ghost Pane.  Fall back to the natural-exit transaction;
         ;; it owns no kill and re-reads the document itself.
         (when (and (eq (plist-get transaction :kind) 'close)
                    (herdr-app--terminal-finished-p
                     app (plist-get transaction :terminal-address)))
           (herdr-app--enqueue-pane-transaction
            app
            (list
             :kind 'finished
             :phase 'queued
             :machine (plist-get transaction :machine)
             :document-name
             (plist-get transaction :document-name)
             :machine-id (plist-get transaction :machine-id)
             :terminal-address
             (plist-get transaction :terminal-address))))
         (message
          "Herdr Pane %s failed: %s"
          (plist-get transaction :kind)
          (herdr-app--pane-transaction-error-string error))))
      (herdr-app--start-next-pane-transaction app))
    result))

(defun herdr-app--pane-transaction-write (app)
  "Build and submit one CAS write for APP's active Pane transaction.
The current Session raw value is always re-read so a retry or queued
transaction writes the newest version."
  (let* ((transaction
          (herdr-app-pane-transaction-active app))
         (session (herdr-app-session app))
         (slot
          (herdr-app--pane-slot-for-machine-id
           session (plist-get transaction :machine-id))))
    (unless slot
      (signal 'herdr-app-error
              (list "Pane transaction has no document slot"
                    (plist-get transaction :machine-id))))
    (let* ((raw
            (herdr-session-app-document-raw-value slot))
           (version
            (herdr-session-app-document-version slot))
           (kind (plist-get transaction :kind)))
      (unless (and raw (integerp version))
        (signal 'herdr-app-error
                (list "Pane transaction needs a ready document"
                      version)))
      (let ((value
             (pcase kind
               ('split
                (let ((result
                       (herdr-session-pane-mutation-split
                        raw
                        (plist-get transaction :machine-id)
                        (plist-get transaction :space-id)
                        (plist-get transaction :tab-id)
                        (plist-get transaction :target-pane-id)
                        (plist-get transaction :new-pane-id)
                        (plist-get transaction :container-id)
                        (plist-get transaction :terminal-address)
                        (plist-get transaction :orientation))))
                  (unless result
                    (signal 'herdr-app-terminal-error
                            (list "Split target Pane no longer exists"
                                  (plist-get
                                   transaction :target-pane-id))))
                  (plist-get result :raw)))
               ((or 'close 'finished)
                (let ((result
                       (herdr-session-pane-mutation-remove
                        raw
                        :pane-id
                        (and (eq kind 'close)
                             (plist-get transaction :pane-id))
                        :terminal-address
                        (plist-get transaction :terminal-address))))
                  (if (plist-get result :changed-p)
                      (plist-get result :raw)
                    'no-change))))))
        (if (eq value 'no-change)
            ;; A concurrent client already removed the target.  The document
            ;; is authoritative, so this explicit close is accepted without
            ;; another write.
            (herdr-app--finish-pane-transaction app 'accepted)
          (setf
           (herdr-app-pane-transaction-active app)
           (plist-put
            (plist-put transaction :phase 'awaiting-write)
            :deadline
            (+ (float-time)
               herdr-app-pane-transaction-recovery-delay)))
          (let* ((active (herdr-app-pane-transaction-active app))
                 (request (herdr-app--write-document
                          session
                          (plist-get transaction :machine)
                          (plist-get transaction :machine-id)
                          (plist-get transaction :document-name)
                          value version)))
            (when (eq active (herdr-app-pane-transaction-active app))
              (setf (herdr-app-pane-transaction-active app)
                    (plist-put active :write-token (plist-get request :write-token))))
            request))))))

(defun herdr-app--start-next-pane-transaction (app)
  "Start APP's next queued Pane transaction, if idle."
  (unless (herdr-app-pane-transaction-active app)
    (let ((transaction
           (car (herdr-app-pane-transactions app))))
      (when transaction
        (setf (herdr-app-pane-transactions app)
              (cdr (herdr-app-pane-transactions app))
              (herdr-app-pane-transaction-active app)
              (plist-put transaction :phase 'queued))
        (condition-case err
            (herdr-app--pane-transaction-write app)
          (error
           (herdr-app--finish-pane-transaction
            app 'failed err))))))
  (herdr-app-pane-transaction-active app))

(defun herdr-app--enqueue-pane-transaction (app transaction)
  "Append TRANSACTION to APP's Pane queue and start it when idle."
  (setf (herdr-app-pane-transactions app)
        (append (herdr-app-pane-transactions app)
                (list transaction)))
  (unless (herdr-app-pane-transaction-active app)
    (herdr-app--start-next-pane-transaction app))
  transaction)

(defun herdr-app--pane-transaction-retry (app)
  "Retry APP's active Pane transaction once against a freshly read document."
  (let ((transaction
         (herdr-app-pane-transaction-active app)))
    (setf
     (herdr-app-pane-transaction-active app)
     (plist-put
      (plist-put transaction :retried-p t)
      :recovery-in-flight nil))
    (condition-case err
        (herdr-app--pane-transaction-write app)
      (error
       (herdr-app--finish-pane-transaction app 'failed err)))))

(defun herdr-app--observe-pane-transaction (app notification-type data)
  "Advance APP's active Pane transaction from one document notification.
NOTIFICATION-TYPE is `session-document-state' or `session-document-loaded';
DATA is the Session payload."
  (let ((transaction
         (herdr-app-pane-transaction-active app)))
    (when (and transaction
               ;; An older write may outlive its read-back and queue slot.
               (or (not (plist-get data :write-token))
                   (eql (plist-get data :write-token)
                        (plist-get transaction :write-token)))
               (not (plist-get data :loading))
               (herdr-app--pane-transaction-notification-p
                transaction data))
      (pcase notification-type
        ('session-document-state
         (pcase (plist-get data :status)
           ('conflict
            ;; Session publishes the conflict once, then publishes the
            ;; forced recovery read's loading state.  Both notifications can
            ;; still carry `conflict', so one pending retry is not a second
            ;; conflict.  Only a conflict after the retry write fails.
            (cond
             ((eq (plist-get transaction :phase)
                  'awaiting-retry-loaded)
              nil)
             ((and (not (plist-get transaction :retried-p))
                   (null (plist-get transaction :retry-count)))
              (setf
               (herdr-app-pane-transaction-active app)
               (plist-put
                (plist-put transaction :retry-count 1)
                :phase 'awaiting-retry-loaded)))
             (t
              (herdr-app--finish-pane-transaction
               app 'failed
               '("Document CAS conflict persisted")))))
           ('error
            (herdr-app--finish-pane-transaction
             app 'failed
             (list "Document CAS write failed"
                   (plist-get data :error))))
           ;; `unavailable' is an uncertain write.  Keep the transaction and
           ;; let reconnect/loaded recovery decide; never kill on uncertainty.
           (_ nil)))
        ('session-document-loaded
         (let* ((session (herdr-app-session app))
                (slot
                 (herdr-app--pane-slot-for-machine-id
                  session
                  (plist-get transaction :machine-id)))
                (raw
                 (and slot
                      (herdr-session-app-document-raw-value slot)))
                (version (plist-get data :version))
                (present
                 (and raw
                      (herdr-app--pane-transaction-present-p
                       transaction raw))))
           ;; A notification read can confirm the mutation, but its absence
           ;; cannot reject a pending CAS before the conflict reply arrives.
           (when (and slot (integerp version))
             (pcase (plist-get transaction :kind)
               ('split
                (cond
                 (present
                  (herdr-app--finish-pane-transaction app 'accepted))
                 ((and (not (plist-get transaction :retried-p))
                       (or (eq (plist-get transaction :phase)
                               'awaiting-retry-loaded)
                           (and (eq (plist-get transaction :phase)
                                    'awaiting-recovery)
                                (integerp
                                 (plist-get transaction :retry-count))
                                (>= (plist-get transaction :retry-count)
                                    1))))
                  (herdr-app--pane-transaction-retry app))
                 ((eq (plist-get transaction :phase) 'awaiting-recovery)
                  (herdr-app--finish-pane-transaction
                   app 'failed
                   '("Split did not appear in the accepted document")))))
               ((or 'close 'finished)
                (cond
                 ((not present)
                  (herdr-app--finish-pane-transaction app 'accepted))
                 ((and (not (plist-get transaction :retried-p))
                       (or (eq (plist-get transaction :phase)
                               'awaiting-retry-loaded)
                           (and (eq (plist-get transaction :phase)
                                    'awaiting-recovery)
                                (integerp
                                 (plist-get transaction :retry-count))
                                (>= (plist-get transaction :retry-count)
                                    1))))
                  (herdr-app--pane-transaction-retry app))
                 ((eq (plist-get transaction :phase) 'awaiting-recovery)
                  (herdr-app--finish-pane-transaction
                   app 'failed
                   '("Pane removal did not appear in the accepted document")))))))))))))

(defun herdr-app--recover-pane-transactions (app)
  "Read back one unresolved Pane transaction from the App supervisor.
This is the only timeout path; it never resubmits a write on its own."
  (let ((transaction
         (herdr-app-pane-transaction-active app)))
    (when (and transaction
               (numberp (plist-get transaction :deadline))
               (<= (plist-get transaction :deadline) (float-time)))
      (let* ((session (herdr-app-session app))
             (slot (herdr-app--pane-slot-for-machine-id
                    session (plist-get transaction :machine-id))))
        (cond
         ((not slot)
          (herdr-app--finish-pane-transaction app 'uncertain "Document slot unavailable"))
         ((plist-get transaction :recovery-in-flight)
          (let ((transport (herdr-app-transport app)))
            (herdr-session-check-recovery-read
             session (herdr-transport-frames-consumed transport)
             (length (herdr-transport-receive-buffer transport)) slot))
          (when (and (eq transaction (herdr-app-pane-transaction-active app))
                     (not (herdr-session-app-document-read-ticket slot)))
            (herdr-app--finish-pane-transaction
             app 'uncertain
             (or (herdr-session-app-document-last-error slot)
                 "No document read available"))))
         (t
          (setf (herdr-app-pane-transaction-active app)
                (plist-put (plist-put transaction :phase 'awaiting-recovery)
                           :recovery-in-flight t))
          (herdr-session-request-document-get
           session (herdr-session-app-document-machine slot)
           (herdr-session-app-document-name slot) t)))))))

;;;; Measured Pane layout write-back

(defun herdr-app--install-pane-layout-watch (app)
  "Connect APP to the coalescing Pane layout watcher."
  (setq herdr-layout-window-commands-layout-write-function
        (lambda (frame)
          (herdr-app--sync-pane-layout app frame)))
  (herdr-layout-window-commands-install-layout-watch))

(defun herdr-app--remove-pane-layout-watch (app)
  "Disconnect APP from the Pane layout watcher and drop its pending write."
  (setq herdr-layout-window-commands-layout-write-function nil)
  (herdr-layout-window-commands-uninstall-layout-watch)
  (when (herdr-app-p app)
    (setf (herdr-app-pane-layout-write app) nil)))

(defun herdr-app--pane-layout-target (app frame)
  "Return APP's Pane layout write target for FRAME, or nil.
The target carries the visible Window geometry and the ready document slot
that owns the projected Tab."
  (let* ((session (herdr-app-session app))
         (geometry
          (herdr-layout-pane-host-frame-geometry frame))
         (pane-key
          (herdr-layout-pane-host-frame-pane-key frame)))
    (when (and geometry pane-key)
      (let* ((machine-id (plist-get pane-key :machine-id))
             (slot
              (herdr-app--pane-slot-for-machine-id
               session machine-id)))
        (when (and slot
                   (eq (herdr-session-app-document-status slot)
                       'ready)
                   (herdr-session-app-document-raw-value slot)
                   (integerp
                    (herdr-session-app-document-version slot)))
          (list :frame frame
                :geometry geometry
                :pane-key (copy-tree pane-key t)
                :machine-id machine-id
                :space-id (plist-get pane-key :space-id)
                :tab-id (plist-get pane-key :tab-id)
                :machine
                (herdr-session-app-document-machine slot)
                :document-name
                (herdr-session-app-document-name slot)
                :raw
                (herdr-session-app-document-raw-value slot)
                :version
                (herdr-session-app-document-version slot)
                :session session))))))

(defun herdr-app--pane-layout-value (target)
  "Return a cons of the measured document value and its change flag.
TARGET's displayed Tab structure first follows the real Window tree, then
the displayed Pane weights are measured on that structure.  Ids, content and
every unrelated document field are preserved; only `size.weight' and, when
the tree really changed, row/column children order are written."
  (let* ((raw (plist-get target :raw))
         (space-id (plist-get target :space-id))
         (tab-id (plist-get target :tab-id))
         (geometry (plist-get target :geometry))
         (structure
          (herdr-session-pane-mutation-sync-structure
           raw space-id tab-id geometry
           (lambda ()
             (herdr-app--new-space-id "s"))))
         (value
          (if (plist-get structure :changed-p)
              (plist-get structure :raw)
            raw))
         (sizes
          (herdr-session-pane-mutation-sync-sizes
           value space-id tab-id geometry))
         (final
          (if (plist-get sizes :changed-p)
              (plist-get sizes :raw)
            value)))
    (cons final
          (or (and (plist-get structure :changed-p) t)
              (and (plist-get sizes :changed-p) t)))))

(defun herdr-app--submit-pane-layout-value (app target)
  "Submit TARGET's changed Pane layout value through one CAS write.
A Pane transaction owns the document until it settles, so the call defers
instead of risking the transaction's single retry."
  (if (or (herdr-app-pane-transaction-active app)
          (herdr-app-pane-transactions app)
          (herdr-app-pane-layout-write app))
      (progn
        (herdr-layout-window-commands-schedule-layout-write
         (plist-get target :frame))
        nil)
    (let ((value-change (herdr-app--pane-layout-value target)))
      (when (cdr value-change)
        (setf (herdr-app-pane-layout-write app)
              (list :machine-id (plist-get target :machine-id)
                    :machine (plist-get target :machine)
                    :document-name
                    (plist-get target :document-name)
                    :version (plist-get target :version)
                    :frame (plist-get target :frame)
                    :retried-p nil
                    :phase 'awaiting-write))
        (condition-case err
            (herdr-app--write-document
             (plist-get target :session)
             (plist-get target :machine)
             (plist-get target :machine-id)
             (plist-get target :document-name)
             (car value-change)
             (plist-get target :version))
          (error
           (setf (herdr-app-pane-layout-write app) nil)
           (setf (herdr-app-last-error app) err)
           nil))))))

(defun herdr-app--sync-pane-layout (app frame)
  "Write FRAME's real Emacs Pane geometry back to APP's document.
The write is skipped while a Pane transaction is active; the suppressed
Window hook fires again when the accepted render settles the tree."
  (when (and app
             (eq app herdr-app--instance)
             (herdr-app-active-p)
             (frame-live-p frame)
             (herdr-layout-frame-mode-active-p frame)
             (not herdr-layout-pane-host--in-mutation))
    (let ((target (herdr-app--pane-layout-target app frame)))
      (when target
        (herdr-app--submit-pane-layout-value app target)))))

(defun herdr-app--pane-layout-write-entry-p (app data)
  "Return non-nil when DATA describes APP's pending Pane layout write."
  (let ((pending (herdr-app-pane-layout-write app)))
    (and pending
         (equal (plist-get pending :machine-id)
                (plist-get data :machine-id))
         (equal (plist-get pending :document-name)
                (plist-get data :name)))))

(defun herdr-app--retry-pane-layout-write (app frame)
  "Recompute APP's Pane layout against a freshly read document for FRAME."
  (setf (herdr-app-pane-layout-write app) nil)
  (when (frame-live-p frame)
    (herdr-app--sync-pane-layout app frame)))

(defun herdr-app--observe-pane-layout-write
    (app notification-type data)
  "Advance APP's background Pane layout write from one document event.
A CAS conflict is resolved by one recompute against the version the Session
re-read; a persistent conflict keeps the document authoritative."
  (when (herdr-app--pane-layout-write-entry-p app data)
    (let ((pending (herdr-app-pane-layout-write app)))
      (pcase notification-type
        ('session-document-state
         (pcase (plist-get data :status)
           ('conflict
            (cond
             ((eq (plist-get pending :phase) 'awaiting-loaded)
              nil)
             ((plist-get pending :retried-p)
              (setf (herdr-app-pane-layout-write app) nil)
              (setf (herdr-app-last-error app)
                    '("Pane layout write conflict persisted")))
             (t
              (setf (herdr-app-pane-layout-write app)
                    (plist-put pending :phase 'awaiting-loaded)))))
           ('error
            (setf (herdr-app-pane-layout-write app) nil)
            (setf (herdr-app-last-error app)
                  (list "Pane layout write failed"
                        (plist-get data :error))))
           ('unavailable
            (setf (herdr-app-pane-layout-write app) nil))
           ('ready
            (let ((version (plist-get data :version)))
              (when (and (integerp version)
                         (> version
                            (plist-get pending :version)))
                (setf (herdr-app-pane-layout-write app) nil))))))
        ('session-document-loaded
         (when (eq (plist-get pending :phase) 'awaiting-loaded)
           (setf (herdr-app-pane-layout-write app)
                 (plist-put pending :retried-p t))
           (herdr-app--retry-pane-layout-write
            app (plist-get pending :frame))))))))

(defun herdr-app--handle-pane-terminal-finished (app data)
  "Remove the Pane bound to a naturally finished Terminal in DATA.
A Terminal with no Pane reference changes no document structure."
  (let* ((transition (plist-get data :transition))
         (kind (plist-get transition :kind))
         (address
          (or (plist-get transition :terminal)
              (plist-get data :terminal)))
         (key (or (plist-get data :key)
                  (plist-get transition :key))))
    (when (and (eq kind 'finished)
               (herdr-app--terminal-address-p address)
               (not (herdr-app--pane-transaction-for-terminal-p
                     app address)))
      (let* ((session (herdr-app-session app))
             (core-id (herdr-session-core-id session))
             (transactions nil))
        (dolist (slot (herdr-session-documents session))
          (when (equal (herdr-session-app-document-name slot)
                       herdr-session-document-name)
            (let* ((raw
                    (herdr-session-app-document-raw-value slot))
                   (machine-id
                    (or (herdr-session-app-document-machine-id slot)
                        (and (null
                              (herdr-session-app-document-machine slot))
                             core-id)))
                   (references
                    (and raw
                         (herdr-session-pane-mutation-terminal-references
                          raw address))))
              (when (and references
                         ;; A Terminal key is Core-scoped.  A reference in a
                         ;; different machine's document is a different key.
                         (or (null key)
                             (equal machine-id
                                    (plist-get key :core-id))))
                (push
                 (list :kind 'finished
                       :phase 'queued
                       :machine
                       (herdr-session-app-document-machine slot)
                       :document-name
                       (herdr-session-app-document-name slot)
                       :machine-id machine-id
                       :terminal-address address)
                 transactions)))))
        (dolist (transaction (nreverse transactions))
          (herdr-app--enqueue-pane-transaction app transaction))))))

(defun herdr-app--abort-pane-transactions (app)
  "Drop APP's pending Pane transactions, killing only unplaced Terminals.
Explicit close and natural finish never own a Terminal kill before document
acceptance, so stopping the App must not kill those Terminals."
  (let ((transactions
         (append (herdr-app-pane-transactions app)
                 (and (herdr-app-pane-transaction-active app)
                      (list (herdr-app-pane-transaction-active app))))))
    (setf (herdr-app-pane-transactions app) nil
          (herdr-app-pane-transaction-active app) nil)
    (dolist (transaction transactions)
      (when (eq (plist-get transaction :kind) 'split)
        (herdr-app--kill-terminal
         (herdr-app-transport app)
         (plist-get transaction :terminal-address))))))

(defun herdr-app--confirm-space-close (descriptor)
  "Ask the existing Herdr Space close confirmation for DESCRIPTOR."
  (y-or-n-p
   (format
    "Close Herdr Space \"%s\" (%d tab(s), %d terminal(s))? "
    (plist-get descriptor :name)
    (plist-get descriptor :tab-count)
    (plist-get descriptor :terminal-count))))

(defun herdr-app--pane-space-close-descriptor (app target)
  "Return a Space close descriptor for TARGET's Space.
Layout's public descriptor is used when available; the projection supplies
an equivalent fallback for isolated tests."
  (let* ((space-key (plist-get target :space-key))
         (descriptor
          (herdr-layout-space-close-descriptor
           (herdr-app-layout app) space-key))
         (space (plist-get target :space))
         (tabs (plist-get space :tabs)))
    (or descriptor
        (list :name (or (plist-get space :name) "Space")
              :tab-count (length tabs)
              :terminal-count
              (cl-loop
               for tab in tabs
               sum (length (plist-get tab :panes)))))))

(defun herdr-app-pane-split (app direction &optional pane-key frame)
  "Split APP's focused Terminal Pane in DIRECTION.
DIRECTION is \"right\"/`right' (`row') or \"down\"/`down' (`column').
PANE-KEY optionally names the target Pane; FRAME defaults to the selected
frame.  Return the queued transaction.  The Terminal starts through
`terminal.run' before this call returns, while the document CAS and retry are
owned by APP's Pane transaction queue."
  (herdr-app--ensure-active app)
  (let ((orientation
         (pcase direction
           ((or "right" 'right) "row")
           ((or "down" 'down) "column")
           (_
            (signal 'herdr-app-terminal-error
                    (list "Pane split direction must be right or down"
                          direction))))))
    (let* ((target
            (herdr-app--pane-target app pane-key frame))
           (address
            (herdr-app--pane-run-terminal app target))
           (new-pane-id
            (herdr-app--new-space-id "pane"))
           (transaction
            (list
             :kind 'split
             :phase 'queued
             :machine (plist-get target :machine)
             :document-name (plist-get target :document-name)
             :machine-id (plist-get target :machine-id)
             :space-id (plist-get target :space-id)
             :tab-id (plist-get target :tab-id)
             :target-pane-id (plist-get target :pane-id)
             :new-pane-id new-pane-id
             :new-pane-key
             (herdr-session-pane-projection-pane-key
              (plist-get target :machine-id)
              (plist-get target :space-id)
              (plist-get target :tab-id)
              new-pane-id)
             :container-id (herdr-app--new-space-id "s")
             :orientation orientation
             :terminal-address address
             :frame (plist-get target :frame)
             :cwd (plist-get target :cwd))))
      (herdr-app--enqueue-pane-transaction app transaction))))

(defun herdr-app-pane-close (app &optional pane-key frame)
  "Explicitly close APP's Terminal Pane named by PANE-KEY.
The document CAS removal is submitted first; `terminal.kill' runs only after
the document accepts the removal.  If this Pane is the last one in its Space,
the existing Space close confirmation is asked before writing.  Return the
queued transaction, or nil when the Pane is already absent."
  (herdr-app--ensure-active app)
  (let* ((target (herdr-app--pane-target app pane-key frame))
         (raw (plist-get target :raw))
         (preview
          (herdr-session-pane-mutation-remove
           raw
           :pane-id (plist-get target :pane-id)
           :terminal-address (plist-get target :terminal-address))))
    (when (plist-get preview :changed-p)
      (let ((confirmed
             (or (null (plist-get preview :removed-space-ids))
                 (herdr-app--confirm-space-close
                  (herdr-app--pane-space-close-descriptor
                   app target)))))
        (when confirmed
          (herdr-app--enqueue-pane-transaction
           app
           (list
            :kind 'close
            :phase 'queued
            :machine (plist-get target :machine)
            :document-name (plist-get target :document-name)
            :machine-id (plist-get target :machine-id)
            :space-id (plist-get target :space-id)
            :tab-id (plist-get target :tab-id)
            :pane-id (plist-get target :pane-id)
            :terminal-address (plist-get target :terminal-address)
            :frame (plist-get target :frame))))))))

(defun herdr-app--space-close-request (app payload)
  "Handle a close request for APP from a Space tab or command.
Unconfirmed requests ask for confirmation showing Space name, Tab count
and Terminal count.  Confirmed requests submit the close intent; the
document CAS and terminal cleanup follow asynchronously and the tab is
only removed after the document confirms the close."
  (herdr-app--ensure-active app)
  (let* ((frame (or (plist-get payload :frame)
                    (selected-frame)))
         (layout (herdr-app-layout app))
         (space-key (plist-get payload :space-key)))
    (unless (and (frame-live-p frame)
                 (herdr-layout-frame-mode-active-p frame))
      (signal 'herdr-app-error
              (list
               "Herdr Layout mode is not enabled in this frame"
               frame)))
    (unless (herdr-layout-space-key-p space-key)
      (signal 'herdr-app-error
              (list "Current tab is not a Herdr Space tab"
                    space-key)))
    (when (herdr-layout-space-close-pending-p layout frame)
      (signal 'herdr-app-error
              (list "A Space close is already in progress"
                    frame)))
    (let ((descriptor
           (herdr-layout-space-close-descriptor
            layout space-key)))
      (unless descriptor
        (signal 'herdr-app-error
                (list "Space is not in the current document"
                      space-key)))
      (if (y-or-n-p
           (format
            "Close Herdr Space \"%s\" (%d tab(s), %d terminal(s))? "
            (plist-get descriptor :name)
            (plist-get descriptor :tab-count)
            (plist-get descriptor :terminal-count)))
          (herdr-app--submit-space-intent
           app
           (list
            :operation 'close
            :frame frame
            :machine (plist-get descriptor :machine)
            :machine-id (plist-get descriptor :machine-id)
            :space-id (plist-get descriptor :space-id)
            :name (plist-get descriptor :name)
            :folder (plist-get descriptor :folder)
            :version
            (let ((slot
                   (herdr-session-document
                    (herdr-app-session app)
                    (plist-get descriptor :machine)
                    herdr-session-document-name)))
              (and slot
                   (herdr-session-app-document-version slot)))
            :terminal-addresses
            (plist-get descriptor :terminal-addresses)))
        nil))))

(defun herdr-app--command-effect-space-close (app _payload)
  "Execute space-close command for APP on the selected frame."
  (herdr-app--space-close-request
   app
   (list :frame (selected-frame)
         :space-key
         (herdr-layout-current-space-key (selected-frame)))))

(defun herdr-app--command-effect-pane-split (app payload)
  "Execute pane-split command PAYLOAD for APP.
The native-command adapter reaches this seam only from an active Layout
frame; the App never guesses a non-Pane Host Window's semantics."
  (let ((frame (selected-frame)))
    (unless (herdr-layout-frame-mode-active-p frame)
      (signal 'herdr-app-error
              (list "Herdr Layout mode is not enabled in this frame"
                    frame)))
    (herdr-app-pane-split
     app (plist-get payload :direction)
     (plist-get payload :pane-key) frame)))

(defun herdr-app--command-effect-pane-close (app payload)
  "Execute pane-close command PAYLOAD for APP."
  (let ((frame (selected-frame)))
    (unless (herdr-layout-frame-mode-active-p frame)
      (signal 'herdr-app-error
              (list "Herdr Layout mode is not enabled in this frame"
                    frame)))
    (herdr-app-pane-close
     app (plist-get payload :pane-key) frame)))

(defun herdr-app--window-command-dispatch (app action)
  "Dispatch native Window command ACTION for APP.
Split and close actions become Pane transactions owned by APP.  The
native command never creates a second Window for an existing Terminal
buffer.  Return non-nil after Herdr owns the invocation, including a
close for a Pane that is already absent."
  (let ((pane-key (plist-get action :pane-key))
        (frame (plist-get action :frame)))
    (pcase (plist-get action :action)
      ('split-down
       (herdr-app-pane-split app 'down pane-key frame))
      ('split-right
       (herdr-app-pane-split app 'right pane-key frame))
      ('delete-pane
       (herdr-app-pane-close app pane-key frame))
      (_
       (signal 'herdr-app-error
               (list "Unknown native Window command action"
                     (plist-get action :action)))))
    t))

(defun herdr-app--submit-layout-interaction
    (app kind key &optional space-key frame)
  "Submit one Layout interaction KIND with stable KEY.
FRAME defaults to the selected frame."
  (let* ((frame (or frame (selected-frame)))
         (payload
          (append
           (list :kind kind :key (copy-tree key t) :frame frame)
           (and space-key
                (list :space-key (copy-tree space-key t))))))
    (herdr-app--layout-event-port
     app 'layout/interaction-intent payload
     (list :source 'commands :frame frame))))

(defun herdr-app--shared-model-tab-p (model space-id tab-id)
  "Return non-nil when MODEL contains TAB-ID in SPACE-ID."
  (let ((space
         (cl-find-if
          (lambda (entry)
            (equal space-id (plist-get entry :id)))
          (append (plist-get model :spaces) nil))))
    (and space
         (cl-find-if
          (lambda (tab)
            (equal tab-id (plist-get tab :id)))
          (append (plist-get space :tabs) nil)))))

(defun herdr-app--resolve-pending-tab-selects (app data)
  "Select pending Tabs once DATA contains their authoritative document."
  (let* ((machine-id (plist-get data :machine-id))
         (model (plist-get data :shared-model))
         (remaining nil))
    (dolist (pending (reverse (herdr-app-pending-tab-selects app)))
      (let* ((space-id (plist-get pending :space-id))
             (tab-id (plist-get pending :tab-id))
             (frame (plist-get pending :frame)))
        (if (and (equal machine-id
                        (plist-get pending :machine-id))
                 (frame-live-p frame)
                 (herdr-app--shared-model-tab-p
                  model space-id tab-id))
            (herdr-app--submit-layout-interaction
             app 'tab
             (herdr-layout-tab-key machine-id space-id tab-id)
             (herdr-layout-space-key machine-id space-id)
             frame)
          (when (frame-live-p frame)
            (push pending remaining)))))
    (setf (herdr-app-pending-tab-selects app)
          (nreverse remaining))))

(defun herdr-app--command-effect-space-select (app payload)
  "Execute Space select command PAYLOAD for APP."
  (herdr-app--submit-layout-interaction
   app 'space (plist-get payload :space-key)))

(defun herdr-app--command-effect-space-direction (app payload)
  "Execute next/previous Space command PAYLOAD for APP."
  (let ((space-key
         (herdr-layout-neighbor-space-key
          (herdr-app-layout app)
          (plist-get payload :direction)
          (selected-frame))))
    (when space-key
      (herdr-app--submit-layout-interaction
       app 'space space-key))))

(defun herdr-app--command-effect-tab-select (app payload)
  "Execute Herdr Tab select command PAYLOAD for APP."
  (let ((tab-key (plist-get payload :tab-key)))
    (herdr-app--submit-layout-interaction
     app 'tab tab-key
     (list :machine-id (plist-get tab-key :machine-id)
           :space-id (plist-get tab-key :space-id)))))

(defun herdr-app--command-effect-focus-agent (app payload)
  "Execute Agent focus command PAYLOAD for APP."
  (herdr-app--submit-layout-interaction
   app 'agent (plist-get payload :terminal-key)))

(defun herdr-app--submit-space-intent (app payload)
  "Submit a Space intent PAYLOAD from APP through the frozen binding."
  (herdr-app-submit-binding
   (herdr-app-runtime app) 'layout-space-intent
   payload nil nil 1
   (herdr-layout-id (herdr-app-layout app))))

(defun herdr-app--space-transaction-port (app operation payload)
  "Execute one Space transaction OPERATION for APP.
This is the sole composition-root owner of the document CAS and
terminal I/O behind Layout's `layout/space-transaction' effects."
  (herdr-app--ensure-active app)
  (let* ((session (herdr-app-session app))
         (transport (herdr-app-transport app)))
    (pcase operation
      ('close-commit
       (let* ((machine (plist-get payload :machine))
              (slot
               (herdr-session-document
                session machine herdr-session-document-name))
              (raw-value
               (and slot
                    (herdr-session-app-document-raw-value slot)))
              (version
               (or (plist-get payload :version)
                   (and slot
                        (herdr-session-app-document-version
                         slot))))
              (value
               (herdr-app--document-without-space
                raw-value (plist-get payload :space-id))))
         (herdr-app--write-document
          session machine (plist-get payload :machine-id) herdr-session-document-name
          value version)))
      ('space-closed
       (dolist (address
                (plist-get payload :terminal-addresses))
         (herdr-app--kill-terminal transport address)))
      ('create-failed
       (let ((address (plist-get payload :terminal-address)))
         (when (herdr-app--terminal-address-p address)
           (herdr-app--kill-terminal transport address))))
      (_
       (signal 'herdr-app-error
               (list "Unknown Space transaction operation"
                     operation))))))

(defun herdr-app--install-command-effects (runtime app)
  "Register Commands local effects on RUNTIME for APP."
  (dolist
      (entry
       `((commands/toggle-tree
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-toggle-tree app payload)))
         (commands/follow-tree
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-follow-tree app payload)))
         (commands/pin-tree
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-pin-tree app payload)))
         (commands/select-terminal
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-select-terminal app payload)))
         (commands/open-file
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-open-file app payload)))
         (commands/enable-layout-mode
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-enable-layout app payload)))
         (commands/disable-layout-mode
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-disable-layout app payload)))
         (commands/space-new
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-space-new app payload)))
         (commands/tab-new
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-tab-new app payload)))
         (commands/space-rename
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-space-rename app payload)))
         (commands/tab-rename
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-tab-rename app payload)))
         (commands/space-close
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-space-close app payload)))
         (commands/space-select
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-space-select app payload)))
         (commands/space-next
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-space-direction app payload)))
         (commands/space-prev
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-space-direction app payload)))
         (commands/tab-select
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-tab-select app payload)))
         (commands/focus-agent
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-focus-agent app payload)))
         (commands/side-window-toggle
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-side-window-toggle
                app payload)))
         (commands/pane-split
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-pane-split app payload)))
         (commands/pane-close
          . ,(lambda (_runtime payload)
               (herdr-app--command-effect-pane-close app payload)))))
    (herdr-runtime-register-local-effect runtime (car entry) (cdr entry)))
  runtime)

(defun herdr-app--dispatch-command-event (_app event)
  "Translate and execute one command/submit EVENT for APP."
  (let* ((payload (plist-get event :payload))
         (effect
          (herdr-commands-dispatch
           (plist-get payload :command)
           (plist-get payload :arguments)
           (plist-get event :correlation-id)
           (plist-get event :context))))
    (list :effects (list effect))))

(defun herdr-app--install-connection-bindings (app generation)
  "Install connection bindings on APP for GENERATION."
  (let ((runtime (herdr-app-runtime app)))
    (dolist (binding-id
             '(transport-message transport-closed transport-error))
      (herdr-app-install-binding
       runtime binding-id generation generation))))

(defun herdr-app--ensure-connection-bindings (app generation)
  "Install any missing connection bindings on APP for GENERATION."
  (let ((runtime (herdr-app-runtime app)))
    (dolist (binding-id
             '(transport-message transport-closed transport-error))
      (unless
          (herdr-app--active-bindings-for-id
           runtime binding-id generation)
        (herdr-app-install-binding
         runtime binding-id generation generation)))))

(defun herdr-app--start-lifecycle-supervisor (app)
  "Start APP's sole lifecycle supervisor timer."
  (unless (herdr-app-lifecycle-running-p app)
    (setf (herdr-app-lifecycle-running-p app) t
          (herdr-app-lifecycle-generation app)
          (1+ (herdr-app-lifecycle-generation app))
          (herdr-app-lifecycle-timer app)
          (run-at-time
           herdr-app-lifecycle-interval
           herdr-app-lifecycle-interval
           #'herdr-app-lifecycle-tick
           app)))
  (herdr-app-lifecycle-timer app))

(defun herdr-app--stop-lifecycle-supervisor (app)
  "Stop APP's lifecycle supervisor and clear every timer-owned state."
  (let ((timer (herdr-app-lifecycle-timer app)))
    (when (timerp timer)
      (cancel-timer timer)))
  (setf (herdr-app-lifecycle-timer app) nil
        (herdr-app-lifecycle-running-p app) nil
        (herdr-app-lifecycle-generation app)
        (1+ (herdr-app-lifecycle-generation app))
        (herdr-app-subscription-in-flight app) nil
        (herdr-app-reconnect-in-flight app) nil
        (herdr-app-reconnect-pending-p app) nil
        (herdr-app-reconnect-not-before app) nil
        (herdr-app-machine-list-in-flight app) nil
        (herdr-app-machine-poll-pending-p app) nil)
  (clrhash (herdr-app-reattach-candidates app))
  (clrhash (herdr-app-reattach-in-flight app))
  nil)

(defun herdr-app--transport-request-id (request)
  "Return REQUEST's integer id, or nil."
  (cond
   ((integerp request) request)
   ((herdr-transport-request-p request)
    (herdr-transport-request-id request))
   ((and (listp request)
         (integerp (plist-get request :id)))
    (plist-get request :id))
   (t nil)))

(defun herdr-app--request-machine-list (app)
  "Start at most one asynchronous `machine.list' request for APP.
A terminal-triggered poll may arrive while one request is running; the
pending flag remains set and is consumed by a later supervisor tick."
  (when (and app
             (eq app herdr-app--instance)
             (herdr-app-active-p)
             (herdr-app-lifecycle-running-p app)
             (not (herdr-app-disconnect-requested-p app))
             (not (herdr-app-machine-list-in-flight app)))
    (let ((transport (herdr-app-transport app)))
      (when (and (herdr-transport-p transport)
                 (eq (herdr-transport-state transport) 'connected))
        (setf (herdr-app-machine-poll-pending-p app) nil)
        (condition-case err
            (let* ((request
                    (herdr-transport-request-async
                     transport "machine.list" nil))
                   (request-id
                    (herdr-app--transport-request-id request)))
              (if request-id
                  (prog1 request
                    (setf
                     (herdr-app-machine-list-in-flight app)
                     (list
                      :request-id request-id
                      :observed-at (float-time)
                      :crossings 0
                      :frames (herdr-transport-frames-consumed transport)
                      :partial-size (length (herdr-transport-receive-buffer transport))
                      :suspect nil
                      :connection-generation
                      (herdr-transport-connection-generation
                       transport)
                      :lifecycle-generation
                      (herdr-app-lifecycle-generation app))))
                (herdr-session-machine-list-failure
                 (herdr-app-session app)
                 "machine.list returned no request id")
                nil))
          (error
           (setf (herdr-app-last-error app) err)
           (herdr-session-machine-list-failure
            (herdr-app-session app) err)
           nil))))))

(defun herdr-app--queue-reattach-candidate
    (app terminal-id source &optional context)
  "Merge TERMINAL-ID as a pending reattach candidate from SOURCE."
  (when (and app
             (eq app herdr-app--instance)
             (herdr-app-active-p)
             (not (herdr-app-disconnect-requested-p app)))
    (let* ((session (herdr-app-session app))
           (terminal
            (and terminal-id
                 (herdr-session-terminal session terminal-id)))
           (key (and terminal (plist-get terminal :key)))
           (attachment
            (and terminal-id
                 (herdr-app-terminal-attachment app terminal-id)))
           (bridge
            (and attachment
                 (herdr-app-attachment-bridge attachment)))
           (bridge-state
            (and bridge
                 (herdr-terminal-bridge-state bridge))))
      (cond
       ((or (null terminal)
            (null key)
            (not (eq (plist-get terminal :state) 'live))
            (null bridge)
            (memq bridge-state '(detached ended)))
        (when key
          (remhash key
                   (herdr-app-reattach-candidates app)))
        nil)
       ((eq bridge-state 'lost)
        (let ((candidate
               (list
                :key (copy-tree key t)
                :terminal-id (plist-get terminal :address)
                :source source
                :connection-generation
                (or (plist-get context :connection-generation)
                    (herdr-session-connection-generation session))
                :subscription-epoch
                (or (plist-get context :subscription-epoch)
                    (herdr-session-subscription-epoch session))
                :session-attach-epoch
                (or (plist-get terminal :attach-epoch) 0)
                :bridge-attach-epoch
                (herdr-terminal-bridge-attach-epoch bridge))))
          (puthash key candidate
                   (herdr-app-reattach-candidates app))
          candidate))
       (t nil)))))

(defun herdr-app--attachment-for-terminal-key (app key)
  "Return APP's attachment whose Session Terminal key is KEY."
  (let (found)
    (maphash
     (lambda (terminal-id attachment)
       (when (and (not found)
                  (equal key
                         (or (herdr-app-attachment-terminal-key attachment)
                             (herdr-app--terminal-identity
                              app terminal-id))))
         (setq found attachment)))
     (herdr-app-terminal-attachments app))
    found))

(defun herdr-app--reattach-candidate-state
    (app candidate)
  "Return `ok' or the current condition blocking CANDIDATE for APP."
  (let* ((session (herdr-app-session app))
         (transport (herdr-app-transport app))
         (key (plist-get candidate :key))
         (terminal-id (plist-get candidate :terminal-id))
         (terminal (herdr-session-terminal-by-key session key))
         (attachment
          (herdr-app--attachment-for-terminal-key app key))
         (bridge
          (and attachment
               (herdr-app-attachment-bridge attachment)))
         (engine
          (and bridge
               (herdr-terminal-bridge-engine bridge))))
    (cond
     ((or (not (herdr-app-active-p))
          (not (eq app herdr-app--instance))
          (herdr-app-disconnect-requested-p app)
          (not (herdr-app-lifecycle-running-p app)))
      'app-inactive)
     ((or (not (herdr-transport-p transport))
          (not (eq (herdr-transport-state transport) 'connected)))
      'transport-unavailable)
     ((not (eq (herdr-session-state session) 'ready))
      'session-not-ready)
     ((not (equal
            (plist-get candidate :connection-generation)
            (herdr-session-connection-generation session)))
      'connection-stale)
     ((not (equal
            (plist-get candidate :subscription-epoch)
            (herdr-session-subscription-epoch session)))
      'subscription-stale)
     ((or (null terminal)
          (not (eq (plist-get terminal :state) 'live)))
      'terminal-ended)
     ((or (not
           (equal
            (plist-get candidate :session-attach-epoch)
            (or (plist-get terminal :attach-epoch) 0))))
      'session-attach-stale)
     ((not (herdr-session-terminal-machine-available-p
            session terminal))
      'machine-unavailable)
     ((or (null attachment)
          (null bridge)
          (not (equal
                (herdr-app-attachment-terminal-id attachment)
                terminal-id)))
      'bridge-missing)
     ((or (null engine)
          (not (eq (herdr-terminal-engine-state engine) 'alive)))
      'engine-not-alive)
     ((memq (herdr-terminal-bridge-state bridge)
            '(attaching attached detached ended))
      'bridge-not-lost)
     ((not
       (equal
        (plist-get candidate :bridge-attach-epoch)
        (herdr-terminal-bridge-attach-epoch bridge)))
      'bridge-attach-stale)
     ((gethash key (herdr-app-reattach-in-flight app))
      'reattach-in-flight)
     (t 'ok))))

(defun herdr-app--evaluate-reattach-candidates (app)
  "Evaluate APP's pending candidates once on the supervisor tick."
  (when (and app
             (eq app herdr-app--instance)
             (herdr-app-active-p)
             (herdr-app-lifecycle-running-p app)
             (not (herdr-app-disconnect-requested-p app))
             (not (herdr-app-machine-list-in-flight app)))
    (let ((candidates
           (let (values)
             (maphash
              (lambda (_key candidate)
                (push (copy-tree candidate t) values))
              (herdr-app-reattach-candidates app))
             values)))
      (dolist (candidate candidates)
        (let* ((key (plist-get candidate :key))
               (terminal-id (plist-get candidate :terminal-id))
               (state
                (herdr-app--reattach-candidate-state
                 app candidate)))
          (cond
           ((memq state
                  '(terminal-ended connection-stale
                    subscription-stale session-attach-stale
                    bridge-attach-stale bridge-not-lost bridge-missing))
            (remhash key
                     (herdr-app-reattach-candidates app)))
           ((eq state 'ok)
            (setf (gethash key
                           (herdr-app-reattach-in-flight app))
                  t)
            (unwind-protect
                (condition-case err
                    (let* ((attachment
                            (herdr-app--attachment-for-terminal-key
                             app key))
                           (bridge
                            (herdr-app-attachment-bridge attachment))
                           (engine
                            (herdr-terminal-bridge-engine bridge)))
                      (herdr-app-attach-terminal
                       app terminal-id
                       :columns
                       (herdr-terminal-engine-columns engine)
                       :rows
                       (herdr-terminal-engine-rows engine)
                       :resumed t
                       :buffer-name
                       (herdr-terminal-engine-buffer-name engine))
                      (when
                          (eq (herdr-terminal-bridge-state bridge)
                              'attached)
                        (remhash
                         key
                         (herdr-app-reattach-candidates app))))
                  (error
                   (setf (herdr-app-last-error app) err)
                   ;; The failed attempt advances attach epochs while Bridge
                   ;; remains lost.  Re-merge with current context for a later
                   ;; supervisor tick instead of creating a retry timer.
                   (herdr-app--queue-reattach-candidate
                    app terminal-id 'attach-retry)))
              (remhash key
                       (herdr-app-reattach-in-flight app))))
           (t nil)))))
    (hash-table-count (herdr-app-reattach-candidates app))))

(defun herdr-app--queue-lost-reattach-candidates
    (app source)
  "Queue every lost live attachment in APP under SOURCE."
  (maphash
   (lambda (terminal-id attachment)
     (let ((bridge
            (herdr-app-attachment-bridge attachment)))
       (when (and bridge
                  (eq (herdr-terminal-bridge-state bridge) 'lost))
         (herdr-app--queue-reattach-candidate
          app terminal-id source))))
   (herdr-app-terminal-attachments app))
  (hash-table-count (herdr-app-reattach-candidates app)))

(defun herdr-app--machine-list-response
    (app transport value)
  "Apply a matching asynchronous machine response VALUE for APP.
Return non-nil when VALUE belonged to APP's current machine request."
  (let* ((flight (herdr-app-machine-list-in-flight app))
         (reply (and (listp value) (plist-get value :reply)))
         (request-id
          (and reply
               (herdr-transport-json-get reply "id")))
         (generation (and (listp value)
                          (plist-get value :generation))))
    (when (and flight reply
               (equal request-id
                      (plist-get flight :request-id)))
      (if
          (or
           (not (eq transport (herdr-app-transport app)))
           (not
            (equal
             (plist-get flight :lifecycle-generation)
             (herdr-app-lifecycle-generation app)))
           (not
            (equal
             (plist-get flight :connection-generation)
             generation))
           (not
            (equal
             (plist-get flight :connection-generation)
             (herdr-transport-connection-generation transport))))
          (progn
            (setf (herdr-app-machine-list-in-flight app) nil)
            (herdr-session-machine-list-failure
             (herdr-app-session app)
             "stale machine.list response")
            t)
        (setf (herdr-app-machine-list-in-flight app) nil)
        (let ((error-object
               (herdr-transport-json-get reply "error")))
          (if error-object
              (progn
                (setf (herdr-app-last-error app) error-object)
                (herdr-session-machine-list-failure
                 (herdr-app-session app) error-object))
            (condition-case err
                (let* ((result
                        (herdr-transport-json-get reply "result"))
                       (changes
                        (herdr-session-machine-list-result
                         (herdr-app-session app) result)))
                  (when (plist-get changes :recovered)
                    (herdr-app--queue-lost-reattach-candidates
                     app 'machine-recovered)))
              (error
               (setf (herdr-app-last-error app) err)
               (herdr-session-machine-list-failure
                (herdr-app-session app) err)))))
        t))))

(defun herdr-app--request-auto-reconnect (app)
  "Schedule APP's next automatic reconnect through its supervisor.
Return the delay in seconds, or nil when automatic reconnect is disabled."
  (when (and app
             (eq app herdr-app--instance)
             (herdr-app-active-p)
             (herdr-app-lifecycle-running-p app)
             (herdr-app-ever-connected-p app)
             (not (herdr-app-disconnect-requested-p app)))
    (let* ((wsl (and (herdr-app--wsl-p) t))
           (delay
            (herdr-transport-retry-delay
             (herdr-app-reconnect-failures app) wsl)))
      (setf (herdr-app-reconnect-pending-p app) t
            (herdr-app-reconnect-not-before app)
            (+ (float-time) delay))
      delay)))

(defun herdr-app--transport-callback
    (app binding-id transport value)
  "Deliver transport ingress VALUE from TRANSPORT through APP BINDING-ID."
  (when (and app
             (eq app herdr-app--instance)
             (eq transport (herdr-app-transport app))
             ;; Reject retired control callbacks before touching poll or
             ;; retry state, including close/error outside Runtime dispatch.
             (or (not (and (listp value) (plist-get value :generation)))
                 (equal (plist-get value :generation)
                        (herdr-transport-connection-generation transport))))
    (let* ((runtime (herdr-app-runtime app))
           (generation
            (or (and (listp value) (plist-get value :generation))
                (herdr-transport-connection-generation transport)))
           (event-type
            (pcase binding-id
              ('transport-message 'transport/message)
              ('transport-closed 'transport/closed)
              ('transport-error 'transport/error)))
           (reply (and (listp value) (plist-get value :reply)))
           (event
            (herdr-event-create
             :event-id (herdr-runtime-allocate-event-id runtime)
             :type event-type
             :source 'transport
             :session-id (herdr-runtime-session-id runtime)
             :correlation-id
             (and reply
                  (herdr-transport-json-get reply "id"))
             :payload value
             :context
             (list :connection-generation generation))))
      (when (eq binding-id 'transport-message)
        (herdr-app--machine-list-response
         app transport value))
      (condition-case err
          (herdr-app-dispatch-binding
           runtime binding-id event generation generation)
        (herdr-binding-unregistered
         nil)
        (error
         (setf (herdr-app-last-error app) err)))
      (when (memq binding-id '(transport-closed transport-error))
        (setf (herdr-app-machine-list-in-flight app) nil
              (herdr-app-machine-poll-pending-p app) t)
        (herdr-app-unbind-lifecycle
         runtime 'connection generation)
        (herdr-app--request-auto-reconnect app))
      event)))

(defun herdr-app--configure-transport-callbacks (app)
  "Install the fixed transport ingress wrappers on APP."
  (let ((transport (herdr-app-transport app)))
    (herdr-transport-set-callback
     transport 'message
     (lambda (current value)
       (herdr-app--transport-callback
        app 'transport-message current value)))
    (herdr-transport-set-callback
     transport 'closed
     (lambda (current value)
       (herdr-app--transport-callback
        app 'transport-closed current value)))
    (herdr-transport-set-callback
     transport 'error
     (lambda (current value)
       (herdr-app--transport-callback
        app 'transport-error current value)))))

(defun herdr-app--mark-subscription-failure (app err)
  "Record subscription failure ERR and delegate Session recovery."
  (setf (herdr-app-last-error app) err
        (herdr-app-last-reconnect-error app) err)
  (herdr-session-mark-subscription-failure
   (herdr-app-session app) err)
  nil)

(cl-defun herdr-app-subscribe-if-needed
    (app &key force
              (params nil params-supplied-p)
              (timeout nil timeout-supplied-p))
  "Run APP's sole subscription entry with single-flight protection.
FORCE requests a fresh subscription even when the Session still appears
subscribed.  PARAMS and TIMEOUT override stored subscription settings.
Return non-nil only after the fresh snapshot commits successfully."
  (when (and app
             (eq app herdr-app--instance)
             (herdr-app-active-p)
             (herdr-app-lifecycle-running-p app)
             (not (herdr-app-disconnect-requested-p app))
             (not (herdr-app-subscription-in-flight app))
             (not (herdr-app-machine-list-in-flight app)))
    (let* ((session (herdr-app-session app))
           (transport (herdr-app-transport app))
           (options (herdr-app-connection-options app))
           (params
            (cond
             (params-supplied-p params)
             ((herdr-session-subscription-params session))
             (t (plist-get options :subscribe-params))))
           (timeout
            (cond
             (timeout-supplied-p timeout)
             ((herdr-session-subscription-timeout session))
             ((plist-get options :timeout))
             (t 15)))
           (generation (herdr-app-lifecycle-generation app)))
      (when
          (and
           (herdr-transport-p transport)
           (eq (herdr-transport-state transport) 'connected)
           (or force
               (herdr-session-resync-pending session)
               (not (herdr-session-subscribed session))))
        ;; A synchronous doc.get failure during subscribe belongs to this
        ;; attempt.  Only a committed document can clear that diagnostic.
        (setf (herdr-app-subscription-in-flight app) t
              (herdr-app-last-reconnect-error app) nil)
        (unwind-protect
            (let ((machine-bootstrap
                   (list :subscription-bootstrap t)))
              (setf (herdr-app-machine-list-in-flight app)
                    machine-bootstrap)
              (unwind-protect
                  (condition-case err
                      (progn
                        (if (> (herdr-session-snapshot-count session) 0)
                            (herdr-session-reconnect
                             session transport params timeout)
                          (herdr-session-subscribe
                           session transport params timeout))
                        (when
                            (and
                             (eq app herdr-app--instance)
                             (herdr-app-active-p)
                             (=
                              generation
                              (herdr-app-lifecycle-generation app))
                             (not
                              (herdr-app-disconnect-requested-p app)))
                          (setf
                           (herdr-app-last-error app) nil
                           (herdr-app-reconnect-failures app) 0
                           (herdr-app-reconnect-pending-p app) nil
                           (herdr-app-reconnect-not-before app) nil)
                          t))
                    (error
                     (when
                         (and
                          (eq app herdr-app--instance)
                          (herdr-app-active-p)
                          (=
                           generation
                           (herdr-app-lifecycle-generation app)))
                       (herdr-app--mark-subscription-failure app err)
                       ;; Preserve the RPC cause for the supervisor diagnostic.
                       (when (herdr-app-reconnect-in-flight app)
                         (signal (car err) (cdr err))))
                     nil))
                (when (eq (herdr-app-machine-list-in-flight app)
                          machine-bootstrap)
                  (setf (herdr-app-machine-list-in-flight app) nil))))
          (when
              (and
               (eq app herdr-app--instance)
               (herdr-app-active-p)
               (=
                generation
                (herdr-app-lifecycle-generation app)))
            (setf (herdr-app-subscription-in-flight app) nil)))))))

(cl-defun herdr-app-connect
    (app &key hc-path (timeout 15) subscribe-params)
  "Start the real `hc connect' lifecycle for APP.

HC-PATH and TIMEOUT are forwarded to Transport.  SUBSCRIBE-PARAMS are
passed to `events.subscribe'.  The operation installs connection
bindings, subscribes Session, and leaves terminal reattach explicit."
  (herdr-app--ensure-active app)
  (setf (herdr-app-disconnect-requested-p app) nil
        (herdr-app-reconnect-pending-p app) nil
        (herdr-app-reconnect-not-before app) nil
        (herdr-app-machine-poll-pending-p app) nil)
  (herdr-app--start-lifecycle-supervisor app)
  (let ((transport (herdr-app-transport app)))
    (unless (herdr-transport-p transport)
      (signal 'herdr-app-connection-error
              (list "Application has no transport record" transport)))
    (when (memq (herdr-transport-state transport)
                '(connecting connected))
      (signal 'herdr-app-connection-error
              (list "Transport is already active"
                    (herdr-transport-state transport))))
    (setf (herdr-app-connection-options app)
          (list :hc-path hc-path :timeout timeout
                :subscribe-params subscribe-params))
    (setf (herdr-transport-expected-core-id transport)
          (herdr-session-core-id (herdr-app-session app)))
    (herdr-app--configure-transport-callbacks app)
    (dolist (binding-id
             '(transport-message transport-closed transport-error))
      (herdr-app-unbind-binding
       (herdr-app-runtime app) binding-id))
    (condition-case err
        (prog1
            (herdr-transport-start
             transport :hc-path hc-path :timeout timeout)
          (let ((generation
                 (herdr-transport-connection-generation transport)))
            (herdr-app--install-connection-bindings app generation)))
      (error
       (setf (herdr-app-last-error app) err)
       (herdr-transport-stop transport)
       (herdr-app-unbind-lifecycle
        (herdr-app-runtime app) 'connection
        (herdr-transport-connection-generation transport))
       (signal (car err) (cdr err))))
    (setf (herdr-app-ever-connected-p app) t)
    (herdr-app-subscribe-if-needed
     app :force t :params subscribe-params :timeout timeout)
    transport))

(defun herdr-app-disconnect (app)
  "Stop APP's relay process without stopping the Core terminal.

Connection bindings are released after Session observes the close.
Terminal attachments retain their engine/view for later reattach."
  (herdr-app--ensure-active app)
  (setf (herdr-app-disconnect-requested-p app) t)
  (herdr-app--stop-lifecycle-supervisor app)
  (let* ((transport (herdr-app-transport app))
         (generation
          (and (herdr-transport-p transport)
               (herdr-transport-connection-generation transport))))
    (when (herdr-transport-p transport)
      (herdr-transport-stop transport))
    (when generation
      (herdr-app-unbind-lifecycle
       (herdr-app-runtime app) 'connection generation)))
  nil)

(defun herdr-app--wsl-p ()
  "Return non-nil when the current environment appears to be WSL."
  (or (getenv "WSL_DISTRO_NAME")
      (and (file-readable-p "/proc/version")
           (with-temp-buffer
             (insert-file-contents "/proc/version")
             (string-match-p "Microsoft\\|WSL"
                             (buffer-string))))))

(defun herdr-app--supervisor-reconnect-attempt (app)
  "Run one supervisor-owned connection or subscription retry for APP."
  (when (and app
             (eq app herdr-app--instance)
             (herdr-app-active-p)
             (herdr-app-lifecycle-running-p app)
             (not (herdr-app-disconnect-requested-p app))
             (not (herdr-app-reconnect-in-flight app)))
    (let* ((session (herdr-app-session app))
           (transport (herdr-app-transport app))
           (generation (herdr-app-lifecycle-generation app))
           (previous-error (herdr-app-last-reconnect-error app))
           (connected
            (eq (herdr-transport-state transport) 'connected)))
      (setf (herdr-app-reconnect-in-flight app) t)
      (unwind-protect
          (condition-case err
              (progn
                (if connected
                    (progn
                      (herdr-app--ensure-connection-bindings
                       app
                       (herdr-transport-connection-generation
                        transport))
                      (unless
                          (herdr-app-subscribe-if-needed app :force t)
                        (signal
                         'herdr-app-connection-error
                         (list "Automatic resubscribe failed"))))
                  (let ((options (herdr-app-connection-options app)))
                    (herdr-app-connect
                     app
                     :hc-path (plist-get options :hc-path)
                     :timeout (or (plist-get options :timeout) 15)
                     :subscribe-params
                     (plist-get options :subscribe-params)))
                  (unless
                      (and (herdr-session-subscribed session)
                           (eq (herdr-session-state session) 'ready))
                    (signal
                     'herdr-app-connection-error
                     (list "Automatic reconnect did not subscribe"))))
                (when
                    (and
                     (eq app herdr-app--instance)
                     (herdr-app-active-p)
                     (=
                      generation
                      (herdr-app-lifecycle-generation app))
                     (not
                      (herdr-app-disconnect-requested-p app)))
                  (herdr-app--reattach-existing-terminals app)
                  (setf
                   (herdr-app-reconnect-failures app) 0
                   (herdr-app-reconnect-pending-p app) nil
                   (herdr-app-reconnect-not-before app) nil)
                  (message "Herdr subscribed generation %s"
                           (herdr-transport-connection-generation transport))))
            (error
             (when
                 (and
                  (eq app herdr-app--instance)
                  (herdr-app-active-p)
                  (=
                   generation
                   (herdr-app-lifecycle-generation app))
                  (not (herdr-app-disconnect-requested-p app)))
               (when (or (zerop (herdr-app-reconnect-failures app))
                         (not (equal err previous-error)))
                 (message "Herdr: state stale, retrying after %s"
                          (error-message-string err)))
               (setf (herdr-app-last-reconnect-error app) err
                     (herdr-app-reconnect-failures app)
                     (1+ (herdr-app-reconnect-failures app)))
               (herdr-app--request-auto-reconnect app))))
        (when
            (and
             (eq app herdr-app--instance)
             (herdr-app-active-p)
             (=
              generation
              (herdr-app-lifecycle-generation app)))
          (setf (herdr-app-reconnect-in-flight app) nil))))))

(defun herdr-app--recover-pending-space-creates (app)
  "Start one recovery document read for expired pending Space creates.
Runs from the existing supervisor tick; never resubmits a create
intent.  A Session read already in flight is left untouched."
  (let ((layout (herdr-app-layout app))
        (session (herdr-app-session app))
        (now (float-time)))
    (dolist (pending
             (herdr-layout-pending-space-creates layout))
      (when (and (not (plist-get pending :recovery-in-flight))
                 (numberp (plist-get pending :deadline))
                 (<= (plist-get pending :deadline) now)
                 (herdr-session-request-document-get
                  session
                  (plist-get pending :machine)
                  herdr-session-document-name))
        (herdr-layout-space-create-recovery-started
         layout
         (plist-get pending :frame)
         (plist-get pending :machine-id)
         (plist-get pending :space-id))))))

(defun herdr-app--check-sync-progress (app)
  "Use APP's outstanding read-only poll to detect a silent connection."
  (let ((flight (herdr-app-machine-list-in-flight app))
        (transport (herdr-app-transport app)))
    (when (and flight (herdr-app-ever-connected-p app)
               (not (herdr-app-subscription-in-flight app))
               (not (herdr-app-reconnect-in-flight app))
               (eq (herdr-transport-state transport) 'connected)
               (equal (plist-get flight :connection-generation)
                      (herdr-transport-connection-generation transport))
               (>= (- (float-time) (plist-get flight :observed-at))
                   herdr-app-sync-check-interval))
      ;; Require a separate confirmation after a busy or suspended Emacs.
      (let* ((size (length (herdr-transport-receive-buffer transport)))
             (frames (herdr-transport-frames-consumed transport))
             (previous (plist-get flight :partial-size))
             (crossed (/= frames (plist-get flight :frames)))
             ;; Count transitions involving a partial frame, even when
             ;; consecutive prefixes have identical lengths.  Once exhausted,
             ;; alternating short reads and frame completions cannot keep
             ;; extending this poll.  Complete frames alone buy no time.
             (partial (or (> size 0) (> previous 0)))
             (crossings (if (and crossed partial)
                            (1+ (plist-get flight :crossings))
                          (plist-get flight :crossings)))
             (growing (and (not crossed) (> size previous)))
             (within-limit (<= crossings herdr-app-sync-crossing-limit))
             (progress (or growing (and crossed partial within-limit))))
        (if (or progress
                (and (not (plist-get flight :suspect))
                     ;; Let the last growing frame drain before the reply.
                     (<= crossings (+ herdr-app-sync-crossing-limit
                                      (if (zerop size) 2 1)))))
            (setf (plist-get flight :observed-at) (float-time)
                  (plist-get flight :crossings) crossings
                  (plist-get flight :frames) frames
                  (plist-get flight :partial-size) size
                  (plist-get flight :suspect) (not progress))
          (let ((reason "Sync stalled: machine.list unanswered"))
            (message "Herdr: %s. State is stale, reconnecting" reason)
            (herdr-transport-lost transport reason)
            (herdr-transport-stop transport)))))))

(defun herdr-app-lifecycle-tick (app)
  "Run APP's sole lifecycle tick and return the updated tick count.
Connection retries are due-time based.  A connected Session with a pending
resync uses the same protected subscription entry as explicit connects."
  (when (and app
             (eq app herdr-app--instance)
             (herdr-app-active-p)
             (herdr-app-lifecycle-running-p app)
             (not (herdr-app-disconnect-requested-p app)))
    (condition-case err
        (progn
          (setf (herdr-app-supervisor-tick-count app)
                (1+ (herdr-app-supervisor-tick-count app)))
          (when
              (zerop
               (mod (herdr-app-supervisor-tick-count app) 5))
            (setf (herdr-app-machine-poll-pending-p app) t))
          (herdr-app--check-sync-progress app)
          (when (and (eq 'recovering (herdr-layout-ui-connection-state
                                      (herdr-layout-ui-state (herdr-app-layout app))))
                     (herdr-session-subscribed (herdr-app-session app))
                     (not (herdr-app-subscription-in-flight app))
                     (not (herdr-app-reconnect-in-flight app)))
            (let ((transport (herdr-app-transport app)))
              (herdr-session-check-recovery-read
               (herdr-app-session app)
               (herdr-transport-frames-consumed transport)
               (length (herdr-transport-receive-buffer transport)))))
          (herdr-app--recover-pending-space-creates app)
          (herdr-app--recover-pane-transactions app)
          (cond
           ((and
             (herdr-app-reconnect-pending-p app)
             (not (herdr-app-reconnect-in-flight app))
             (or (not (herdr-app-reconnect-not-before app))
                 (>=
                  (float-time)
                  (herdr-app-reconnect-not-before app))))
            (herdr-app--supervisor-reconnect-attempt app))
           ((and (not (herdr-app-reconnect-pending-p app))
                 (eq (herdr-transport-state (herdr-app-transport app))
                     'connected))
            (herdr-app-subscribe-if-needed app)))
          (when
              (and
               (herdr-app-machine-poll-pending-p app)
               (eq (herdr-transport-state
                    (herdr-app-transport app))
                   'connected))
            (herdr-app--request-machine-list app))
          (herdr-app--evaluate-reattach-candidates app)
          (herdr-app-supervisor-tick-count app))
      (error
       (setf (herdr-app-last-error app) err)
       nil))))

(defun herdr-app-reconnect (app)
  "Reconnect APP's relay and refresh the Session snapshot.

Terminal bridges remain owned by APP and can be reattached explicitly
after this call."
  (herdr-app--ensure-active app)
  (let ((options (herdr-app-connection-options app))
        (transport (herdr-app-transport app)))
    (when (and (herdr-transport-p transport)
               (memq (herdr-transport-state transport)
                     '(connecting connected)))
      (herdr-app-disconnect app))
    (prog1
        (herdr-app-connect
         app
         :hc-path (plist-get options :hc-path)
         :timeout (or (plist-get options :timeout) 15)
         :subscribe-params (plist-get options :subscribe-params))
      (herdr-app--reattach-existing-terminals app))))

(defun herdr-app-terminal-attachment (app terminal-id)
  "Return APP's bridge wiring for TERMINAL-ID, or nil."
  (gethash terminal-id (herdr-app-terminal-attachments app)))

(defun herdr-app-terminal-bridge (app terminal-id)
  "Return APP's canonical bridge record for TERMINAL-ID, or nil."
  (let ((attachment
         (herdr-app-terminal-attachment app terminal-id)))
    (and attachment
         (herdr-app-attachment-bridge attachment))))

(defun herdr-app-terminal-channel (app terminal-id)
  "Return APP's current attach channel for TERMINAL-ID, or nil."
  (let ((attachment
         (herdr-app-terminal-attachment app terminal-id)))
    (and attachment
         (herdr-app-attachment-channel attachment))))

(defconst herdr-app-terminal-tab-key 'herdr-app-terminal
  "Synthetic Tab key used when the App drives the Terminal Host.
The App keeps its own visible-Terminal policy; the Host only needs a
stable Pane/Tab identity for one visible attachment per Terminal.")

(defun herdr-app--terminal-identity (app terminal-id)
  "Return the stable Terminal key for TERMINAL-ID in APP."
  (let ((terminal
         (herdr-session-terminal (herdr-app-session app) terminal-id)))
    (or (and terminal (plist-get terminal :key))
        terminal-id)))

(defun herdr-app--bridge-send-port (app terminal-id _bridge bytes source)
  "Send terminal BYTES from APP TERMINAL-ID with SOURCE."
  (let* ((attachment
          (herdr-app-terminal-attachment app terminal-id))
         (channel (and attachment
                       (herdr-app-attachment-channel attachment)))
         (transport (herdr-app-transport app)))
    (unless channel
      (signal 'herdr-app-terminal-error
              (list "Terminal has no attached channel" terminal-id)))
    (unless (herdr-transport-p transport)
      (signal 'herdr-app-terminal-error
              (list "Terminal has no transport" terminal-id)))
    (pcase source
      ('user
       (herdr-transport-send-frame
        transport channel herdr-transport-frame-data bytes))
      ('automatic
       (if (herdr-app-attachment-automatic-input-p attachment)
           (herdr-transport-send-automatic-input
            transport channel bytes)
         (herdr-transport-send-frame
          transport channel herdr-transport-frame-data bytes))))))

(defun herdr-app--bridge-credit-port (app terminal-id _bridge consumed)
  "Credit APP TERMINAL-ID for CONSUMED bytes."
  (let* ((attachment
          (herdr-app-terminal-attachment app terminal-id))
         (channel (and attachment
                       (herdr-app-attachment-channel attachment))))
    (when channel
      (herdr-transport-send-credit
       (herdr-app-transport app) channel consumed))))

(defun herdr-app--bridge-resize-port
    (app terminal-id _bridge columns rows)
  "Send COLUMNS by ROWS for APP TERMINAL-ID."
  (let* ((attachment
          (herdr-app-terminal-attachment app terminal-id))
         (channel (and attachment
                       (herdr-app-attachment-channel attachment))))
    (unless channel
      (signal 'herdr-app-terminal-error
              (list "Terminal has no attached channel" terminal-id)))
    (herdr-transport-send-resize
     (herdr-app-transport app) channel columns rows)))

(defun herdr-app--terminal-engine-create (app host spec)
  "Create the Engine for SPEC on HOST and configure its display.
This is the `create-engine' port of APP's Terminal Host.  The Engine
keeps the App's outbound diagnostics seam while the Bridge stays owned
by the Host."
  (let* ((terminal-key (plist-get spec :terminal-key))
         (terminal-id (plist-get spec :terminal-id))
         (bridge (herdr-terminal-host-terminal-bridge host terminal-key))
         (adapter (plist-get spec :adapter))
         (host-input-callback (plist-get spec :input-callback))
         (engine
          (herdr-terminal-engine-create
           :id terminal-id
           :columns (plist-get spec :columns)
           :rows (plist-get spec :rows)
           :buffer-name (plist-get spec :buffer-name)
           :adapter adapter
           :resize-request-callback
           (lambda (current columns rows)
             (herdr-app--request-terminal-resize
              app terminal-id current bridge columns rows))
           :input-callback
           (lambda (bytes source)
             (let ((attachment
                    (herdr-app-terminal-attachment app terminal-id)))
               (if (null attachment)
                   (herdr-app--terminal-input-diagnostic
                    app terminal-id 'detached)
                 (let ((bridge-state
                        (herdr-terminal-bridge-state
                         (herdr-app-attachment-bridge attachment))))
                   (when (memq bridge-state '(detached lost ended))
                     (herdr-app--terminal-input-diagnostic
                      app terminal-id bridge-state))
                   (funcall host-input-callback bytes source))))))))
    (unless adapter
      (condition-case err
          (progn
            (require 'herdr-ghostel-compat)
            (require 'herdr-ghostel-display)
            (herdr-ghostel-compat-enable)
            (when-let* ((buffer
                         (herdr-terminal-engine-owned-buffer engine)))
              (herdr-ghostel-display-configure-buffer buffer)))
        (error
         (ignore-errors (herdr-terminal-engine-close engine))
         (signal (car err) (cdr err)))))
    engine))

(defun herdr-app--terminal-host-create (app)
  "Create APP's single Terminal Host with the App's data-plane ports."
  (herdr-terminal-host-create
   :id 'herdr-app-terminal-host
   :session-id (herdr-runtime-session-id (herdr-app-runtime app))
   :create-engine
   (lambda (host spec)
     (herdr-app--terminal-engine-create app host spec))
   :send-port
   (lambda (_host terminal-key bytes source)
     (herdr-app--bridge-send-port
      app (plist-get terminal-key :address) nil bytes source))
   :credit-port
   (lambda (_host terminal-key consumed)
     (herdr-app--bridge-credit-port
      app (plist-get terminal-key :address) nil consumed))
   :resize-port
   (lambda (_host terminal-key columns rows)
     (herdr-app--bridge-resize-port
      app (plist-get terminal-key :address) nil columns rows))
   :cleanup-port
   (lambda (_host terminal-key)
     (herdr-app--terminal-host-cleanup app terminal-key))
   :bridge-lifecycle-port
   (lambda (_host _terminal-key bridge descriptor)
     (herdr-app--bridge-lifecycle-port app bridge descriptor))))

(defun herdr-app--request-terminal-resize
    (app terminal-id engine bridge columns rows)
  "Forward ENGINE's window resize request for APP TERMINAL-ID.
The request travels through the Host resize port, so the Engine keeps
reporting its applied size and the Engine adapter's :resize is never
called.  Return non-nil only after the port accepted COLUMNS and ROWS."
  (let* ((attachment
          (herdr-app-terminal-attachment app terminal-id))
         (current-bridge
          (and attachment
               (herdr-app-attachment-bridge attachment))))
    (when (and attachment
               bridge
               (eq bridge current-bridge)
               (eq engine (herdr-terminal-bridge-engine bridge))
               (eq (herdr-terminal-bridge-state bridge) 'attached))
      (herdr-terminal-host-request-resize
       (herdr-app-terminal-host app)
       (herdr-app-attachment-terminal-key attachment)
       columns rows))))

(defun herdr-app--bridge-lifecycle-port (app bridge descriptor)
  "Route BRIDGE lifecycle DESCRIPTOR through APP's frozen binding."
  (let* ((terminal-id (herdr-terminal-bridge-terminal-id bridge))
         (epoch (herdr-terminal-bridge-attach-epoch bridge))
         (operation
          (plist-get (plist-get descriptor :payload) :operation)))
    (condition-case err
        (herdr-app-dispatch-descriptor
         (herdr-app-runtime app)
         'bridge-lifecycle descriptor epoch terminal-id)
      (herdr-binding-unregistered
       (unless (eq operation 'attach)
         (setf (herdr-app-last-error app) err)))
      (herdr-binding-stale
       ;; A Bridge transition increments its attach epoch before it
       ;; publishes, so detach/lost/restarted/ended descriptors carry the
       ;; next epoch while the binding still scopes the prior incarnation.
       ;; The App applies those transitions directly; recording a stale
       ;; binding error here would replace the real lifecycle reason.
       (ignore err))
      (error
       (setf (herdr-app-last-error app) err)))))

(defun herdr-app--unregister-terminal-channel
    (app _terminal-id attachment)
  "Forget TERMINAL-ID attach channel in APP ATTACHMENT."
  (let ((channel (herdr-app-attachment-channel attachment)))
    (when (and channel
               (herdr-transport-p (herdr-app-transport app)))
      (herdr-transport-unregister-channel
       (herdr-app-transport app) channel))
    (setf (herdr-app-attachment-channel attachment) nil)))

(defun herdr-app--terminal-host-cleanup (app terminal-key)
  "Release APP resources owned by the ended Terminal TERMINAL-KEY."
  (let* ((attachment
          (herdr-app--attachment-for-terminal-key app terminal-key))
         (terminal-id
          (or (and attachment
                   (herdr-app-attachment-terminal-id attachment))
              (plist-get terminal-key :address))))
    (when attachment
      (herdr-app--unregister-terminal-channel app terminal-id attachment))
    (herdr-app-unbind-binding
     (herdr-app-runtime app) 'bridge-lifecycle terminal-id)))

(defun herdr-app--ensure-attachment
    (app terminal-id terminal-key connection-generation
         columns rows buffer-name adapter)
  "Return or create APP's terminal attachment for TERMINAL-ID.
The Bridge and Engine are created once by APP's Terminal Host; COLUMNS,
ROWS, BUFFER-NAME and ADAPTER are the construction facts for a new view.
Every call refreshes the Host's connection generation."
  (let* ((host (herdr-app-terminal-host app))
         (view
          (herdr-terminal-host-register-view
           host terminal-key
           :terminal-id terminal-id
           :session-id (herdr-runtime-session-id
                        (herdr-app-runtime app))
           :connection-generation connection-generation
           :buffer-name buffer-name
           :columns (or columns 80)
           :rows (or rows 24)
           :adapter adapter
           :strict-buffer nil))
         (existing
          (herdr-app-terminal-attachment app terminal-id)))
    (or existing
        (let ((attachment
               (herdr-app--attachment-make
                :terminal-id terminal-id
                :terminal-key terminal-key
                :bridge (plist-get view :bridge)
                :epoch (plist-get view :attach-epoch)
                :connection-generation connection-generation)))
          (puthash terminal-id attachment
                   (herdr-app-terminal-attachments app))
          attachment))))

(defun herdr-app--hello-feature-p (transport feature)
  "Return non-nil when Core HELLO on TRANSPORT advertises FEATURE."
  (let* ((hello (herdr-transport-hello transport))
         (features
          (and hello
               (herdr-transport-json-get hello "features"))))
    (and features (member feature (append features nil)))))

(defun herdr-app--terminal-display ()
  "Return deterministic display facts used by the M1 terminal attachment."
  '(("fg" . "#e5e5e5")
    ("bg" . "#111111")
    ("cursor" . "#ffffff")
    ("cell" . [10 20])))

(defun herdr-app--terminal-attach-params
    (terminal-id columns rows resumed history resize-notifications)
  "Return `terminal.attach' params for TERMINAL-ID."
  `(("terminal" . ,terminal-id)
    ("cols" . ,columns)
    ("rows" . ,rows)
    ("display" . ,(herdr-app--terminal-display))
    ("history" . ,(or history 0))
    ("resumed" . ,(if resumed t :false))
    ,@(when resize-notifications
        '(("resize_notifications" . t)))))

(defun herdr-app--terminal-input-diagnostic (app terminal-id bridge-state)
  "Record and signal dropped Terminal input for TERMINAL-ID.
BRIDGE-STATE is the detached/lost/ended Bridge state that made the input
undeliverable.  The diagnostic is explicit so a key press cannot silently
look successful after the Terminal view lost its channel."
  (let* ((reason
          (format "Terminal input dropped for %s: bridge is %s"
                  terminal-id (or bridge-state 'missing)))
         (error (list 'herdr-app-terminal-error reason)))
    (setf (herdr-app-last-error app) error)
    (message "Herdr: %s" reason)
    (signal 'herdr-app-terminal-error (list reason))))
(defun herdr-app--core-close-fate (payload)
  "Classify attach CLOSE PAYLOAD as detached, lost or ended."
  (if (or (null payload) (string-empty-p payload))
      'detached
    (let* ((text
            (if (multibyte-string-p payload)
                payload
              (decode-coding-string payload 'utf-8)))
           (reason-object
            (condition-case nil
                (json-parse-string
                 text :object-type 'alist
                 :null-object :null :false-object :false)
              (error nil)))
           (reason
            (and reason-object
                 (herdr-transport-json-get reason-object "reason"))))
      (if (member reason
                  '("signaled" "holder_lost" "stopped_by_restart"
                    "size_control_lost"))
          'lost
        'ended))))

(defun herdr-app--core-close-reason (payload)
  "Return the reason from attach CLOSE PAYLOAD."
  (or (and (stringp payload) (not (string-empty-p payload))
           (let ((text
                  (if (multibyte-string-p payload)
                      payload
                    (decode-coding-string payload 'utf-8))))
             (condition-case nil
                 (herdr-transport-json-get
                  (json-parse-string
                   text :object-type 'alist
                   :null-object :null :false-object :false)
                  "reason")
               (error payload))))
      payload))

(defun herdr-app--parse-frame-size (payload)
  "Decode a 4-byte RESIZE PAYLOAD as (COLUMNS . ROWS), or nil."
  (when (and (stringp payload) (= (length payload) 4))
    (cons
     (logior (aref payload 0) (ash (aref payload 1) 8))
     (logior (aref payload 2) (ash (aref payload 3) 8)))))

(defun herdr-app--finish-terminal-channel (app terminal-id attachment)
  "Release APP TERMINAL-ID attach wiring held by ATTACHMENT."
  (herdr-app--unregister-terminal-channel app terminal-id attachment)
  (herdr-app-unbind-binding
   (herdr-app-runtime app) 'bridge-lifecycle terminal-id))

(defun herdr-app--terminal-frame (app attachment frame)
  "Consume one terminal attach FRAME for APP ATTACHMENT."
  (when (and (herdr-app-active-p)
             (eq (plist-get frame :connection-generation)
                 (herdr-app-attachment-connection-generation attachment)))
    (let* ((terminal-id
            (herdr-app-attachment-terminal-id attachment))
           (terminal-key
            (herdr-app-attachment-terminal-key attachment))
           (host (herdr-app-terminal-host app))
           (bridge (herdr-app-attachment-bridge attachment))
           (engine (herdr-terminal-bridge-engine bridge))
           (epoch (herdr-app-attachment-epoch attachment))
           (kind (plist-get frame :kind-name))
           (payload (plist-get frame :payload)))
      (pcase kind
        ('data
         (herdr-terminal-host-feed host terminal-key payload epoch))
        ('resize
         (when (and engine
                    (herdr-app-attachment-resize-notifications-p
                     attachment))
           (let ((size (herdr-app--parse-frame-size payload)))
             (when size
               (herdr-terminal-engine-resize
                engine (car size) (cdr size))))))
        ('lost
         (herdr-terminal-host-lost
          host terminal-key epoch (plist-get frame :reason))
         (herdr-app--finish-terminal-channel
          app terminal-id attachment)
         (herdr-app--queue-reattach-candidate
          app terminal-id 'terminal-lost
          (list :connection-generation
                (herdr-session-connection-generation
                 (herdr-app-session app))
                :subscription-epoch
                (herdr-session-subscription-epoch
                 (herdr-app-session app)))))
        ('close
         (let ((fate (herdr-app--core-close-fate payload)))
           (pcase fate
             ('lost
              (herdr-terminal-host-lost
               host terminal-key epoch (herdr-app--core-close-reason payload))
             (herdr-app--queue-reattach-candidate
              app terminal-id 'terminal-lost
              (list :connection-generation
                    (herdr-session-connection-generation
                     (herdr-app-session app))
                    :subscription-epoch
                    (herdr-session-subscription-epoch
                     (herdr-app-session app)))))
             ('ended
              (herdr-terminal-host-ended
               host terminal-key epoch (herdr-app--core-close-reason payload))
             (herdr-app--queue-reattach-candidate
              app terminal-id 'terminal-ended))
             ('detached
              (when (memq (herdr-terminal-bridge-state bridge)
                          '(attaching attached))
                (herdr-terminal-host-detach-terminal
                 host terminal-key epoch))
             (herdr-app--queue-reattach-candidate
              app terminal-id 'terminal-detached)))
           (herdr-app--finish-terminal-channel
            app terminal-id attachment)))))))

(defun herdr-app--batch-visible-terminal-keys (batch)
  "Return terminal keys visibly mounted by Layout BATCH.
`:visible-terminal-keys' is display state and is intentionally separate
from attach/reattach/resize `:requests'.  Older batches without the field
fall back to request keys."
  (if (plist-member batch :visible-terminal-keys)
      (append (plist-get batch :visible-terminal-keys) nil)
    (mapcar (lambda (request) (plist-get request :terminal-key))
            (plist-get batch :requests))))

(defun herdr-app--pane-host-terminal-visible-p
    (batch terminal-key)
  "Return non-nil when BATCH's visible Terminal keys contain TERMINAL-KEY."
  (cl-find-if
   (lambda (key) (equal terminal-key key))
   (herdr-app--batch-visible-terminal-keys batch)))

(defun herdr-app--visible-terminal-dimensions (app terminal)
  "Return (COLUMNS . ROWS) for visible TERMINAL in APP.
Prefer the retained Engine view size, then the Terminal facts."
  (let* ((terminal-id (plist-get terminal :address))
         (attachment
          (and terminal-id
               (herdr-app-terminal-attachment app terminal-id)))
         (bridge (and attachment
                      (herdr-app-attachment-bridge attachment)))
         (engine (and bridge
                      (herdr-terminal-bridge-engine bridge)))
         (columns (and engine
                       (herdr-terminal-engine-columns engine)))
         (rows (and engine
                    (herdr-terminal-engine-rows engine)))
         (fact-columns (plist-get terminal :cols))
         (fact-rows (plist-get terminal :rows)))
    (cons
     (cond
      ((and (integerp columns) (> columns 0)) columns)
      ((and (integerp fact-columns) (> fact-columns 0))
       fact-columns)
      (t 80))
     (cond
      ((and (integerp rows) (> rows 0)) rows)
      ((and (integerp fact-rows) (> fact-rows 0)) fact-rows)
      (t 24)))))

(defun herdr-app--reattach-visible-terminal
    (app terminal-key terminal attach-requested)
  "Attach visible TERMINAL for TERMINAL-KEY in APP once per reconcile.
ATTACH-REQUESTED is the round's set of Terminal keys whose attach was
already attempted.  Attached, attaching and ended Bridges are skipped."
  (let* ((terminal-id (plist-get terminal :address))
         (attachment
          (and terminal-id
               (herdr-app-terminal-attachment app terminal-id)))
         (bridge (and attachment
                      (herdr-app-attachment-bridge attachment)))
         (bridge-state (and bridge
                            (herdr-terminal-bridge-state bridge))))
    (when (and terminal-id
               (eq (plist-get terminal :state) 'live)
               (not (gethash terminal-key attach-requested))
               (or (null bridge-state)
                   (memq bridge-state
                         '(unattached detached lost))))
      (puthash terminal-key t attach-requested)
      (let ((dimensions
             (herdr-app--visible-terminal-dimensions app terminal)))
        (condition-case err
            (herdr-app-attach-terminal
             app terminal-id
             :columns (car dimensions)
             :rows (cdr dimensions)
             :resumed (not (null bridge-state))
             :buffer-name
             (format " *Herdr Terminal %s*" terminal-id))
          (error
           (setf (herdr-app-last-error app) err)))))))

(defun herdr-app--sync-visible-pane-host-terminals (app batches)
  "Reconcile visible Terminals for APP with Layout BATCHES.
A reconcile can trigger a Bridge lifecycle dispatch whose Layout effect
asks for another Pane Host reconcile on the same stack.  That nested
request is a reaction to the reconcile in progress, not new visibility
input, so it must not detach Panes the outer round is still converging.
It returns the currently attached visible count and leaves the final
state to the outer round."
  (herdr-app--ensure-active app)
  (if (herdr-app-pane-host-sync-in-flight app)
      (hash-table-count
       (herdr-app-pane-host-visible-terminal-keys app))
    (setf (herdr-app-pane-host-sync-in-flight app) t)
    (unwind-protect
        (herdr-app--sync-visible-pane-host-terminals-1 app batches)
      (setf (herdr-app-pane-host-sync-in-flight app) nil))))

(defun herdr-app--sync-visible-pane-host-terminals-1 (app batches)
  "Attach, resize or detach Terminals requested by Layout BATCHES.
Visible Terminal keys decide detach; requests only drive attach and resize.
An attached Terminal on a still-visible active Tab is therefore never
detached just because the current batch has no requests.  A visible
Terminal whose Bridge is detached, lost or unattached is reattached once
per reconcile round."
  (herdr-app--ensure-active app)
  (let ((visible (make-hash-table :test #'equal))
        (attach-requested (make-hash-table :test #'equal))
        (session (herdr-app-session app)))
    (dolist (batch batches)
      (dolist (terminal-key
               (herdr-app--batch-visible-terminal-keys batch))
        (when (listp terminal-key)
          (puthash terminal-key
                   (copy-tree terminal-key t)
                   visible)))
      (dolist (request (plist-get batch :requests))
        (let* ((terminal-key (plist-get request :terminal-key))
               (terminal
                (and (listp terminal-key)
                     (herdr-session-terminal-by-key
                      session terminal-key)))
               (terminal-id
                (and terminal (plist-get terminal :address)))
               (attachment
                (and terminal-id
                     (herdr-app-terminal-attachment
                      app terminal-id)))
               (bridge
                (and attachment
                     (herdr-app-attachment-bridge attachment)))
               (bridge-state
                (and bridge
                     (herdr-terminal-bridge-state bridge))))
          (when (and terminal-key
                     terminal
                     (eq (plist-get terminal :state) 'live)
                     terminal-id)
            (condition-case err
                (if (not (plist-member request :binding-status))
                    ;; A resize request carries geometry but no attach
                    ;; intent.  It never attaches a Terminal by itself.
                    (when (eq bridge-state 'attached)
                      (herdr-app-resize-terminal
                       app terminal-id
                       (plist-get request :columns)
                       (plist-get request :rows)))
                  (when (eq (plist-get request :binding-status) 'bound)
                    (cond
                     ((eq bridge-state 'attached)
                      (herdr-app-resize-terminal
                       app terminal-id
                       (plist-get request :columns)
                       (plist-get request :rows)))
                     ((eq bridge-state 'attaching) nil)
                     ((or (null bridge-state)
                          (memq bridge-state
                                '(unattached detached lost)))
                      (unless (gethash terminal-key attach-requested)
                        (puthash terminal-key t attach-requested)
                        (herdr-app-attach-terminal
                         app terminal-id
                         :columns (plist-get request :columns)
                         :rows (plist-get request :rows)
                         :resumed (not (null bridge-state))
                         :buffer-name
                         (format " *Herdr Terminal %s*"
                                 (or (plist-get request :terminal-address)
                                     terminal-id)))))
                     (t nil))))
              (error
               (setf (herdr-app-last-error app) err)))))))
    ;; The request pass covers newly mounted placeholders.  A Terminal that
    ;; becomes visible again may still have its Engine and Ghostel buffer
    ;; from before the detach, so converge those Bridges here.  Only the
    ;; current visible set is inspected and each Terminal is attempted once.
    (maphash
     (lambda (terminal-key _present)
       (let ((terminal
              (herdr-session-terminal-by-key session terminal-key)))
         (when terminal
           (herdr-app--reattach-visible-terminal
            app terminal-key terminal attach-requested))))
     visible)
    (let (detach)
      (maphash
       (lambda (terminal-key _present)
         (unless (gethash terminal-key visible)
           (push (copy-tree terminal-key t) detach)))
       (herdr-app-pane-host-visible-terminal-keys app))
      (dolist (terminal-key detach)
        (let* ((terminal
                (herdr-session-terminal-by-key
                 session terminal-key))
               (terminal-id
                (and terminal (plist-get terminal :address)))
               (attachment
                (and terminal-id
                     (herdr-app-terminal-attachment
                      app terminal-id)))
               (bridge
                (and attachment
                     (herdr-app-attachment-bridge attachment))))
          (when (and bridge
                     (memq (herdr-terminal-bridge-state bridge)
                           '(attaching attached)))
            (condition-case err
                (herdr-app-detach-terminal app terminal-id)
              (error
               (setf (herdr-app-last-error app) err)))))))
    (setf (herdr-app-pane-host-visible-terminal-keys app) visible)
    (hash-table-count visible)))

(cl-defun herdr-app-attach-terminal
    (app terminal-id
     &key (columns 80) (rows 24) (resumed nil) history
          buffer-name engine-adapter)
  "Attach APP to TERMINAL-ID through Transport, Bridge and Terminal Engine.

This is the composition-root edge for `terminal.attach'.  The Bridge and
Engine are assembled by APP's Terminal Host; the App answers only whether
this Terminal should be visible now.  ENGINE-ADAPTER is a test seam;
production uses the loaded Ghostel API."
  (herdr-app--ensure-active app)
  (unless (and (integerp columns) (> columns 0)
               (integerp rows) (> rows 0))
    (signal 'herdr-app-terminal-error
            (list "Terminal dimensions must be positive" columns rows)))
  (let* ((transport (herdr-app-transport app))
         (session (herdr-app-session app))
         (terminal (herdr-session-terminal session terminal-id))
         (host (herdr-app-terminal-host app)))
    (unless terminal
      (signal 'herdr-app-terminal-error
              (list "Terminal is absent from the Session registry"
                    terminal-id)))
    (let* ((terminal-key (plist-get terminal :key))
           (existing
            (herdr-app-terminal-attachment app terminal-id))
           (existing-state
            (and existing
                 (herdr-terminal-bridge-state
                  (herdr-app-attachment-bridge existing)))))
      (cond
       ((eq existing-state 'attached)
        existing)
       ((eq existing-state 'attaching)
        (signal 'herdr-app-terminal-error
                (list "Terminal attach is already in progress"
                      terminal-id)))
       ((eq existing-state 'ended)
        (signal 'herdr-app-terminal-error
                (list "Terminal has ended" terminal-id))))
      (herdr-session-reserve-attach session terminal-id)
      (let* ((connection-generation
              (herdr-transport-connection-generation transport))
             (attachment
              (herdr-app--ensure-attachment
               app terminal-id terminal-key connection-generation
               columns rows buffer-name engine-adapter))
             (view
              (herdr-terminal-host-reattach
               host terminal-key
               :pane-key terminal-key
               :tab-key herdr-app-terminal-tab-key
               :columns columns
               :rows rows))
             (epoch (and (listp view) (plist-get view :attach-epoch)))
             (state (and (listp view) (plist-get view :state))))
        (unless (eq state 'attaching)
          (signal 'herdr-app-terminal-error
                  (list "Terminal attach could not start"
                        terminal-id state)))
        (setf (herdr-app-attachment-epoch attachment) epoch
              (herdr-app-attachment-connection-generation attachment)
              connection-generation
              (herdr-app-attachment-resumed attachment) resumed)
        (herdr-app-unbind-binding
         (herdr-app-runtime app) 'bridge-lifecycle terminal-id)
        (herdr-app-install-binding
         (herdr-app-runtime app) 'bridge-lifecycle epoch terminal-id)
        (condition-case err
            (let (result channel)
              (setq result
                    (herdr-transport-call
                     transport "terminal.attach"
                     (herdr-app--terminal-attach-params
                      terminal-id columns rows resumed history
                      (herdr-app--hello-feature-p
                       transport "resize_notifications"))
                     15))
              (setq channel
                    (herdr-transport-json-get result "channel"))
              (unless (and (integerp channel) (> channel 0))
                (signal 'herdr-app-terminal-error
                        (list "terminal.attach returned no channel"
                              result)))
              (setf (herdr-app-attachment-channel attachment) channel
                    (herdr-app-attachment-automatic-input-p attachment)
                    (and (herdr-app--hello-feature-p
                          transport "automatic_input")
                         (eq (herdr-transport-json-get
                              result "automatic_input")
                             t))
                    (herdr-app-attachment-resize-notifications-p
                     attachment)
                    (and (herdr-app--hello-feature-p
                          transport "resize_notifications")
                         (eq (herdr-transport-json-get
                              result "resize_notifications")
                             t)))
              (herdr-terminal-host-attached host terminal-key epoch)
              (let ((buffer
                     (herdr-terminal-engine-owned-buffer
                      (herdr-terminal-host-terminal-engine
                       host terminal-key))))
                (when (buffer-live-p buffer)
                  (herdr-layout-bind-terminal-buffer
                   (herdr-app-layout app) terminal-id buffer)))
              (herdr-transport-register-channel
               transport channel
               (lambda (_current frame)
                 (herdr-app--terminal-frame
                  app attachment frame))
               t)
              attachment)
          (error
           (setf (herdr-app-last-error app) err)
           (condition-case nil
               (herdr-terminal-host-attach-failed
                host terminal-key epoch (error-message-string err))
             (error nil))
           (herdr-app--finish-terminal-channel
            app terminal-id attachment)
           (signal (car err) (cdr err))))))))

(defun herdr-app-send-terminal-input
    (app terminal-id bytes &optional source)
  "Send BYTES through APP's TERMINAL-ID bridge with SOURCE."
  (herdr-app--ensure-active app)
  (let ((attachment
         (herdr-app-terminal-attachment app terminal-id)))
    (unless attachment
      (signal 'herdr-app-terminal-error
              (list "Unknown terminal attachment" terminal-id)))
    (herdr-terminal-host-send
     (herdr-app-terminal-host app)
     (herdr-app-attachment-terminal-key attachment)
     bytes source)))

(defun herdr-app-resize-terminal (app terminal-id columns rows)
  "Resize APP's TERMINAL-ID to COLUMNS by ROWS."
  (herdr-app--ensure-active app)
  (let ((attachment
         (herdr-app-terminal-attachment app terminal-id)))
    (unless attachment
      (signal 'herdr-app-terminal-error
              (list "Unknown terminal attachment" terminal-id)))
    (herdr-terminal-host-resize
     (herdr-app-terminal-host app)
     (herdr-app-attachment-terminal-key attachment)
     columns rows)))

(defun herdr-app-detach-terminal (app terminal-id)
  "Detach APP's TERMINAL-ID view while preserving the Core terminal."
  (herdr-app--ensure-active app)
  (let ((attachment
         (herdr-app-terminal-attachment app terminal-id)))
    (unless attachment
      (signal 'herdr-app-terminal-error
              (list "Unknown terminal attachment" terminal-id)))
    (let ((terminal-key (herdr-app-attachment-terminal-key attachment))
          (channel (herdr-app-attachment-channel attachment)))
      ;; The Host detaches at its current attach epoch: the App is acting on
      ;; the visible Terminal, not on a captured asynchronous result.
      (herdr-terminal-host-detach-terminal
       (herdr-app-terminal-host app) terminal-key)
      (when channel
        (herdr-transport-close-channel
         (herdr-app-transport app) channel))
      (setf (herdr-app-attachment-channel attachment) nil)
      (herdr-app-unbind-binding
       (herdr-app-runtime app) 'bridge-lifecycle terminal-id))
    (remhash
     (herdr-app-attachment-terminal-key attachment)
     (herdr-app-reattach-candidates app))
    attachment))

(defun herdr-app-reattach-terminal
    (app terminal-id &rest arguments)
  "Reattach APP to TERMINAL-ID, forwarding keyword ARGUMENTS."
  (apply #'herdr-app-attach-terminal
         app terminal-id :resumed t arguments))

(defun herdr-app-close-terminal (app terminal-id &optional reason)
  "Close APP's TERMINAL-ID bridge after Core confirms termination."
  (herdr-app--ensure-active app)
  (let ((attachment
         (herdr-app-terminal-attachment app terminal-id)))
    (unless attachment
      (signal 'herdr-app-terminal-error
              (list "Unknown terminal attachment" terminal-id)))
    (when (featurep 'herdr-ghostel-display)
      (let* ((bridge (herdr-app-attachment-bridge attachment))
             (engine (herdr-terminal-bridge-engine bridge))
             (buffer (and engine
                          (herdr-terminal-engine-owned-buffer engine))))
        (when (buffer-live-p buffer)
          (herdr-ghostel-display-unconfigure-buffer buffer))))
    (herdr-terminal-host-ended
     (herdr-app-terminal-host app)
     (herdr-app-attachment-terminal-key attachment)
     nil
     (or reason "finished"))
    (remhash
     (herdr-app-attachment-terminal-key attachment)
     (herdr-app-reattach-candidates app))
    attachment))

(defun herdr-app--reattach-existing-terminals (app)
  "Submit APP's lost live terminal views as reconnect reattach candidates.
Candidates are decided only by the lifecycle supervisor tick."
  (herdr-app--queue-lost-reattach-candidates
   app 'local-reconnect))

(defun herdr-app--handle-terminal-session-event (app data &optional context)
  "Reconcile APP terminal attachments for Session event DATA."
  (let* ((transition (plist-get data :transition))
         (kind (plist-get transition :kind))
         (terminal-id
          (or (plist-get transition :terminal)
              (plist-get data :terminal)))
         (attachment
          (and terminal-id
               (herdr-app-terminal-attachment app terminal-id)))
         (terminal-key
          (and attachment
               (herdr-app-attachment-terminal-key attachment)))
         (host (herdr-app-terminal-host app))
         (bridge (and attachment
                      (herdr-app-attachment-bridge attachment))))
    (when bridge
      (pcase kind
        ('restarted
         (when (memq (herdr-terminal-bridge-state bridge)
                     '(attaching attached lost))
           (herdr-terminal-host-restarted
            host terminal-key
            (herdr-app-attachment-epoch attachment)
            "Core terminal restarted"))
         (herdr-app--finish-terminal-channel
          app terminal-id attachment)
         (herdr-app--queue-reattach-candidate
          app terminal-id 'terminal-restarted context))
        ('lost
         (when (memq (herdr-terminal-bridge-state bridge)
                     '(attaching attached))
           (herdr-terminal-host-lost
            host terminal-key
            (herdr-app-attachment-epoch attachment)
            "Core terminal lost"))
         (herdr-app--finish-terminal-channel
          app terminal-id attachment)
         (herdr-app--queue-reattach-candidate
          app terminal-id 'terminal-lost context))
        ((or 'finished 'removed)
         (unless (eq (herdr-terminal-bridge-state bridge) 'ended)
           (herdr-terminal-host-ended
            host terminal-key
            (herdr-app-attachment-epoch attachment)
            (symbol-name kind)))
         (herdr-app--queue-reattach-candidate
          app terminal-id kind context)
         (herdr-app--finish-terminal-channel
          app terminal-id attachment))))))

(defun herdr-app--document-request-port (app session request)
  "Send a typed document REQUEST from SESSION through APP's Transport.
Return the asynchronous Transport request record.  This is the only
composition-root edge that performs document I/O."
  (when (and app
             (eq app herdr-app--instance)
             (eq session (herdr-app-session app)))
    (let ((transport (herdr-app-transport app)))
      (unless (and (herdr-transport-p transport)
                   (eq (herdr-transport-state transport) 'connected))
        (signal 'herdr-app-connection-error
                (list "Document request requires a connected Transport")))
      (herdr-transport-request-async
       transport
       (plist-get request :method)
       (plist-get request :params)))))

(defun herdr-app--session-resync-port (app session request)
  "Request SESSION resubscribe through APP after REQUEST.
The port rejects stale connection/subscription contexts and converges on
the App's protected subscription entry without creating a timer."
  (when (and app
             (eq app herdr-app--instance)
             (eq session (herdr-app-session app)))
    (let ((transport (herdr-app-transport app))
          (generation
           (plist-get request :connection-generation))
          (epoch
           (plist-get request :subscription-epoch)))
      (when
          (herdr-session-context-valid-p
           session
           :connection-generation generation
           :subscription-epoch epoch)
        (unless (and (herdr-transport-p transport)
                     (eq (herdr-transport-state transport)
                         'connected))
          (signal 'herdr-app-connection-error
                  (list "Resync requires a connected Transport")))
        (herdr-app-subscribe-if-needed app :force t)))))

(defun herdr-app--session-data-with-pane-projection
    (session data &optional notification-type)
  "Return Session DATA enriched with the pure Pane projection.
Layout consumes the result as read-only projection data and never parses the
shared document itself."
  (if (not (listp data))
      data
    (let ((copy (copy-tree data t)))
      (plist-put
       copy :pane-projection
       (if (eq notification-type 'session-projection)
           (herdr-session-pane-projection-build
            (plist-get copy :documents)
            (plist-get copy :terminals)
            (plist-get copy :agents))
         (and (memq notification-type
                    '(session-document-loaded
                      session-document-state))
              (herdr-session-pane-projection session)))))))

(defun herdr-app--session-notification-port (app session descriptor)
  "Submit Session DESCRIPTOR from SESSION through APP's frozen binding."
  (when (and app
             (eq app herdr-app--instance)
             (eq session (herdr-app-session app)))
    (let* ((payload (plist-get descriptor :payload))
           (notification-type
            (plist-get payload :notification-type))
           (data
            (herdr-app--session-data-with-pane-projection
             session
             (plist-get payload :data)
             notification-type)))
      (setq descriptor
            (plist-put
             (copy-tree descriptor t)
             :payload
             (plist-put
              (copy-tree payload t)
              :data data)))
      (setf (herdr-app-last-notification app) descriptor
            (herdr-app-notification-count app)
            (1+ (herdr-app-notification-count app)))
      (when (eq notification-type 'session-terminal-transition)
        (herdr-app--handle-terminal-session-event
         app data (plist-get descriptor :context))
        ;; The callback applies Terminal state now.  The machine check is only
        ;; an asynchronous follow-up so it cannot delay this notification.
        (setf (herdr-app-machine-poll-pending-p app) t)
        (herdr-app--request-machine-list app))
      (condition-case err
          (herdr-app-dispatch-descriptor
           (herdr-app-runtime app)
           'session-notification descriptor 1
           (herdr-layout-id (herdr-app-layout app)))
        (error
         (setf (herdr-app-last-error app) err)))
      (when (and (eq notification-type 'session-document-state)
                 (null (plist-get data :machine))
                 (equal (plist-get data :name) herdr-session-document-name)
                 (not (plist-get data :loading))
                 (memq (plist-get data :status) '(error unavailable))
                 (eq 'recovering (herdr-layout-ui-connection-state
                                  (herdr-layout-ui-state (herdr-app-layout app))))
                 (apply #'herdr-session-context-valid-p session
                        (plist-get descriptor :context)))
        (let ((reason (plist-get data :error)))
          (setf (herdr-app-last-reconnect-error app) reason)
          (message "Herdr: state stale, doc.get failed: %s" reason)))
      (when (eq notification-type 'session-document-loaded)
        (condition-case err
            (herdr-app--resolve-pending-tab-selects app data)
          (setf (herdr-app-last-error app) err)))
      ;; Layout has committed this notification before the App advances a
      ;; Pane transaction, so a successful split can focus its new Window.
      ;; Failed reads leave the outcome of an outstanding CAS unknown.
      (when (or (eq notification-type 'session-document-loaded)
                (and (eq notification-type 'session-document-state)
                     (or (not (eq (plist-get data :status) 'error))
                         (plist-get data :from-write))))
        (condition-case err
            (herdr-app--observe-pane-transaction
             app notification-type data)
          (error
           (setf (herdr-app-last-error app) err)))
        (condition-case err
            (herdr-app--observe-pane-layout-write
             app notification-type data)
          (error
           (setf (herdr-app-last-error app) err))))
      (when (eq notification-type 'session-terminal-transition)
        (condition-case err
            (herdr-app--handle-pane-terminal-finished app data)
          (error
           (setf (herdr-app-last-error app) err))))
      nil)))

(defun herdr-app-unbind-binding
    (runtime binding-id &optional scope-id)
  "Remove active BINDING-ID, optionally restricted to SCOPE-ID.

Return the number of removed bindings."
  (let* ((before (length (herdr-runtime-bindings runtime)))
         (kept
          (cl-remove-if
           (lambda (binding)
             (and (eq (plist-get binding :id) binding-id)
                  (or (null scope-id)
                      (equal (plist-get binding :scope-id) scope-id))))
           (herdr-runtime-bindings runtime))))
    (setf (herdr-runtime-bindings runtime) kept)
    (- before (length kept))))

(defun herdr-app-unbind-lifecycle (runtime lifecycle scope-id)
  "Remove every binding owned by LIFECYCLE and SCOPE-ID.

Return the number of removed bindings."
  (let* ((before (length (herdr-runtime-bindings runtime)))
         (kept
          (cl-remove-if
           (lambda (binding)
             (and (eq (plist-get binding :lifecycle) lifecycle)
                  (equal (plist-get binding :scope-id) scope-id)))
           (herdr-runtime-bindings runtime))))
    (setf (herdr-runtime-bindings runtime) kept)
    (- before (length kept))))

(defun herdr-app-active-p ()
  "Return non-nil when the single Herdr application is active."
  (and herdr-app--instance
       (herdr-runtime-active-p
        (herdr-app-runtime herdr-app--instance))))

(defun herdr-app-start (&optional session-id layout-id)
  "Start the one Herdr application.

SESSION-ID defaults to `herdr-session-1'; LAYOUT-ID defaults to
`herdr-layout-1'.  Repeating start with a live application signals
`herdr-app-already-initialized'."
  (when (herdr-app-active-p)
    (signal 'herdr-app-already-initialized nil))
  (let* ((session-id (or session-id 'herdr-session-1))
         (layout-id (or layout-id 'herdr-layout-1))
         (runtime (herdr-runtime-initialize session-id))
         (transport (herdr-transport-create 'herdr-app-transport))
         session
         layout
         app)
    (condition-case err
        (progn
          (setq session (herdr-session-create session-id)
                layout (herdr-layout-create layout-id)
                app (herdr-app--make :runtime runtime
                                     :session session
                                     :layout layout
                                     :transport transport
                                     :terminal-attachments
                                     (make-hash-table :test #'equal)
                                     :pane-host-visible-terminal-keys
                                     (make-hash-table :test #'equal)
                                     :pane-host-sync-in-flight nil
                                     :pane-layout-write nil
                                     :notification-count 0
                                     :last-notification nil
                                     :connection-options nil
                                     :last-error nil
                                     :lifecycle-timer nil
                                     :lifecycle-running-p nil
                                     :lifecycle-generation 0
                                     :supervisor-tick-count 0
                                     :subscription-in-flight nil
                                     :reconnect-in-flight nil
                                     :reconnect-pending-p nil
                                     :reconnect-not-before nil
                                     :reconnect-failures 0
                                     :machine-list-in-flight nil
                                     :machine-poll-pending-p nil
                                     :reattach-candidates
                                     (make-hash-table :test #'equal)
                                     :reattach-in-flight
                                     (make-hash-table :test #'equal)
                                     :pane-transactions nil
                                     :pane-transaction-active nil
                                     :pending-tab-selects nil
                                     :disconnect-requested-p nil
                                     :ever-connected-p nil
                                     :last-reconnect-error nil)
                herdr-app--instance app)
          (setf (herdr-app-terminal-host app)
                (herdr-app--terminal-host-create app))
          (herdr-session-register-app-document
           session
           (herdr-session-app-document-create
            :name herdr-session-document-name))
          (herdr-session-set-notification-port
           session
           (lambda (current-session descriptor)
             (herdr-app--session-notification-port
              app current-session descriptor)))
          (herdr-session-set-document-request-port
           session
           (lambda (current-session request)
             (herdr-app--document-request-port
              app current-session request)))
          (herdr-session-set-resync-port
           session
           (lambda (current-session request)
             (herdr-app--session-resync-port
              app current-session request)))
          (herdr-app--configure-transport-callbacks app)
          (herdr-runtime-register-state-committer
           runtime 'session
           (lambda (state)
             (setf (herdr-session-state session) state)))
          (herdr-runtime-register-state-committer
           runtime 'layout
           (lambda (state)
             ;; Nested notifications can be queued.  Report recovery only
             ;; once Layout actually commits the authoritative document.
             (let ((previous (herdr-layout-ui-connection-state
                              (herdr-layout-ui-state layout))))
               (setf (herdr-layout-state layout) state)
               (when (and (eq previous 'recovering)
                          (eq (herdr-layout-ui-connection-state state) 'ready))
                 (setf (herdr-app-last-reconnect-error app) nil)
                 (message "Herdr reconnected generation %s"
                          (herdr-layout-ui-connection-generation state))))))
          (herdr-layout-install-runtime-effects runtime layout)
          (herdr-layout-set-event-port
           layout
           (lambda (type payload context)
             (herdr-app--layout-event-port
              app type payload context)))
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (herdr-app--space-transaction-port
              app operation payload)))
          (herdr-layout-set-pane-host-request-port
           layout
           (lambda (_layout batches)
             (herdr-app--sync-visible-pane-host-terminals
              app batches)))
          (herdr-app--install-command-effects runtime app)
          (dolist (entry
                   '((transport/message . herdr-session-dispatch)
                     (transport/closed . herdr-session-dispatch)
                     (transport/error . herdr-session-dispatch)
                     (session/notification . herdr-layout-dispatch)
                     (bridge/lifecycle . herdr-session-dispatch)
                     (layout/focus . herdr-layout-dispatch)
                     (layout/interaction-intent . herdr-layout-dispatch)
                     (layout/file-notify . herdr-layout-dispatch)
                     (layout/space-intent . herdr-layout-dispatch)))
            (let* ((event-type (car entry))
                   (callback (cdr entry))
                   (owner
                    (if (memq event-type
                              '(transport/message transport/closed
                                transport/error bridge/lifecycle))
                        'session
                      'layout))
                   (target (if (eq owner 'session) session layout)))
              (herdr-runtime-register-dispatch
               runtime event-type owner
               (lambda (event)
                 (funcall callback target event)))))
          (herdr-runtime-register-dispatch
           runtime 'command/submit 'runtime
           (lambda (event)
             (herdr-app--dispatch-command-event app event)))
          (herdr-app-install-binding runtime 'session-notification 1 layout-id)
          (herdr-app-install-binding runtime 'layout-focus-hook 1 layout-id)
          (herdr-app-install-binding
           runtime 'layout-interaction-hook 1 layout-id)
          (herdr-app-install-binding runtime 'layout-space-intent 1 layout-id)
          (herdr-app-install-binding runtime 'command-submit 1 'root)
          (herdr-commands-configure-submit
           #'herdr-app--submit-command-port)
          (herdr-commands-configure-terminal-candidates
           (lambda ()
             (herdr-app-terminal-candidates app)))
          (herdr-commands-configure-space-candidates
           (lambda ()
             (herdr-layout-space-candidates layout)))
          (herdr-commands-configure-tab-candidates
           (lambda ()
             (herdr-layout-tab-candidates
              layout (selected-frame))))
          (herdr-commands-configure-agent-candidates
           (lambda ()
             (herdr-layout-agent-candidates
              layout (selected-frame))))
          (setq herdr-layout-window-commands-dispatch-function
                (lambda (action)
                  (herdr-app--window-command-dispatch app action)))
          (herdr-app--start-lifecycle-supervisor app)
          (herdr-layout-activate-frame layout (selected-frame))
          ;; Restore the local View once the shared document is available;
          ;; targets absent from that document are ignored.
          (herdr-layout-restore-view-state layout)
          (herdr-app--install-pane-layout-watch app)
          app)
      (error
       (when app
         (setq herdr-app--instance app)
         (herdr-app-stop))
       (when (herdr-runtime-active-p runtime)
         (herdr-runtime-shutdown runtime))
       (signal (car err) (cdr err))))))

(defun herdr-app--submit-command-port
    (command arguments correlation-id context)
  "Runtime port used by `herdr-command-submit'."
  (let ((app herdr-app--instance))
    (unless (herdr-app-active-p)
      (signal 'herdr-app-error (list "Herdr application is not active")))
    (let ((runtime (herdr-app-runtime app)))
      (herdr-app-submit-binding
       runtime 'command-submit
       (list :command command :arguments arguments)
       correlation-id context 1 'root))))

(defun herdr-app-stop ()
  "Stop the active Herdr application.

Stopping is idempotent.  It removes lifetime bindings, the command port
and the runtime registration.  It never closes user file buffers."
  (let ((app herdr-app--instance))
    (when (featurep 'herdr-ghostel-compat)
      (herdr-ghostel-compat-disable)
      (herdr-ghostel-compat-disable-command-prefix))
    (setq herdr-layout-window-commands-dispatch-function nil)
    (herdr-app--remove-pane-layout-watch app)
    (when app
      (let ((runtime (herdr-app-runtime app))
            (layout (herdr-app-layout app))
            (session (herdr-app-session app))
            (transport (herdr-app-transport app)))
        (when (eq herdr-commands-submit-function
                  #'herdr-app--submit-command-port)
          (herdr-commands-configure-submit nil))
        ;; Persist Layout's local View before any window or frame state is
        ;; released.  Zoom, settled state, Pane structure and Pane sizes are
        ;; owned elsewhere and never written here.
        (condition-case nil
            (herdr-layout-save-view-state layout)
          (error nil))
        (herdr-commands-configure-terminal-candidates nil)
        (herdr-commands-configure-space-candidates nil)
        (herdr-commands-configure-tab-candidates nil)
        (herdr-commands-configure-agent-candidates nil)
        (when (herdr-runtime-p runtime)
          (setf (herdr-app-disconnect-requested-p app) t)
          (when (herdr-layout-p layout)
            (setf (herdr-app-pending-tab-selects app) nil)
          (herdr-layout-set-pane-host-request-port layout nil))
          (herdr-app--stop-lifecycle-supervisor app)
          (when (herdr-transport-p transport)
            (herdr-app-disconnect app))
          (herdr-session-set-notification-port session nil)
          (herdr-session-set-document-request-port session nil)
          (herdr-session-set-resync-port session nil)
          (condition-case nil
              (herdr-app-close-tree app)
            (error nil))
          (condition-case nil
              (herdr-layout-clear-space-tabs layout)
            (error nil))
          (condition-case nil
              (herdr-layout-side-window-clear layout)
            (error nil))
          (condition-case nil
              (herdr-app--abort-pane-transactions app)
            (error nil))
          (let (attachments)
            (maphash (lambda (terminal-id attachment)
                       (push (cons terminal-id attachment) attachments))
                     (herdr-app-terminal-attachments app))
            (dolist (pair attachments)
              (condition-case nil
                  (herdr-app-close-terminal
                   app (car pair) "app-stop")
                (error nil))))
          (clrhash
           (herdr-app-pane-host-visible-terminal-keys app))
          (when (herdr-terminal-host-p
                 (herdr-app-terminal-host app))
            (condition-case nil
                (herdr-terminal-host-stop
                 (herdr-app-terminal-host app))
              (error nil)))
          (herdr-app-unbind-binding
           runtime 'layout-file-notify
           (herdr-app--layout-watch-scope app))
          (dolist (frame (frame-list))
            (when (eq (frame-parameter frame 'herdr-layout) layout)
              (condition-case nil
                  (herdr-layout-deactivate-frame frame)
                (error nil))))
          (herdr-layout-set-event-port layout nil)
          (herdr-layout-set-space-transaction-port layout nil)
          (maphash
           (lambda (terminal-id _attachment)
             (herdr-app-unbind-binding
              runtime 'bridge-lifecycle terminal-id))
           (herdr-app-terminal-attachments app))
          (herdr-app-unbind-lifecycle runtime 'layout
                                      (herdr-layout-id layout))
          (herdr-app-unbind-lifecycle runtime 'runtime 'root)
          (herdr-runtime-shutdown runtime)))
      (setq herdr-app--instance nil)))
  nil)

(defun herdr-app--ensure-ghostel-runtime ()
  "Load Ghostel and ensure its native module using Ghostel's settings.
A provisioning failure only warns; compatibility checking still gates
startup.  This keeps Herdr independent of personal emacs.d helpers."
  (condition-case err
      (progn
        (require 'ghostel)
        (unless (and herdr-app--ghostel-module-ready
                     (featurep 'ghostel-module))
          (ghostel-ensure-module)
          (setq herdr-app--ghostel-module-ready t)))
    (error
     (display-warning
      'ghostel
      (format "Ghostel native module unavailable: %s"
              (error-message-string err))
      :warning)))
  nil)

(defun herdr-app--enable-ghostel-command-prefix ()
  "Enable Herdr's M-k Ghostel exception and return whether it was added."
  (require 'herdr-ghostel-compat)
  (herdr-ghostel-compat-enable-command-prefix))

(defun herdr-app--restore-ghostel-command-prefix ()
  "Restore the M-k Ghostel exception owned by Herdr, when loaded."
  (when (featurep 'herdr-ghostel-compat)
    (herdr-ghostel-compat-disable-command-prefix)))

(defun herdr-app-lifecycle-start (&optional session-id layout-id)
  "Start Herdr Emacs with dependency checks and a Core connection.
SESSION-ID and LAYOUT-ID are forwarded to `herdr-app-start' when a new
application is created.  Repeating start reuses the active application
and retries a disconnected/lost connection.  A failed start restores the
M-k exception only when this call added it."
  (herdr-app--ensure-ghostel-runtime)
  (let ((compatibility
         (herdr-terminal-engine-ghostel-compatibility)))
    (unless (plist-get compatibility :compatible)
      (user-error "Ghostel 版本不兼容：%s"
                  (plist-get compatibility :message))))
  (let ((prefix-added (herdr-app--enable-ghostel-command-prefix)))
    (condition-case err
        (let* ((app (if (herdr-app-active-p)
                        herdr-app--instance
                      (herdr-app-start session-id layout-id)))
               (transport (herdr-app-transport app))
               (state (herdr-transport-state transport)))
          (when (memq state '(disconnected lost))
            (herdr-app-connect app))
          (unless (memq (herdr-transport-state transport)
                        '(connecting connected))
            (user-error "Herdr transport did not connect: %s"
                        (herdr-transport-state transport)))
          (message "Herdr Emacs frontend connected")
          app)
      (error
       (when prefix-added
         (herdr-app--restore-ghostel-command-prefix))
       (signal (car err) (cdr err))))))

(defun herdr-app-lifecycle-stop ()
  "Stop Herdr Emacs, release resources and restore M-k compatibility.
Idempotent for repeated stop and when Herdr was never started."
  (unwind-protect
      (herdr-app-stop)
    (herdr-app--restore-ghostel-command-prefix))
  nil)

(provide 'herdr-app)

;;; herdr-app.el ends here
