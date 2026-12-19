;;; herdr-layout.el --- Herdr window, focus and file-tree layout -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Layout owns only derived UI state: per-frame window mappings, focus,
;; terminal views, the file-tree root and a read-only Session projection.
;; Session owns Terminal and shared-document structure.  Control ingress is a
;; reducer returning typed effects; resource effects are installed by the
;; composition root through `herdr-layout-install-runtime-effects'.
;;
;; The local View (selected Space, per-Space selected Tab, per-Tab focused
;; Pane and recent Spaces) is Layout's own state.  It is persisted outside the
;; Core document through the local View file owned by
;; `herdr-layout-frame-view', and it is filtered against the current Pane
;; projection so only targets that exist in the shared document survive.
;; There is exactly one Layout instance and one local View; a frame that is
;; closed leaves the View in `herdr-layout-retained-view' and the next active
;; frame adopts it instead of starting a second View.

;;; Code:

(require 'cl-lib)
(require 'filenotify)
(require 'json)
(require 'subr-x)
(require 'herdr-layout-frame-view)
(require 'herdr-layout-pane-host)
(require 'herdr-layout-side-window)
(require 'herdr-layout-space-state)
(require 'herdr-layout-window-commands)

(declare-function herdr-app-submit-binding "herdr-app")
(declare-function herdr-event-create "herdr-event")
(declare-function herdr-runtime-register-local-effect "herdr-runtime")
(declare-function herdr-layout-file-tree-ensure-package
                  "herdr-layout-file-tree" ())

(declare-function herdr-layout-file-tree-open
                  "herdr-layout-file-tree"
                  (layout frame root))
(declare-function herdr-layout-file-tree-hide
                  "herdr-layout-file-tree"
                  (layout frame))
(declare-function herdr-layout-file-tree-refresh-root
                  "herdr-layout-file-tree"
                  (layout frame))
(declare-function herdr-layout-side-window-view-model
                  "herdr-layout-frame-view"
                  (space-key space-entry active-tab-key agents))
(declare-function herdr-layout-side-window-render
                  "herdr-layout-frame-view"
                  (buffer model))
(declare-function herdr-layout-side-window-set-region
                  "herdr-layout-side-window-model"
                  (region &optional buffer))
(declare-function herdr-layout-remove-space-tabs
                  "herdr-layout-frame-view"
                  (&optional frame))
(declare-function tab-bar--tab "tab-bar" (&optional frame))

(define-error 'herdr-layout-error "Herdr layout error")
(define-error 'herdr-layout-event-error
  "Invalid event for Herdr layout"
  'herdr-layout-error)

(defconst herdr-layout-space-create-recovery-delay 10.0
  "Seconds before a pending Space create asks for a recovery read.
The App supervisor tick performs the read; no per-create timer exists.")
(defconst herdr-layout--window-hooks
  '(window-buffer-change-functions
    window-selection-change-functions
    window-state-change-functions
    window-configuration-change-hook)
  "Hooks used to keep a frame's real window registry current.")

(cl-defstruct (herdr-layout-ui
               (:constructor herdr-layout--ui-make))
  generation
  connection-generation
  subscription-epoch
  connection-state
  session-seq
  snapshot-count
  missed-count
  session-sync-required
  focus
  windows
  frames
  frame-views
  space-states
  terminals
  pane-projection
  tree
  projection
  stale-count
  last-transition)

(cl-defstruct (herdr-layout (:constructor herdr-layout--make))
  id
  state
  last-event
  event-port
  pane-host-request-port
  space-transaction-port
  effects-enabled-p
  effects-runtime
  watches
  pending-watch-events
  watch-timer
  last-watch-error
  pending-view-restore
  retained-view)

(defvar alita-herdr-layout-mode nil
  "Non-nil when at least one frame has the Herdr Layout minor mode.")

(defvar alita-herdr-layout-mode-map (make-sparse-keymap)
  "Keymap for `alita-herdr-layout-mode'.  Commands are intentionally absent in v1.")

(defvar herdr-layout--suppress-prevent-close nil
  "Non-nil while Herdr itself closes a Space tab.
`herdr-layout--tab-prevent-close' consults this binding so the atomic
close transaction can remove its own Space tab.")

(add-to-list 'minor-mode-list 'alita-herdr-layout-mode)

(defvar herdr-layout--active-instance nil
  "Most recently selected Layout instance.")

(defvar herdr-layout--in-side-window-mutation nil
  "Non-nil while Layout mutates its own Side Window.")

(defvar herdr-layout--frame-layouts
  (make-hash-table :test #'eq)
  "Live frame to Layout instance mappings.")

(defvar herdr-layout--active-frames
  (make-hash-table :test #'eq)
  "Frames on which `alita-herdr-layout-mode' is active.")

(defvar herdr-layout--frame-current-tabs
  (make-hash-table :test #'eq)
  "Stable current tab objects used while Layout switches frames' tabs.")

(defvar herdr-layout--frame-original-tab-bar-mode
  (make-hash-table :test #'eq)
  "Per-frame tab-bar setting saved before legacy Space Tab adoption.")

(defvar-local herdr-layout-buffer-role nil
  "Layout-owned role for a terminal, file-tree or Side Window buffer.

This variable is never set on ordinary file buffers.")

(defun herdr-layout--empty-hash (&optional test weakness)
  "Return an empty hash table using TEST and optional WEAKNESS."
  (make-hash-table :test (or test #'equal)
                   :weakness (or weakness nil)))

(defun herdr-layout--initial-tree ()
  "Return a fresh file-tree state."
  (list :mode 'follow
        :root nil
        :root-terminal nil
        :last-terminal-id nil
        :visible nil
        :expanded (herdr-layout--empty-hash)
        :buffer nil
        :dirty nil
        :revision 0
        :watch-generation 1))

(defun herdr-layout--initial-state (&optional initial-state)
  "Return a fresh Layout UI state.

INITIAL-STATE may be another UI state or a legacy focus value."
  (cond
   ((herdr-layout-ui-p initial-state) initial-state)
   (t
    (herdr-layout--ui-make
     :generation 1
     :connection-generation 0
     :subscription-epoch 0
     :connection-state 'disconnected
     :session-seq 0
     :snapshot-count 0
     :missed-count 0
     :session-sync-required t
     :focus initial-state
     :windows (herdr-layout--empty-hash #'eq)
     :frames (herdr-layout--empty-hash #'eq)
     :frame-views (herdr-layout--empty-hash #'eq)
     :space-states (herdr-layout--empty-hash #'eq)
     :terminals (herdr-layout--empty-hash)
     :pane-projection nil
     :tree (herdr-layout--initial-tree)
     :projection nil
     :stale-count 0
     :last-transition nil))))

(defun herdr-layout-create (&optional id initial-state)
  "Create the active Layout named ID with optional INITIAL-STATE.

Creating a Layout installs no global window hooks.  Hooks are installed
only while at least one frame enables `alita-herdr-layout-mode'."
  (let ((layout
         (herdr-layout--make
          :id (or id 'herdr-layout-1)
          :state (herdr-layout--initial-state initial-state)
          :last-event nil
          :event-port nil
          :pane-host-request-port nil
          :space-transaction-port nil
          :effects-enabled-p nil
          :effects-runtime nil
          :watches (herdr-layout--empty-hash)
          :pending-watch-events (herdr-layout--empty-hash)
          :watch-timer nil
          :last-watch-error nil
          :pending-view-restore nil
          :retained-view nil)))
    (setq herdr-layout--active-instance layout)
    layout))

(defun herdr-layout-ui-state (layout)
  "Return LAYOUT's canonical UI state."
  (herdr-layout-state layout))

(defun herdr-layout--copy-hash (table &optional test weakness)
  "Copy TABLE into a new hash table.
Use TEST and WEAKNESS, or retain TABLE's test when omitted."
  (let ((copy
         (make-hash-table
          :test (or test (hash-table-test table))
          :weakness (or weakness nil))))
    (maphash (lambda (key value)
               (puthash key (copy-tree value t) copy))
             table)
    copy))

(defun herdr-layout--copy-tree-state (tree)
  "Return a copy of file-tree state TREE."
  (let ((copy (copy-sequence tree)))
    (setq copy (plist-put copy :expanded
                          (herdr-layout--copy-hash
                           (or (plist-get tree :expanded)
                               (herdr-layout--empty-hash)))))
    copy))

(defun herdr-layout--copy-state (state)
  "Return a mutable reducer copy of STATE."
  (let ((copy (copy-herdr-layout-ui state)))
    (setf (herdr-layout-ui-windows copy)
          (herdr-layout--copy-hash
           (herdr-layout-ui-windows state) #'eq)
          (herdr-layout-ui-frames copy)
          (herdr-layout--copy-hash
           (herdr-layout-ui-frames state) #'eq)
          (herdr-layout-ui-frame-views copy)
          (let ((source (herdr-layout-ui-frame-views state))
                (next (herdr-layout--empty-hash #'eq)))
            (maphash
             (lambda (frame view)
               (puthash frame
                        (herdr-layout--frame-view-make-copy view)
                        next))
             source)
            next)
          (herdr-layout-ui-space-states copy)
          (let ((source (herdr-layout-ui-space-states state))
                (next (herdr-layout--empty-hash #'eq)))
            (maphash
             (lambda (frame value)
               (puthash frame value next))
             source)
            next)
          (herdr-layout-ui-terminals copy)
          (herdr-layout--copy-hash
           (herdr-layout-ui-terminals state))
          (herdr-layout-ui-pane-projection copy)
          (copy-tree (herdr-layout-ui-pane-projection state) t)
          (herdr-layout-ui-tree copy)
          (herdr-layout--copy-tree-state
           (herdr-layout-ui-tree state))
          (herdr-layout-ui-projection copy)
          (copy-tree (herdr-layout-ui-projection state) t)
          (herdr-layout-ui-focus copy)
          (copy-tree (herdr-layout-ui-focus state) t))
    copy))

(defun herdr-layout--state (layout)
  "Return LAYOUT's normalized UI state."
  (let ((state (herdr-layout-state layout)))
    (unless (herdr-layout-ui-p state)
      (setq state (herdr-layout--initial-state state))
      (setf (herdr-layout-state layout) state))
    state))

(defun herdr-layout--data-plist-p (value)
  "Return non-nil when VALUE is a keyword plist."
  (and (listp value)
       (or (null value)
           (keywordp (car value)))))

(defun herdr-layout--json-object-p (value)
  "Return non-nil when VALUE is an association-list JSON object."
  (and (listp value)
       (or (null value)
           (consp (car value)))))

(defun herdr-layout--data-get (data key &optional default)
  "Read KEY from plist or association-list DATA, returning DEFAULT."
  (let ((keyword (intern (concat ":" key))))
    (cond
     ((hash-table-p data)
      (gethash key data default))
     ((herdr-layout--data-plist-p data)
      (if (plist-member data keyword)
          (plist-get data keyword)
        default))
     ((herdr-layout--json-object-p data)
      (let ((cell (assoc-string key data)))
        (if cell (cdr cell) default)))
     (t default))))

(defun herdr-layout--data-get-any (data keys &optional default)
  "Return the first present value among KEYS in DATA, else DEFAULT."
  (let ((rest keys)
        value found)
    (while (and rest (not found))
      (let ((key (pop rest)))
        (when (or (and (hash-table-p data)
                       (gethash key data))
                  (and (herdr-layout--data-plist-p data)
                       (plist-member
                        data (intern (concat ":" key))))
                  (and (herdr-layout--json-object-p data)
                       (assoc-string key data)))
          (setq value (herdr-layout--data-get data key)
                found t))))
    (if found value default)))

(defun herdr-layout--nonempty-string-p (value)
  "Return non-nil when VALUE is a non-empty string."
  (and (stringp value) (not (string-empty-p value))))

(defun herdr-layout--normalize-directory (path)
  "Return PATH as an absolute directory name when PATH is a string."
  (when (and (herdr-layout--nonempty-string-p path)
             (not (member path '(":null" "null"))))
    (file-name-as-directory (expand-file-name path))))

(defun herdr-layout--symbol (value &optional default)
  "Return VALUE as a non-keyword symbol, or DEFAULT."
  (cond
   ((and (symbolp value) value (not (keywordp value))) value)
   ((herdr-layout--nonempty-string-p value) (intern value))
   (t default)))

(defun herdr-layout--terminal-state (value)
  "Map Core terminal state VALUE to Layout's UI state."
  (pcase (herdr-layout--symbol value 'live)
    ((or 'finished 'ended 'removed) 'ended)
    ('detached 'detached)
    ('lost 'lost)
    ('restarted 'live)
    ('created 'live)
    (state state)))

(defun herdr-layout--terminal-cwd (data)
  "Return a display CWD from terminal DATA, without treating it as canonical.
Prefer the foreground process CWD because the top-level Terminal cwd can
still name the old workspace after a foreground directory change.  Fall
back to the top-level cwd only when foreground is absent or has no cwd."
  (or (let ((foreground (herdr-layout--data-get data "foreground")))
        (herdr-layout--normalize-directory
         (and foreground
              (herdr-layout--data-get foreground "cwd"))))
      (herdr-layout--normalize-directory
       (herdr-layout--data-get data "cwd"))))

(defun herdr-layout--normalize-terminal (data &optional existing)
  "Return Layout's terminal projection of DATA.
EXISTING supplies persistent view and buffer fields."
  (let* ((address
          (or (herdr-layout--data-get-any
               data '("address" "terminal-id" "terminal" "id"))
              (plist-get existing :address)))
         (terminal-key
          (or (herdr-layout--data-get data "key")
              (plist-get existing :terminal-key)))
         (availability
          (herdr-layout--symbol
           (herdr-layout--data-get data "availability")))
         (state
          (or
           (pcase availability
             ('lost 'lost)
             ('finished 'ended)
             ('unavailable 'unavailable))
           (herdr-layout--terminal-state
            (or (herdr-layout--data-get data "state")
                (herdr-layout--data-get data "bridge-state")
                (plist-get existing :state)))))
         (cwd (or (herdr-layout--terminal-cwd data)
                  (plist-get existing :display-cwd)))
         (last-seq
          (or (herdr-layout--data-get data "seq")
              (plist-get existing :last-seq)
              0))
         (attach-epoch
          (or (herdr-layout--data-get data "attach-epoch")
              (plist-get existing :attach-epoch)
              0))
         (connection-generation
          (or (herdr-layout--data-get data "connection-generation")
              (plist-get existing :connection-generation)
              0)))
    (when (herdr-layout--nonempty-string-p address)
      (list :address address
            :terminal-key terminal-key
            :identity (herdr-layout--data-get data "identity")
            :state state
            :display-cwd cwd
            :last-seq last-seq
            :attach-epoch attach-epoch
            :connection-generation connection-generation
            :buffer (or (herdr-layout--data-get data "buffer")
                        (plist-get existing :buffer))
            :created-ms
            (or (herdr-layout--data-get data "created-ms")
                (plist-get existing :created-ms))))))

(defun herdr-layout--snapshot-terminals (data)
  "Return (PRESENT . TERMINALS) from snapshot DATA, or nil when absent.

PRESENT distinguishes an explicit empty replacement snapshot from an
omitted projection so callers can ask the composition root for a full
Session projection."
  (cond
   ((herdr-layout--data-plist-p data)
    (when (plist-member data :terminals)
      (let ((terminals (plist-get data :terminals)))
        (cons t
              (mapcar #'herdr-layout--normalize-terminal
                      (append terminals nil))))))
   ((herdr-layout--json-object-p data)
    (let ((cell (assoc-string "terminals" data)))
      (when cell
        (cons t
              (mapcar #'herdr-layout--normalize-terminal
                      (append (cdr cell) nil))))))
   (t nil)))

(defun herdr-layout--generation-valid-p (state context)
  "Return non-nil when CONTEXT does not regress STATE's routing scope.
Generation and epoch are validated together without mutating STATE."
  (let ((generation
         (and context
              (plist-get context :connection-generation)))
        (epoch
         (and context
              (plist-get context :subscription-epoch))))
    (and
     (or
      (not (integerp generation))
      (>= generation
          (herdr-layout-ui-connection-generation state)))
     (or
      (not (integerp epoch))
      (>= epoch
          (herdr-layout-ui-subscription-epoch state))))))

(defun herdr-layout--commit-generation-scope (state context)
  "Commit a validated CONNECTION-GENERATION and SUBSCRIPTION-EPOCH in CONTEXT.
Callers must finish all stale checks before this mutation."
  (let ((generation
         (and context
              (plist-get context :connection-generation)))
        (epoch
         (and context
              (plist-get context :subscription-epoch))))
    (when (and (integerp generation)
               (> generation
                  (herdr-layout-ui-connection-generation state)))
      (setf (herdr-layout-ui-connection-generation state) generation)
      (maphash
       (lambda (address terminal)
         (puthash address
                  (plist-put terminal :last-seq 0)
                  (herdr-layout-ui-terminals state)))
       (herdr-layout-ui-terminals state)))
    (when (and (integerp epoch)
               (> epoch
                  (herdr-layout-ui-subscription-epoch state)))
      (setf (herdr-layout-ui-subscription-epoch state) epoch))
    state))

(defun herdr-layout--mark-stale (state reason &optional terminal-id)
  "Mark STATE stale with REASON and OPTIONAL TERMINAL-ID, returning STATE."
  (setf (herdr-layout-ui-stale-count state)
        (1+ (herdr-layout-ui-stale-count state))
        (herdr-layout-ui-last-transition state)
        (list :kind 'stale
              :reason reason
              :terminal terminal-id))
  state)

(defun herdr-layout--terminal-buffer-for (state terminal-id)
  "Return the buffer registered for TERMINAL-ID in STATE."
  (plist-get
   (gethash terminal-id (herdr-layout-ui-terminals state))
   :buffer))

(defun herdr-layout-terminal-buffer (layout terminal-id)
  "Return LAYOUT's buffer for TERMINAL-ID."
  (herdr-layout--terminal-buffer-for
   (herdr-layout--state layout) terminal-id))

(defun herdr-layout--buffers-for-terminal (state terminal-id)
  "Return distinct live buffers mapped to TERMINAL-ID in STATE."
  (let ((seen (herdr-layout--empty-hash #'eq))
        buffers)
    (let ((buffer (herdr-layout--terminal-buffer-for state terminal-id)))
      (when (buffer-live-p buffer)
        (puthash buffer t seen)
        (push buffer buffers)))
    (maphash
     (lambda (_window mapping)
       (let ((buffer (plist-get mapping :buffer)))
         (when (and (equal (plist-get mapping :terminal-id) terminal-id)
                    (buffer-live-p buffer)
                    (not (gethash buffer seen)))
           (puthash buffer t seen)
           (push buffer buffers))))
     (herdr-layout-ui-windows state))
    buffers))

(defun herdr-layout--buffer-role (state buffer)
  "Return (ROLE . TERMINAL-ID) for BUFFER in STATE."
  (cond
   ((not (buffer-live-p buffer)) (cons 'other nil))
   ((eq buffer (plist-get (herdr-layout-ui-tree state) :buffer))
    (cons 'tree nil))
   ((eq (buffer-local-value 'herdr-layout-buffer-role buffer)
        'side-window)
    (cons 'side-window nil))
   ((eq (buffer-local-value 'herdr-layout-buffer-role buffer)
        'terminal)
    (let (found)
      (maphash
       (lambda (terminal-id terminal)
         (when (and (not found)
                    (eq (plist-get terminal :buffer) buffer))
           (setq found terminal-id)))
       (herdr-layout-ui-terminals state))
      (cons 'terminal found)))
   (t
    (let (found)
      (maphash
       (lambda (terminal-id terminal)
         (when (and (not found)
                    (eq (plist-get terminal :buffer) buffer))
           (setq found terminal-id)))
       (herdr-layout-ui-terminals state))
      (cond
       (found (cons 'terminal found))
       ((with-current-buffer buffer
          (derived-mode-p 'ghostel-mode))
        (cons 'terminal nil))
       ((eq (buffer-local-value 'herdr-layout-buffer-role buffer)
            'tree)
        (cons 'tree nil))
       ((buffer-file-name buffer) (cons 'file nil))
       (t (cons 'other nil)))))))

(defun herdr-layout--window-descriptor (state frame window)
  "Return a Layout descriptor for FRAME WINDOW in STATE."
  (let* ((buffer (window-buffer window))
         (role (herdr-layout--buffer-role state buffer))
         (terminal-id (cdr role)))
    (list :window window
          :frame frame
          :buffer buffer
          :role (car role)
          :terminal-id terminal-id
          :major-mode (and (buffer-live-p buffer)
                           (buffer-local-value 'major-mode buffer)))))

(defun herdr-layout--focus-from-descriptor (descriptor)
  "Return canonical Layout focus data from window DESCRIPTOR."
  (list :frame (plist-get descriptor :frame)
        :window (plist-get descriptor :window)
        :buffer (plist-get descriptor :buffer)
        :role (plist-get descriptor :role)
        :terminal-id (plist-get descriptor :terminal-id)
        :major-mode (plist-get descriptor :major-mode)))

(defun herdr-layout--terminal-display-cwd (state terminal-id)
  "Return Layout's last display CWD for TERMINAL-ID in STATE."
  (plist-get
   (gethash terminal-id (herdr-layout-ui-terminals state))
   :display-cwd))

(defun herdr-layout--set-tree-root (state root &optional terminal-id)
  "Set STATE tree ROOT from TERMINAL-ID and return changed STATE."
  (let ((normalized (herdr-layout--normalize-directory root)))
    (when normalized
      (setf (herdr-layout-ui-tree state)
            (plist-put
             (plist-put
              (plist-put (herdr-layout-ui-tree state)
                         :root normalized)
              :root-terminal terminal-id)
             :revision
             (1+ (or (plist-get
                      (herdr-layout-ui-tree state) :revision)
                     0)))))
    state))

(defun herdr-layout--align-tree (state &optional force-last)
  "Align follow-mode tree STATE to its focused terminal.
FORCE-LAST also aligns a file/tree focus to the last terminal, which is
used only when the user resumes follow."
  (let* ((tree (herdr-layout-ui-tree state))
         (focus (herdr-layout-ui-focus state))
         (focused-terminal
          (and (eq (plist-get focus :role) 'terminal)
               (plist-get focus :terminal-id)))
         (terminal-id
          (or focused-terminal
              (and (or force-last (null focus))
                   (plist-get tree :last-terminal-id))
              (and (null focus)
                   (plist-get tree :root-terminal)))))
    (unless (or terminal-id
                (and focus (not force-last)))
      (let (first)
        (maphash
         (lambda (address terminal)
           (when (and (not first)
                      (plist-get terminal :display-cwd)
                      (not (eq (plist-get terminal :state) 'ended)))
             (setq first address)))
         (herdr-layout-ui-terminals state))
        (setq terminal-id first)))
    (when focused-terminal
      (setf tree (plist-put tree :last-terminal-id focused-terminal)
            (herdr-layout-ui-tree state) tree))
    (when (and (eq (plist-get tree :mode) 'follow)
               terminal-id)
      (let ((cwd (herdr-layout--terminal-display-cwd
                  state terminal-id)))
        (when cwd
          (setf tree (plist-put tree :last-terminal-id terminal-id)
                (herdr-layout-ui-tree state) tree)
          (herdr-layout--set-tree-root state cwd terminal-id)))))
  state)

(defun herdr-layout--remote-terminal (terminal value)
  "Return non-nil when TERMINAL's state is VALID live values excluding VALUE."
  (not (memq (plist-get terminal :state) value)))

(defun herdr-layout--layout-effects (layout effects)
  "Return EFFECTS only when LAYOUT has a composition-root effect owner."
  (and (herdr-layout-effects-enabled-p layout) effects))

(defun herdr-layout--file-tree-adapter-available-p ()
  "Return non-nil when the existing file-tree adapter can be used."
  (and (require 'herdr-layout-file-tree nil t) t))

(defun herdr-layout--sync-file-tree-ui (layout &optional frame)
  "Refresh LAYOUT's existing file-tree UI on FRAME without moving focus."
  (if (herdr-layout--file-tree-adapter-available-p)
      (herdr-layout-file-tree-refresh-root
       layout (or frame (selected-frame)))
    (herdr-layout-render-tree layout)))

(defun herdr-layout--show-file-tree-ui (layout root &optional frame)
  "Show LAYOUT's existing file-tree UI at ROOT on FRAME and focus it."
  (if (herdr-layout--file-tree-adapter-available-p)
      (let ((window
             (herdr-layout-file-tree-open
              layout (or frame (selected-frame)) root)))
        (and (window-live-p window) (window-buffer window)))
    (let ((buffer (herdr-layout--ensure-tree-buffer layout)))
      (herdr-layout-render-tree layout)
      (herdr-layout-sync-watches layout)
      buffer)))

(defun herdr-layout--hide-file-tree-ui (layout &optional frame)
  "Hide LAYOUT's existing file-tree UI on FRAME and restore focus."
  (if (herdr-layout--file-tree-adapter-available-p)
      (herdr-layout-file-tree-hide
       layout (or frame (selected-frame)))
    (let* ((state (herdr-layout--state layout))
           (buffer (plist-get (herdr-layout-ui-tree state) :buffer)))
      (when (buffer-live-p buffer)
        (bury-buffer buffer))
      nil)))

(defun herdr-layout--sync-effects (layout state)
  "Return typed effects needed after STATE commit on LAYOUT."
  (herdr-layout--layout-effects
   layout
   (delq nil
         (list
          (list :kind 'local
                :handler 'layout/sync-watches
                :payload (list :state state))
          (list :kind 'local
                :handler 'layout/render-tree
                :payload (list :state state :dirty
                               (plist-get
                                (herdr-layout-ui-tree state) :dirty)))
          (list :kind 'local
                :handler 'layout/sync-side-window
                :payload (list :state state))
          (when (herdr-layout-ui-pane-projection state)
            (list :kind 'local
                  :handler 'layout/remove-legacy-space-tabs
                  :payload (list :state state)))
          (when (herdr-layout-ui-pane-projection state)
            (list :kind 'local
                  :handler 'layout/sync-pane-host
                  :payload (list :state state)))))))

(defun herdr-layout--apply-terminal-snapshot (state terminals seq)
  "Replace STATE's terminal projection with TERMINALS at SEQ."
  (let ((next (herdr-layout--empty-hash))
        (old (herdr-layout-ui-terminals state)))
    (dolist (terminal terminals)
      (let* ((address (plist-get terminal :address))
             (previous (gethash address old))
             (terminal
              (if (and previous
                       (or
                        (null
                         (plist-get previous :terminal-key))
                        (equal
                         (plist-get previous :terminal-key)
                         (plist-get terminal :terminal-key))))
                  (plist-put terminal :buffer
                             (plist-get previous :buffer))
                terminal)))
        (puthash address terminal next)))
    (setf (herdr-layout-ui-terminals state) next)
    (when (integerp seq)
      (setf (herdr-layout-ui-session-seq state) seq))
    (herdr-layout--align-tree state))
  state)

(defun herdr-layout--apply-snapshot
    (_layout state data missedp generation)
  "Apply snapshot DATA to STATE for LAYOUT.
MISSEDP selects replacement-snapshot semantics."
  (let* ((context
          (cond
           ((null generation) nil)
           ((and (listp generation)
                 (or (plist-member generation :connection-generation)
                     (plist-member generation :subscription-epoch)))
            generation)
           (t
            (list :connection-generation generation))))
         (seq (herdr-layout--data-get data "seq"))
         (projection (herdr-layout--snapshot-terminals data))
         (terminals-present (car projection))
         (terminals (cdr projection))
         (snapshot-count
          (herdr-layout--data-get data "snapshot-count")))
    (cond
     ((not (herdr-layout--generation-valid-p state context))
      (herdr-layout--mark-stale state 'generation))
     ((and (integerp seq)
           (< seq (herdr-layout-ui-session-seq state)))
      (herdr-layout--mark-stale state 'snapshot-seq))
     (t
      (herdr-layout--commit-generation-scope state context)
      (when (integerp seq)
        (setf (herdr-layout-ui-session-seq state) seq))
      (when (integerp snapshot-count)
        (setf (herdr-layout-ui-snapshot-count state) snapshot-count))
      (when missedp
        (setf (herdr-layout-ui-missed-count state)
              (1+ (herdr-layout-ui-missed-count state))))
      (when terminals-present
        (herdr-layout--apply-terminal-snapshot state terminals seq))
      (setf (herdr-layout-ui-connection-state state) 'ready
            (herdr-layout-ui-session-sync-required state)
            (not terminals-present)
            (herdr-layout-ui-last-transition state)
            (list :kind (if missedp 'missed-snapshot 'snapshot)
                  :seq seq
                  :terminal-count
                  (and terminals-present (length terminals))))
      (herdr-layout--align-tree state)
      state))))

(defun herdr-layout--projection-versions-acceptable-p
    (state projection)
  "Return non-nil when PROJECTION does not regress a document version in STATE."
  (let ((current (herdr-layout-ui-projection state))
        (acceptable t))
    (when current
      (dolist
          (incoming
           (append
            (herdr-layout--data-get projection "documents")
            nil))
        (let* ((machine
                (herdr-layout--data-get incoming "machine"))
               (name
                (herdr-layout--data-get incoming "name"))
               (version
                (herdr-layout--data-get incoming "version"))
               (previous
                (cl-find-if
                 (lambda (document)
                   (and
                    (equal
                     machine
                     (herdr-layout--data-get
                      document "machine"))
                    (equal
                     name
                     (herdr-layout--data-get
                      document "name"))))
                 (append
                  (herdr-layout--data-get current "documents")
                  nil)))
               (previous-version
                (herdr-layout--data-get previous "version")))
          (when (and (integerp version)
                     (integerp previous-version)
                     (< version previous-version))
            (setq acceptable nil)))))
    acceptable))

(defun herdr-layout--apply-projection
    (layout state projection)
  "Replace STATE's Session-derived data with read-only PROJECTION."
  (unless (and (listp projection)
               (= (or (herdr-layout--data-get
                       projection "projection-version")
                      0)
                  1))
    (signal 'herdr-layout-event-error
            (list "Unsupported Session projection" projection)))
  (let* ((routing
          (herdr-layout--data-get projection "routing"))
         (context
          (list
           :connection-generation
           (herdr-layout--data-get routing "connection-generation")
           :subscription-epoch
           (herdr-layout--data-get routing "subscription-epoch")))
         (seq (herdr-layout--data-get routing "seq"))
         (entries
          (append
           (herdr-layout--data-get projection "terminals")
           nil)))
    (cond
     ((not (herdr-layout--generation-valid-p state context))
      (cons (herdr-layout--mark-stale state 'projection-generation)
            nil))
     ((and (integerp seq)
           (<= seq (herdr-layout-ui-session-seq state))
           ;; Sequence numbers belong to one subscription.  The guard
           ;; above already rejected regressions in either routing field.
           (<= (or (plist-get context :connection-generation) 0)
               (herdr-layout-ui-connection-generation state))
           (<= (or (plist-get context :subscription-epoch) 0)
               (herdr-layout-ui-subscription-epoch state)))
      (cons (herdr-layout--mark-stale state 'projection-seq)
            nil))
     ((not
       (herdr-layout--projection-versions-acceptable-p
        state projection))
      (cons
       (herdr-layout--mark-stale
        state 'projection-document-version)
       nil))
     (t
      (herdr-layout--commit-generation-scope state context)
      (let ((terminals nil))
        (dolist (entry entries)
          (let* ((key (herdr-layout--data-get entry "key"))
                 (record
                  (copy-tree
                   (herdr-layout--data-get entry "record")
                   t)))
            (when record
              (setq record (plist-put record :key key))
              (push
               (herdr-layout--normalize-terminal record)
               terminals))))
        (setf (herdr-layout-ui-projection state)
              (copy-tree projection t)
              (herdr-layout-ui-pane-projection state)
              (copy-tree
               (plist-get projection :pane-projection)
               t))
        (herdr-layout--apply-terminal-snapshot
         state (nreverse terminals) seq)
        (setf
         (herdr-layout-ui-connection-state state)
         (if (memq (herdr-layout-ui-connection-state state) '(lost recovering))
             'recovering
           (or (herdr-layout--symbol (herdr-layout--data-get routing "state"))
               'ready))
         (herdr-layout-ui-session-sync-required state) nil
         (herdr-layout-ui-last-transition state)
         (list :kind 'projection
               :seq seq
               :terminal-count (length terminals)))
        (let* ((reconciled
                (if (herdr-layout-ui-pane-projection state)
                    (cons
                     (herdr-layout--reconcile-b3b4-projection
                      (herdr-layout--apply-view-restore
                       layout state))
                     nil)
                  (herdr-layout--reconcile-space-tabs
                   state)))
               (state (car reconciled))
               (effects
                (append (cdr reconciled)
                        (herdr-layout--sync-effects
                         layout state))))
          (cons state effects)))))))

(defun herdr-layout--space-state-for-frame
    (state frame &optional create)
  "Return STATE's Space-state engine for FRAME.
Create it when CREATE is non-nil."
  (or (gethash frame (herdr-layout-ui-space-states state))
      (and create
           (let ((engine
                  (herdr-layout-space-state-create frame)))
             (puthash frame engine
                      (herdr-layout-ui-space-states state))
             engine))))

(defun herdr-layout--space-state-sync-projection
    (engine frame pane-projection)
  "Synchronize ENGINE with PANE-PROJECTION for FRAME."
  (ignore frame)
  (let ((wanted-spaces (make-hash-table :test #'equal)))
    ;; The caller has already reconciled VIEW.  The explicit key snapshot is
    ;; supplied below through dynamic fallback when this helper is called from
    ;; the projection loop.
    (dolist (space (plist-get pane-projection :spaces))
      (let* ((space-key (plist-get space :space-key))
             (wanted-tabs (make-hash-table :test #'equal)))
        (puthash space-key t wanted-spaces)
        (herdr-layout-space-state-create-space
         engine space-key (plist-get space :name)
         (plist-get space :folder))
        (dolist (tab (plist-get space :tabs))
          (let ((tab-key (plist-get tab :tab-key)))
            (puthash tab-key t wanted-tabs)
            (herdr-layout-space-state-set-active-tab
             engine space-key tab-key)))
        (dolist (tab-key
                 (herdr-layout-space-state-tab-keys
                  engine space-key))
          (unless (gethash tab-key wanted-tabs)
            (herdr-layout-space-state-forget-tab
             engine space-key tab-key)))))
    ;; Drop workspaces that no longer exist in the authoritative projection.
    (dolist (space-key (herdr-layout-space-state-space-keys engine))
      (unless (gethash space-key wanted-spaces)
        (herdr-layout-space-state-forget-space engine space-key)))
    engine))

(defun herdr-layout--reconcile-b3b4-projection (state)
  "Reconcile STATE's frame views with its read-only Pane projection."
  (when-let* ((pane-projection
               (herdr-layout-ui-pane-projection state)))
    (maphash
     (lambda (frame view)
       (herdr-layout--reconcile-b3b4-frame-view
        pane-projection view)
       (let ((engine
              (herdr-layout--space-state-for-frame
               state frame t)))
         (herdr-layout--space-state-sync-projection
          engine frame pane-projection)
         (let ((space-key
                (herdr-layout-frame-view-active-space view))
               (tab-key
                (herdr-layout-frame-view-active-tab-key
                 view
                 (herdr-layout-frame-view-active-space view))))
           (when (and (herdr-layout-space-key-p space-key)
                      (herdr-layout-tab-key-p tab-key))
             (herdr-layout-space-state-set-active-tab
              engine space-key tab-key)))))
     (herdr-layout-ui-frame-views state)))
  state)

(defun herdr-layout--terminal-buffer-by-key (state terminal-key)
  "Return STATE's live Terminal buffer for stable TERMINAL-KEY."
  (let* ((address (plist-get terminal-key :address))
         (terminal (and address
                        (gethash
                         address
                         (herdr-layout-ui-terminals state))))
         (buffer (plist-get terminal :buffer)))
    (and (equal terminal-key (plist-get terminal :terminal-key))
         (buffer-live-p buffer)
         buffer)))

(defun herdr-layout-current-pane-root (layout &optional frame)
  "Return LAYOUT's projected Pane tree root for FRAME's current Tab.
Return nil when FRAME is not active, when no Pane projection is loaded,
or when the current Tab has no projected Pane tree."
  (let* ((frame (or frame (selected-frame)))
         (state (herdr-layout--state layout))
         (view
          (and (frame-live-p frame)
               (herdr-layout-frame-view layout frame)))
         (space-key
          (and view (herdr-layout-frame-view-active-space view)))
         (tab-key
          (and space-key
               (herdr-layout-frame-view-active-tab-key view space-key)))
         (tab
          (and tab-key
               (herdr-layout--pane-projection-tab
                (herdr-layout-ui-pane-projection state)
                tab-key))))
    (plist-get tab :root)))

(defun herdr-layout--empty-workspace-p (pane-projection &optional cached)
  "Whether PANE-PROJECTION contains a loaded workspace with zero Spaces.
CACHED allows the stale sidebar to retain a previously loaded workspace."
  (and (null (plist-get pane-projection :spaces))
       (cl-some
        (lambda (document)
          (and (equal (plist-get document :name) "herdr-app")
               (or (eq (plist-get document :status) 'ready)
                   (and cached (integerp (plist-get document :version))))))
        (plist-get pane-projection :documents))))

(defun herdr-layout-sync-pane-host (layout &optional frame)
  "Reconcile FRAME's Pane Host from LAYOUT's Pane projection.
The passive render is focus-neutral: it never selects a Window and preserves
the existing `focused-pane' when an ordinary file or the minibuffer is
selected.  Return the renderer result with :visible-terminal-keys, or nil
when no active Tab Pane tree is available."
  (let* ((frame (or frame (selected-frame)))
         (state (herdr-layout--state layout))
         (view (herdr-layout-frame-view layout frame))
         (pane-projection
          (herdr-layout-ui-pane-projection state))
         (space-key
          (and view (herdr-layout-frame-view-active-space view)))
         (tab-key
          (and view space-key
               (herdr-layout-frame-view-active-tab-key
                view space-key)))
         (tab
          (and tab-key
               (herdr-layout--pane-projection-tab
                pane-projection tab-key)))
         (root (plist-get tab :root))
         (focused
          (herdr-layout-frame-view-focused-pane view)))
    (when (and view (herdr-layout--active-frame-p frame)
               (herdr-layout--empty-workspace-p pane-projection))
      (herdr-layout-pane-host-reset-frame frame t)
      (let* ((copy (herdr-layout--copy-state state))
             (copy-view (herdr-layout--frame-view copy frame)))
        (setf (herdr-layout-frame-view-pane-host-root copy-view) nil
              (herdr-layout-frame-view-focused-pane copy-view) nil
              (herdr-layout-state layout) copy)))
    (when (and (frame-live-p frame) root
               (equal tab-key
                      (herdr-layout-frame-view-current-tab-key view)))
      (let* ((result
              (herdr-layout-pane-host-render
               frame root
               :terminal-buffer-function
               (lambda (terminal-key)
                 (herdr-layout--terminal-buffer-by-key
                  state terminal-key))))
             (copy (herdr-layout--copy-state state))
             (copy-view (herdr-layout--frame-view copy frame))
             (selected
              (and (window-live-p (plist-get result :selected))
                   (herdr-layout-pane-host-window-pane-key
                    (plist-get result :selected)))))
        (setf
         (herdr-layout-frame-view-pane-host-root copy-view)
         (plist-get result :root)
         ;; Passive rendering may observe a Pane selection, but an ordinary
         ;; file or minibuffer focus never changes the remembered Pane.
         (herdr-layout-frame-view-focused-pane copy-view)
         (or selected focused)
         (herdr-layout-state layout)
         copy)
        (herdr-layout--frame-view-record-focus copy-view)
        (append result
                (list :frame frame
                      :tab-key tab-key
                      :visible-terminal-keys
                      (copy-tree
                       (plist-get result :visible-terminal-keys)
                       t)))))))

(defun herdr-layout--sync-pane-host-all-frames (layout)
  "Synchronize Pane Host and request Terminals for active frames.
Every active frame contributes a batch, including frames whose active Tab
has no Pane Host.  Requests (attach/reattach) remain separate from
`:visible-terminal-keys', which is display state used to decide detach."
  (let (batches)
    (dolist (frame (frame-list))
      (when (and (frame-live-p frame)
                 (herdr-layout--active-frame-p frame))
        (let ((result
               (herdr-layout-sync-pane-host layout frame)))
          (push
           (if result
               (list :frame frame
                     :tab-key (plist-get result :tab-key)
                     :requests
                     (copy-tree
                      (plist-get result :requests)
                      t)
                     :visible-terminal-keys
                     (copy-tree
                      (plist-get result :visible-terminal-keys)
                      t))
             (list :frame frame
                   :tab-key nil
                   :requests nil
                   :visible-terminal-keys nil))
           batches))))
    (setq batches (nreverse batches))
    (when (functionp
           (herdr-layout-pane-host-request-port layout))
      (funcall
       (herdr-layout-pane-host-request-port layout)
       layout batches))
    batches))

(defun herdr-layout-sync-pane-host-resize (layout &optional frame)
  "Publish current Pane Host Terminal size requests for FRAME.
Visible Terminal keys ride along separately from resize requests so a
passive resize batch cannot detach a still-visible active-Tab Terminal."
  (let* ((frame (or frame (selected-frame)))
         (view
          (and (frame-live-p frame)
               (herdr-layout-frame-view layout frame)))
         (space-key
          (and view
               (herdr-layout-frame-view-active-space view)))
         (tab-key
          (and view space-key
               (herdr-layout-frame-view-active-tab-key
                view space-key))))
    (when (and tab-key
               (functionp
                (herdr-layout-pane-host-request-port layout)))
      (funcall
       (herdr-layout-pane-host-request-port layout)
       layout
       (list
        (list :frame frame
              :tab-key tab-key
              :requests
              (herdr-layout-pane-host-resize-requests frame)
              :visible-terminal-keys
              (copy-tree
               (herdr-layout-pane-host-visible-terminal-keys frame)
               t)))))))

(defun herdr-layout--remove-legacy-space-tabs ()
  "Remove legacy Herdr Space tabs while preserving ordinary tabs."
  (let ((removed 0))
    (dolist (frame (frame-list))
      (when (frame-live-p frame)
        (cl-incf removed
                 (herdr-layout-remove-space-tabs frame))
        (when (and (boundp 'tab-bar-mode)
                   (fboundp 'tab-bar-mode)
                   (not
                    (eq :missing
                        (gethash
                         frame
                         herdr-layout--frame-original-tab-bar-mode
                         :missing))))
          (let ((original
                 (gethash
                  frame
                  herdr-layout--frame-original-tab-bar-mode)))
            (tab-bar-mode (if original 1 -1))
            (remhash
             frame
             herdr-layout--frame-original-tab-bar-mode)))))
    removed))

(defun herdr-layout--cleanup-terminal-effects (layout state terminal-id)
  "Return terminal cleanup effects for TERMINAL-ID after STATE update."
  (let ((buffers (herdr-layout--buffers-for-terminal state terminal-id)))
    (when buffers
      (herdr-layout--layout-effects
       layout
       (list (list :kind 'local
                   :handler 'layout/cleanup-terminal
                   :payload (list :terminal-id terminal-id
                                  :buffers buffers)))))))

;; Terminal transitions run on a private reducer snapshot.  Update its
;; projections in place, copying only incoming Session data.
(defun herdr-layout--projection-update-terminal
    (state key record)
  "Update STATE's stored projection with KEY and optional RECORD."
  (let* ((projection
          (or (herdr-layout-ui-projection state)
              (list :projection-version 1)))
         (entries
          (append (herdr-layout--data-get projection "terminals")
                  nil))
         (remaining
          (cl-remove-if
           (lambda (entry)
             (equal key
                    (herdr-layout--data-get entry "key")))
           entries)))
    (when record
      (setq remaining
            (append remaining
                    (list (list :key (copy-tree key t)
                                :record (copy-tree record t))))))
    (setf projection
          (plist-put projection :terminals remaining)
          (herdr-layout-ui-projection state) projection)
    projection))

(defun herdr-layout--agent-key-less-p (left right)
  "Return non-nil when Agent key LEFT sorts before RIGHT."
  (or (string< (or (plist-get left :core-id) "")
               (or (plist-get right :core-id) ""))
      (and (equal (plist-get left :core-id)
                  (plist-get right :core-id))
           (string< (or (plist-get left :address) "")
                    (or (plist-get right :address) "")))))

(defun herdr-layout--projection-update-agent (projection agent present)
  "Return PROJECTION with AGENT added, replaced or removed.
PRESENT nil removes the Agent with AGENT's key.  Agent order follows the
stable Terminal key order used by Session."
  (let* ((projection (or projection
                         (list :projection-version 1)))
         (agents (append (plist-get projection :agents) nil))
         (key (and (listp agent) (plist-get agent :key)))
         (agents (if key
                     (cl-remove-if
                      (lambda (entry)
                        (equal key (plist-get entry :key)))
                      agents)
                   agents)))
    (when (and present key)
      (setq agents
            (append agents (list (copy-tree agent t)))))
    (setq agents
          (sort agents
                (lambda (left right)
                  (herdr-layout--agent-key-less-p
                   (plist-get left :key)
                   (plist-get right :key)))))
    (plist-put projection :agents agents)))

(defun herdr-layout--pane-agent-path (pane-projection key)
  "Return PANE-PROJECTION's path plist for Agent Terminal KEY."
  (cdr (assoc key (plist-get pane-projection :agent-paths))))

(defun herdr-layout--pane-agent-with-path
    (pane-projection agent)
  "Return AGENT with PANE-PROJECTION's path fields attached."
  (let* ((agent (copy-tree agent t))
         (key (plist-get agent :key))
         (path (and key
                    (herdr-layout--pane-agent-path
                     pane-projection key))))
    (dolist (field '(:path :space-key :tab-key :pane-key :display-p))
      (when (and path
                 (not (plist-member agent field)))
        (setq agent
              (plist-put agent field
                         (copy-tree (plist-get path field) t)))))
    agent))

(defun herdr-layout--pane-projection-update-agent
    (pane-projection agent present)
  "Return PANE-PROJECTION with AGENT added, replaced or removed."
  (let* ((agents (append (plist-get pane-projection :agents) nil))
         (key (and (listp agent) (plist-get agent :key)))
         (agents (if key
                     (cl-remove-if
                      (lambda (entry)
                        (equal key (plist-get entry :key)))
                      agents)
                   agents)))
    (when (and present key)
      (setq agents
            (append agents
                    (list
                     (herdr-layout--pane-agent-with-path
                      pane-projection agent)))))
    (setq agents
          (sort agents
                (lambda (left right)
                  (herdr-layout--agent-key-less-p
                   (plist-get left :key)
                   (plist-get right :key)))))
    (plist-put pane-projection :agents agents)))

(defun herdr-layout--update-pane-titles (projection key record)
  "Update sidebar descriptors for KEY in PROJECTION from RECORD.
Return all matching Panes, including those in folded Tabs."
  (let ((title (plist-get record :title))
        panes)
    (dolist (space (plist-get projection :spaces))
      (dolist (tab (plist-get space :tabs))
        (dolist (pane (plist-get tab :panes))
          (when (equal key (plist-get pane :terminal-key))
            (setf (plist-get pane :display-title)
                  (or (plist-get pane :title)
                      (and (herdr-layout--nonempty-string-p title) title)
                      (plist-get record :name)))
            (push pane panes)))))
    panes))

(defun herdr-layout--apply-terminal-transition
    (layout state event)
  "Apply one narrow Session Terminal transition EVENT to STATE."
  (let* ((context (plist-get event :context))
         (data (plist-get event :payload))
         (transition
          (herdr-layout--data-get data "transition"))
         (address
          (herdr-layout--data-get data "terminal"))
         (key
          (or (herdr-layout--data-get data "key")
              (herdr-layout--data-get transition "key")))
         (kind
          (and transition
               (herdr-layout--symbol
                (herdr-layout--data-get transition "kind"))))
         (seq
          (or (herdr-layout--data-get data "seq")
              (herdr-layout--data-get transition "seq")))
         (record
          (herdr-layout--data-get data "record"))
         (terminal
          (and (herdr-layout--nonempty-string-p address)
               (gethash address
                        (herdr-layout-ui-terminals state)))))
    (cond
     ((not (herdr-layout--generation-valid-p state context))
      (cons
       (herdr-layout--mark-stale state 'terminal-generation address)
       nil))
     ((not (and (herdr-layout--nonempty-string-p address)
                (and (symbolp kind) kind)
                key))
      (setf (herdr-layout-ui-last-transition state)
            (list :kind 'ignored-terminal-transition :event event))
      (cons state (herdr-layout--sync-effects layout state)))
     ((and (integerp seq)
           (< seq (herdr-layout-ui-session-seq state)))
      (cons
       (herdr-layout--mark-stale state 'terminal-event-seq address)
       nil))
     ((and (integerp seq)
           terminal
           (integerp (plist-get terminal :last-seq))
           (<= seq (plist-get terminal :last-seq)))
      (cons
       (herdr-layout--mark-stale state 'terminal-seq address)
       nil))
     (t
      (herdr-layout--commit-generation-scope state context)
      (let ((effects nil)
            (refresh-kind kind)
            normalized)
        (if record
            (progn
              (setq record (plist-put record :key key))
              (setq normalized
                    (herdr-layout--normalize-terminal
                     record terminal))
              (setq normalized
                    (plist-put normalized :last-seq seq))
              (puthash address normalized
                       (herdr-layout-ui-terminals state)))
          (remhash address (herdr-layout-ui-terminals state)))
        (when (or (null record)
                  (eq (plist-get normalized :state) 'ended))
          (setq effects
                (herdr-layout--cleanup-terminal-effects
                 layout state address))
          (let (remove)
            (maphash
             (lambda (window mapping)
               (when (equal
                      (plist-get mapping :terminal-id)
                      address)
                 (push window remove)))
             (herdr-layout-ui-windows state))
            (dolist (window remove)
              (remhash window
                       (herdr-layout-ui-windows state))))
          (when normalized
            (puthash
             address
             (plist-put normalized :buffer nil)
             (herdr-layout-ui-terminals state))))
        (let ((projection
               (herdr-layout--projection-update-terminal
                state key normalized)))
          (when (plist-member data :references)
            (setf projection
                  (plist-put
                   projection :references
                   (copy-tree
                    (plist-get data :references)
                    t))))
          (setf (herdr-layout-ui-projection state) projection))
        (let* ((agent (plist-get data :agent))
               (agent-present (plist-get data :agent-present))
               (agent-key (or (and (listp agent)
                                   (plist-get agent :key))
                              key))
               (agent (if (and (listp agent)
                               (plist-get agent :key))
                          agent
                        (and agent-key (list :key agent-key))))
               (projection (herdr-layout-ui-projection state)))
          ;; A title event can also change any Agent field.  Only patch
          ;; rows if replacing the title explains the entire difference.
          (when (eq kind 'title)
            (let ((old (cl-find agent-key (plist-get projection :agents)
                                :key (lambda (item) (plist-get item :key))
                                :test #'equal)))
              (unless (equal (and agent-present agent)
                             (and old (plist-put (copy-sequence old) :title
                                                 (plist-get agent :title))))
                (setq refresh-kind 'status))))
          (when (listp projection)
            (setf (herdr-layout-ui-projection state)
                  (herdr-layout--projection-update-agent
                   projection agent agent-present)))
          (when (herdr-layout-ui-pane-projection state)
            (setf (herdr-layout-ui-pane-projection state)
                  (herdr-layout--pane-projection-update-agent
                   (herdr-layout-ui-pane-projection state)
                   agent agent-present))))
        (when (integerp seq)
          (setf (herdr-layout-ui-session-seq state) seq))
        (setf (herdr-layout-ui-last-transition state)
              (list :kind kind
                    :terminal address
                    :seq seq))
        (if (and (memq kind '(title status turn))
                 (herdr-layout-ui-pane-projection state)
                 (equal (plist-get terminal :terminal-key) key)
                 (eq (plist-get terminal :state) 'live)
                 (eq (plist-get normalized :state) 'live)
                 (equal (plist-get terminal :display-cwd)
                        (plist-get normalized :display-cwd)))
            (let ((panes (herdr-layout--update-pane-titles
                          (herdr-layout-ui-pane-projection state) key record)))
              (cons state
                    (herdr-layout--layout-effects
                     layout
                     (list (list :kind 'local :handler 'layout/sync-side-window
                                 :payload (list :terminal-key key :kind refresh-kind
                                                :panes panes
                                                :title (plist-get record :title)))))))
          (herdr-layout--align-tree state)
          (cons state
                (append effects
                        (herdr-layout--sync-effects layout state)))))))))

(defun herdr-layout--projection-document
    (projection machine name &optional machine-id)
  "Return PROJECTION's entry for MACHINE and NAME under the same MACHINE-ID."
  (cl-find-if
   (lambda (document)
     (and
      (or (null machine) (null machine-id)
          (equal machine-id (herdr-layout--data-get document "machine-id")))
      (equal
       machine (herdr-layout--data-get document "machine"))
      (equal
       name (herdr-layout--data-get document "name"))))
   (append (herdr-layout--data-get projection "documents")
           nil)))

(defun herdr-layout--projection-update-document
    (state data &optional include-shared-model)
  "Merge narrow document DATA into STATE's Session projection.
INCLUDE-SHARED-MODEL replaces the normalized model for loaded updates."
  (let* ((projection
          (or (copy-tree
               (herdr-layout-ui-projection state) t)
              (list :projection-version 1)))
         (machine (herdr-layout--data-get data "machine"))
         (name (herdr-layout--data-get data "name"))
         (documents
          (append (herdr-layout--data-get projection "documents")
                  nil))
         (existing
          (herdr-layout--projection-document
           projection machine name (herdr-layout--data-get data "machine-id")))
         (document (copy-tree (or existing data) t)))
    (cl-remf document :references)
    (dolist (key
             '("machine" "machine-id" "name" "status"
               "version" "dirty" "loading" "error" "seq"))
      (let ((keyword (intern (concat ":" key)))
            (cell
             (and (herdr-layout--json-object-p data)
                  (assoc-string key data))))
        (when (or (plist-member data keyword) cell)
          (setq document
                (plist-put
                 document keyword
                 (copy-tree
                  (if cell
                      (cdr cell)
                    (plist-get data keyword))
                  t))))))
    (when include-shared-model
      (setq document
            (plist-put
             document :shared-model
             (copy-tree
              (herdr-layout--data-get data "shared-model")
              t))))
    (setq documents
          (append
           (cl-remove-if
            (lambda (item)
              (and
               (equal
                machine
                (herdr-layout--data-get item "machine"))
               (equal
                name
                (herdr-layout--data-get item "name"))))
            documents)
           (list document)))
    (setq projection
          (plist-put projection :documents documents))
    (when (plist-member data :references)
      (setq projection
            (plist-put
             projection :references
             (copy-tree
              (plist-get data :references)
              t))))
    (setf (herdr-layout-ui-projection state) projection)
    projection))

(defun herdr-layout--apply-document-notification
    (layout state event loadedp)
  "Apply one narrow Session document EVENT to STATE.
LOADEDP replaces the shared model; otherwise only state metadata changes."
  (let* ((context (plist-get event :context))
         (data (plist-get event :payload))
         (projection
          (or (herdr-layout-ui-projection state)
              (list :projection-version 1)))
         (machine (herdr-layout--data-get data "machine"))
         (name (herdr-layout--data-get data "name"))
         (existing
          (herdr-layout--projection-document
           projection machine name (herdr-layout--data-get data "machine-id")))
         (incoming-version
          (herdr-layout--data-get data "version"))
         (existing-version
          (herdr-layout--data-get existing "version"))
         (seq (herdr-layout--data-get data "seq")))
    (cond
     ((not (herdr-layout--generation-valid-p state context))
      (cons
       (herdr-layout--mark-stale
        state 'document-generation name)
       nil))
     ((and (integerp seq)
           (< seq (herdr-layout-ui-session-seq state)))
      (cons
       (herdr-layout--mark-stale
        state 'document-event-seq name)
       nil))
     ((and (integerp incoming-version)
           (integerp existing-version)
           (< incoming-version existing-version))
      (cons
       (herdr-layout--mark-stale
        state 'document-version name)
       nil))
     (t
      ;; A subscription snapshot contains terminals and cached documents.
      ;; Only the local layout loaded for that subscription ends recovery.
      (when (and loadedp (null machine) (equal name "herdr-app")
                 (not (plist-get data :from-write))
                 (eq (plist-get data :status) 'ready)
                 (eq (herdr-layout-ui-connection-state state) 'recovering)
                 (equal (plist-get context :connection-generation)
                        (herdr-layout-ui-connection-generation state))
                 (equal (plist-get context :subscription-epoch)
                        (herdr-layout-ui-subscription-epoch state)))
        (setf (herdr-layout-ui-connection-state state) 'ready))
      (herdr-layout--commit-generation-scope state context)
      (herdr-layout--projection-update-document
       state data loadedp)
      (when (plist-member data :pane-projection)
        (setf (herdr-layout-ui-pane-projection state)
              (copy-tree
               (plist-get data :pane-projection)
               t)))
      (when (and (integerp seq)
                 (> seq (herdr-layout-ui-session-seq state)))
        (setf (herdr-layout-ui-session-seq state) seq))
      (setf (herdr-layout-ui-last-transition state)
            (list :kind
                  (if loadedp 'document-loaded
                    'document-state)
                  :machine machine
                  :name name
                  :version incoming-version
                  :seq seq))
      (let* ((scope (list :machine machine :name name))
             (reconciled
              (if (herdr-layout-ui-pane-projection state)
                  (cons
                   (herdr-layout--reconcile-b3b4-projection state)
                   (herdr-layout--reconcile-pane-space-transactions
                    state loadedp scope))
                (herdr-layout--reconcile-space-tabs state loadedp scope)))
             (state (car reconciled))
             (effects
              (append (cdr reconciled)
                      (herdr-layout--sync-effects
                       layout state))))
        (cons state effects))))))

(defun herdr-layout--apply-bridge-lifecycle
    (layout state event)
  "Apply bridge lifecycle EVENT to STATE for LAYOUT."
  (let* ((context (plist-get event :context))
         (body (plist-get event :payload))
         (terminal-id
          (or (herdr-layout--data-get body "terminal-id")
              (and context (plist-get context :terminal-id))))
         (identity
          (or (herdr-layout--data-get body "terminal-identity")
              (and context
                   (plist-get context :terminal-identity))))
         (epoch (and context
                     (plist-get context :attach-epoch)))
         (operation
          (herdr-layout--symbol
           (herdr-layout--data-get body "operation")))
         (bridge-state
          (herdr-layout--symbol
           (herdr-layout--data-get body "state") 'attached))
         (terminal
          (and terminal-id
               (gethash terminal-id
                        (herdr-layout-ui-terminals state)))))
    (cond
     ((not (herdr-layout--generation-valid-p state context))
      (cons (herdr-layout--mark-stale
             state 'bridge-generation terminal-id)
            nil))
     ((and (integerp epoch)
           terminal
           (integerp (plist-get terminal :attach-epoch))
           (< epoch (plist-get terminal :attach-epoch)))
      (cons (herdr-layout--mark-stale
             state 'attach-epoch terminal-id)
            nil))
     ((and identity terminal
           (plist-get terminal :identity)
           (not (equal identity (plist-get terminal :identity))))
      (cons (herdr-layout--mark-stale
             state 'bridge-identity terminal-id)
            nil))
     ((not (herdr-layout--nonempty-string-p terminal-id))
      (cons state (herdr-layout--sync-effects layout state)))
     (t
      (let* ((terminal
              (or terminal
                  (list :address terminal-id
                        :identity (or identity terminal-id)
                        :state 'live
                        :last-seq 0
                        :attach-epoch 0
                        :connection-generation 0)))
             (terminal
              (plist-put
               (plist-put
                (plist-put terminal :bridge-state bridge-state)
                :state
                (pcase bridge-state
                  ('detached 'detached)
                  ('lost 'lost)
                  ('ended 'ended)
                  (_ 'live)))
               :attach-epoch
               (or epoch (plist-get terminal :attach-epoch) 0)))
             (terminal
              (plist-put terminal :identity
                         (or identity
                             (plist-get terminal :identity)
                             terminal-id)))
             (effects nil))
        (when (or (eq operation 'ended)
                  (eq bridge-state 'ended))
          (setq terminal (plist-put terminal :state 'ended))
          (puthash terminal-id terminal
                   (herdr-layout-ui-terminals state))
          (setq effects
                (herdr-layout--cleanup-terminal-effects
                 layout state terminal-id))
          (let (remove)
            (maphash
             (lambda (window mapping)
               (when (equal
                      (plist-get mapping :terminal-id)
                      terminal-id)
                 (push window remove)))
             (herdr-layout-ui-windows state))
            (dolist (window remove)
              (remhash window
                       (herdr-layout-ui-windows state))))
          (setq terminal (plist-put terminal :buffer nil)))
        (puthash terminal-id terminal
                 (herdr-layout-ui-terminals state))
        (setf (herdr-layout-ui-last-transition state)
              (list :kind operation
                    :terminal terminal-id
                    :state bridge-state
                    :attach-epoch epoch))
        (herdr-layout--align-tree state)
        (cons state
              (append effects
                      (herdr-layout--sync-effects layout state))))))))

(defun herdr-layout--apply-connection-lost
    (layout state data &optional context)
  "Mark STATE's connection lost from DATA without closing terminal views."
  (if (not (herdr-layout--generation-valid-p state context))
      (cons (herdr-layout--mark-stale
             state 'connection-lost-generation)
            nil)
    (herdr-layout--commit-generation-scope state context)
    (setf (herdr-layout-ui-connection-state state) 'lost
          (herdr-layout-ui-last-transition state)
          (list :kind 'connection-lost
                :reason (herdr-layout--data-get data "reason")
                :connection-generation
                (herdr-layout--data-get
                 data "connection-generation")))
    (cons state (herdr-layout--sync-effects layout state))))

(defun herdr-layout--apply-session-notification
    (layout state event)
  "Apply Session notification EVENT to STATE for LAYOUT."
  (let* ((body (plist-get event :payload))
         (notification-type
          (herdr-layout--symbol
           (herdr-layout--data-get body "notification-type")))
         (data (or (herdr-layout--data-get body "data")
                   (list)))
         (context (plist-get event :context)))
    (pcase notification-type
      ('session-projection
       (herdr-layout--apply-projection layout state data))
      ('session-terminal-transition
       (herdr-layout--apply-terminal-transition
        layout state
        (list :payload data :context context)))
      ('session-document-state
       (herdr-layout--apply-document-notification
        layout state
        (list :payload data :context context)
        nil))
      ('session-document-loaded
       (herdr-layout--apply-document-notification
        layout state
        (list :payload data :context context)
        t))
      ('bridge-lifecycle
       (herdr-layout--apply-bridge-lifecycle
        layout state
        (list :payload data :context context)))
      ('connection-lost
       (herdr-layout--apply-connection-lost
        layout state data context))
      (_
       (setf (herdr-layout-ui-last-transition state)
             (list :kind 'ignored-notification
                   :notification-type notification-type))
       (cons state nil)))))

(defun herdr-layout--window-descriptor-from-payload (state payload)
  "Return a concrete window descriptor from PAYLOAD and STATE."
  (let* ((frame (or (plist-get payload :frame)
                    (selected-frame)))
         (window (or (plist-get payload :window)
                     (frame-selected-window frame))))
    (herdr-layout--window-descriptor state frame window)))

(defun herdr-layout--apply-focus (layout state event)
  "Apply layout/focus EVENT to STATE for LAYOUT."
  (let* ((context (plist-get event :context))
         (body (plist-get event :payload))
         (frame (or (plist-get body :frame)
                    (selected-frame)))
         (descriptors (herdr-layout--data-get body "windows"))
         (descriptors (append descriptors nil))
         (selected (or (plist-get body :window)
                       (frame-selected-window frame)))
         (wanted (herdr-layout--empty-hash #'eq))
         selected-descriptor)
    (unless descriptors
      (setq descriptors
            (list
             (herdr-layout--window-descriptor-from-payload
              state body))))
    (dolist (descriptor descriptors)
      (let* ((window (plist-get descriptor :window))
             (descriptor
              (if (and window (not (plist-get descriptor :role)))
                  (herdr-layout--window-descriptor
                   state frame window)
                descriptor))
             (descriptor (copy-sequence descriptor)))
        (setq descriptor (plist-put descriptor :frame frame))
        (puthash window descriptor wanted)
        (when (eq window selected)
          (setq selected-descriptor descriptor))))
    (let (remove)
      (maphash
       (lambda (window mapping)
         (when (and (eq (plist-get mapping :frame) frame)
                    (not (gethash window wanted)))
           (push window remove)))
       (herdr-layout-ui-windows state))
      (dolist (window remove)
        (remhash window (herdr-layout-ui-windows state))))
    (maphash
     (lambda (window descriptor)
       (puthash window descriptor
                (herdr-layout-ui-windows state)))
     wanted)
    (unless selected-descriptor
      (setq selected-descriptor
            (or (gethash selected wanted)
                (herdr-layout--window-descriptor
                 state frame selected))))
    (when-let* ((view
                 (gethash
                  frame
                  (herdr-layout-ui-frame-views state)))
                (pane-key
                 (and (window-live-p selected)
                      (herdr-layout-pane-host-window-pane-key
                       selected))))
      (setf (herdr-layout-frame-view-focused-pane view)
            (copy-tree pane-key t))
      (herdr-layout--frame-view-record-focus view))
    (setf (herdr-layout-ui-focus state)
          (herdr-layout--focus-from-descriptor selected-descriptor)
          (herdr-layout-ui-last-transition state)
          (list :kind 'focus
                :frame frame
                :window selected
                :role (plist-get selected-descriptor :role)
                :terminal (plist-get selected-descriptor :terminal-id)
                :layout-generation
                (and context
                     (plist-get context :layout-generation))))
    (let ((tree (herdr-layout-ui-tree state)))
      (when (eq (plist-get selected-descriptor :role) 'tree)
        (setf tree (plist-put tree :visible t)
              (herdr-layout-ui-tree state) tree)))
    (puthash frame
             (list :active t
                   :window-count (hash-table-count wanted)
                   :layout-generation 1)
             (herdr-layout-ui-frames state))
    (when (gethash frame (herdr-layout-ui-frame-views state))
      (herdr-layout--sync-frame-view-selection state frame))
    (herdr-layout--align-tree state)
    (cons state (herdr-layout--sync-effects layout state))))

(defun herdr-layout-perform-b3b4-switch
    (layout frame space-key tab-key &optional pane-key)
  "Switch LAYOUT on FRAME to SPACE-KEY/TAB-KEY and focus PANE-KEY."
  (unless (frame-live-p frame)
    (signal 'herdr-layout-error
            (list "Cannot switch a dead Layout frame" frame)))
  (let* ((state (herdr-layout--copy-state
                 (herdr-layout--state layout)))
         (view (herdr-layout--frame-view state frame))
         (engine
          (herdr-layout--space-state-for-frame state frame t))
         (from-space
          (herdr-layout-frame-view-active-space view))
         (from-tab
          (herdr-layout-frame-view-active-tab-key
           view from-space))
         (same-tab
          (and (equal from-space space-key)
               (equal from-tab tab-key))))
    (cond
     ((null
       (herdr-layout-space-state-tab-workspace
        engine space-key tab-key))
      (signal 'herdr-layout-error
              (list "Target Tab has no Layout workspace"
                    space-key tab-key)))
     (same-tab nil)
     (t
      (herdr-layout-space-state-switch
       engine frame space-key tab-key)))
    (herdr-layout--frame-view-space-tab-put
     view space-key tab-key)
    (setf
     (herdr-layout-frame-view-active-space view)
     (copy-tree space-key t)
     (herdr-layout-frame-view-current-tab-key view)
     (copy-tree tab-key t)
     (herdr-layout-frame-view-focused-pane view)
     (if pane-key
         (copy-tree pane-key t)
       (herdr-layout-frame-view-focused-pane view))
     (herdr-layout-state layout)
     state
     (herdr-layout-ui-last-transition state)
     (list :kind 'b3b4-switch
           :frame frame
           :from-space from-space
           :from-tab from-tab
           :space-key (copy-tree space-key t)
           :tab-key (copy-tree tab-key t)
           :pane-key (copy-tree pane-key t)))
    (herdr-layout--frame-view-record-focus view)
    ;; Render passively first, then perform the one explicit selection the
    ;; interaction asked for.  A switch without PANE-KEY leaves whatever the
    ;; Space-state transaction restored selected.
    (herdr-layout-sync-pane-host layout frame)
    (when (and pane-key
               (herdr-layout-pane-host-focus-pane
                frame pane-key))
      (herdr-layout-sync-pane-host layout frame))
    (herdr-layout-side-window-sync-frame layout frame)
    view))

(defun herdr-layout--apply-interaction-intent (layout state event)
  "Apply one Side Window interaction EVENT to LAYOUT state.
This is the immediate focus/selection reducer.  The Space-state transaction
layer captures and restores the old and target Herdr-managed subtrees around it."
  (let* ((body (plist-get event :payload))
         (frame (or (plist-get body :frame)
                    (selected-frame)))
         (kind (plist-get body :kind))
         (view (and (frame-live-p frame)
                    (herdr-layout--frame-view state frame)))
         target-space target-tab target-pane)
    (unless view
      (signal 'herdr-layout-error
              (list "Side Window interaction has no frame-view"
                    frame body)))
    (pcase kind
      ('space
       (setq target-space (or (plist-get body :key)
                              (plist-get body :space-key))))
      ('tab
       (setq target-space (plist-get body :space-key)
             target-tab (or (plist-get body :key)
                            (plist-get body :tab-key))))
      ('pane
       (setq target-space (plist-get body :space-key)
             target-tab (plist-get body :tab-key)
             target-pane (or (plist-get body :pane-key)
                             (plist-get body :key))))
      ('agent
       (let* ((terminal-key (plist-get body :key))
              (path
               (cdr
                (assoc terminal-key
                       (plist-get
                        (herdr-layout-ui-pane-projection state)
                        :agent-paths)))))
         (setq target-space (plist-get path :space-key)
               target-tab (plist-get path :tab-key)
               target-pane (plist-get path :pane-key))))
      (_
       (signal 'herdr-layout-error
               (list "Unknown Side Window interaction kind" kind))))
    (unless (herdr-layout-space-key-p target-space)
      (signal 'herdr-layout-error
              (list "Interaction has an invalid Space key"
                    target-space body)))
    (unless target-tab
      (setq target-tab
            (herdr-layout-frame-view-active-tab-key
             view target-space)))
    (unless (herdr-layout-tab-key-p target-tab)
      (let* ((space
              (herdr-layout--pane-projection-space
               (herdr-layout-ui-pane-projection state)
               target-space))
             (first (car (plist-get space :tabs))))
        (setq target-tab (plist-get first :tab-key))))
    (setf (herdr-layout-ui-last-transition state)
          (list :kind 'interaction-intent
                :interaction kind
                :space-key (copy-tree target-space t)
                :tab-key (copy-tree target-tab t)
                :pane-key (copy-tree target-pane t)))
    (cons
     state
     (herdr-layout--layout-effects
      layout
      (list
       (list :kind 'local
             :handler 'layout/b3b4-switch
             :payload
             (list :frame frame
                   :space-key (copy-tree target-space t)
                   :tab-key (copy-tree target-tab t)
                   :pane-key (copy-tree target-pane t))))))))

;;; Space create/close transactions

(defun herdr-layout--space-transaction-effect (operation payload)
  "Return the typed `layout/space-transaction' effect for OPERATION."
  (list :kind 'local
        :handler 'layout/space-transaction
        :payload (plist-put (copy-sequence payload)
                            :operation operation)))

(defun herdr-layout--projection-document-by-machine-id
    (projection machine-id)
  "Return PROJECTION's document entry with MACHINE-ID, or nil."
  (cl-find-if
   (lambda (document)
     (equal machine-id
            (herdr-layout--data-get document "machine-id")))
   (append
    (herdr-layout--data-get projection "documents")
    nil)))

(defun herdr-layout--projection-herdr-app-document-by-machine-id
    (projection machine-id)
  "Return PROJECTION's Herdr App document for MACHINE-ID, or nil."
  (cl-find-if
   (lambda (document)
     (and
      (herdr-layout--herdr-app-document-p document)
      (equal machine-id
             (herdr-layout--data-get
              document "machine-id"))))
   (append
    (herdr-layout--data-get projection "documents")
    nil)))

(defun herdr-layout--ignored-space-intent (state reason body)
  "Record an ignored Space intent on STATE and return a no-op result."
  (setf (herdr-layout-ui-last-transition state)
        (list :kind 'ignored-space-intent
              :reason reason
              :operation (plist-get body :operation)
              :space-id (plist-get body :space-id)))
  (cons state nil))

(defun herdr-layout--apply-space-intent (state event)
  "Apply one `layout/space-intent' EVENT to STATE for LAYOUT.
Operations are `create', `cancel' and `close'.  Pending markers make the
asynchronous document transaction atomic: tabs are only added or
removed after the document confirms the change, and a failed document
write leaves the tab-bar untouched."
  (let* ((body (plist-get event :payload))
         (frame (plist-get body :frame))
         (operation (plist-get body :operation))
         (machine-id (plist-get body :machine-id))
         (space-id (plist-get body :space-id))
         (view (and (frame-live-p frame)
                    (herdr-layout--frame-view state frame))))
    (unless view
      (signal 'herdr-layout-error
              (list "Space intent has no frame-view" frame body)))
    (pcase operation
      ('create
       (if (herdr-layout-frame-view-pending-space-create view)
           (herdr-layout--ignored-space-intent
            state 'create-pending body)
         (setf (herdr-layout-frame-view-pending-space-create view)
               (list :machine (plist-get body :machine)
                     :machine-id machine-id
                     :document-name
                     (or (plist-get body :document-name)
                         "herdr-app")
                     :space-id space-id
                     :name (plist-get body :name)
                     :folder (plist-get body :folder)
                     :tab-id (plist-get body :tab-id)
                     :tab-name (plist-get body :tab-name)
                     :version (plist-get body :version)
                     :after-version nil
                     :phase 'awaiting-document
                     :deadline
                     (+ (float-time)
                        herdr-layout-space-create-recovery-delay)
                     :recovery-in-flight nil
                     :terminal-address
                     (plist-get body :terminal-address))
               (herdr-layout-ui-last-transition state)
               (list :kind 'space-create-intent
                     :machine-id machine-id
                     :space-id space-id))
         (herdr-layout--reconcile-space-tabs
          state)))
      ('cancel
       (let ((pending
              (herdr-layout-frame-view-pending-space-create view)))
         (if (and pending
                  (equal machine-id
                         (plist-get pending :machine-id))
                  (equal space-id
                         (plist-get pending :space-id)))
             (progn
               (setf (herdr-layout-frame-view-pending-space-create view)
                     nil
                     (herdr-layout-ui-last-transition state)
                     (list :kind 'space-create-cancel
                           :machine-id machine-id
                           :space-id space-id))
               (let ((terminal-address
                      (plist-get pending :terminal-address)))
                 (cons state
                       (and terminal-address
                            (list
                             (herdr-layout--space-transaction-effect
                              'create-failed
                              (list
                               :frame frame
                               :machine-id machine-id
                               :space-id space-id
                               :terminal-address
                               terminal-address)))))))
           (herdr-layout--ignored-space-intent
            state 'cancel-without-pending body))))
      ('close
       (if (herdr-layout-frame-view-pending-space-close view)
           (herdr-layout--ignored-space-intent
            state 'close-pending body)
         (setf (herdr-layout-frame-view-pending-space-close view)
               (list :machine (plist-get body :machine)
                     :machine-id machine-id
                     :space-id space-id
                     :name (plist-get body :name)
                     :folder (plist-get body :folder)
                     :version (plist-get body :version)
                     :terminal-addresses
                     (copy-tree
                      (plist-get body :terminal-addresses)
                      t))
               (herdr-layout-ui-last-transition state)
               (list :kind 'space-close-intent
                     :machine-id machine-id
                     :space-id space-id))
         (cons state
               (list
                (herdr-layout--space-transaction-effect
                 'close-commit
                 (list
                  :frame frame
                  :machine (plist-get body :machine)
                  :machine-id machine-id
                  :space-id space-id
                  :version (plist-get body :version)))))))
      (_
       (herdr-layout--ignored-space-intent
        state 'unknown-operation body)))))

(defun herdr-layout--space-entry-matches-key-p (entry space-key)
  "Return non-nil when ENTRY is the Space identified by SPACE-KEY."
  (and entry
       space-key
       (equal (plist-get entry :machine-id)
              (plist-get space-key :machine-id))
       (equal (plist-get entry :space-id)
              (plist-get space-key :space-id))))

(defun herdr-layout--space-entry-complete-p (entry pending)
  "Return non-nil when ENTRY holds PENDING's Tab and Terminal reference."
  (let* ((tab
          (cl-find-if
           (lambda (candidate)
             (equal (plist-get pending :tab-id)
                    (plist-get candidate :tab-id)))
           (plist-get entry :tabs)))
         (terminal-address (plist-get pending :terminal-address)))
    (and tab
         (stringp terminal-address)
         (cl-find-if
          (lambda (pane)
            (let ((content (plist-get pane :content)))
              (and (eq (plist-get content :type) 'terminal)
                   (equal terminal-address
                          (plist-get content :terminal)))))
          (plist-get tab :panes)))))

(defun herdr-layout--reconcile-space-active-tabs (view entries)
  "Keep VIEW's active Herdr Tabs valid against authoritative ENTRIES.
Preserve an existing active Tab while it remains in document order.
Otherwise select the first remaining Tab, or clear the mapping when the
Space has no Tabs."
  (dolist (entry entries)
    (let* ((machine-id (plist-get entry :machine-id))
           (space-id (plist-get entry :space-id))
           (space-key
            (herdr-layout-space-key machine-id space-id))
           (tabs (plist-get entry :tabs))
           (tab-keys
            (mapcar
             (lambda (tab)
               (herdr-layout-tab-key
                machine-id space-id (plist-get tab :tab-id)))
             tabs))
           (active-tab-key
            (herdr-layout-frame-view-active-tab-key
             view space-key)))
      (unless (member active-tab-key tab-keys)
        (if tab-keys
            (herdr-layout--frame-view-space-tab-put
             view space-key (car tab-keys))
          (herdr-layout--frame-view-space-tab-remove
           view space-key))))))

(defun herdr-layout--space-display-name (name)
  "Return safe Space display NAME."
  (if (and (stringp name)
           (not (string-empty-p name)))
      name
    "Space"))

(defun herdr-layout--space-transaction-document (projection pending)
  "Read the Space key and document facts for PENDING from PROJECTION."
  (let* ((machine-id (plist-get pending :machine-id))
         (space-id (plist-get pending :space-id))
         (document (herdr-layout--projection-document-by-machine-id
                    projection machine-id)))
    (list machine-id space-id document
          (herdr-layout--symbol (herdr-layout--data-get document "status"))
          (herdr-layout--data-get document "version"))))

(defun herdr-layout--resolve-space-create
    (projection frame view authoritative-p scope)
  "Resolve VIEW's pending Space create against PROJECTION.
Only an AUTHORITATIVE-P publication can decide success or failure.
SCOPE, when present, restricts the decision to one document."
  (when-let* ((pending (and projection
                            (herdr-layout-frame-view-pending-space-create view)))
              ((or (null scope)
                   (and (equal (plist-get pending :machine)
                               (plist-get scope :machine))
                        (equal (or (plist-get pending :document-name) "herdr-app")
                               (plist-get scope :name))))))
    (pcase-let* ((`(,machine-id ,space-id ,document ,status ,version)
                  (herdr-layout--space-transaction-document projection pending))
                 (space-key (herdr-layout-space-key machine-id space-id))
                 (previous-version (plist-get pending :version))
                 (version-advanced-p (and (integerp version)
                                          (integerp previous-version)
                                          (> version previous-version)))
                 (recovery-p (plist-get pending :recovery-in-flight))
                 (entry (herdr-layout--space-entry space-key projection)))
      (when (and scope authoritative-p document)
        (setf (herdr-layout-frame-view-pending-space-create view)
              (plist-put (copy-sequence pending) :recovery-in-flight nil)))
      (cond
       ((and authoritative-p entry
             (herdr-layout--space-entry-complete-p entry pending))
        (setf (herdr-layout-frame-view-pending-space-create view) nil)
        (list :space-key space-key
              :tab-key (herdr-layout-tab-key
                        machine-id space-id (plist-get pending :tab-id))
              :name (plist-get pending :name)))
       ((and authoritative-p
             (or (and scope (memq status '(conflict error)))
                 (and (eq status 'ready)
                      (or version-advanced-p
                          (and recovery-p (integerp version)
                               (equal version previous-version))))))
        (setf (herdr-layout-frame-view-pending-space-create view) nil)
        (list :effect
              (herdr-layout--space-transaction-effect
               'create-failed
               (list :frame frame :machine-id machine-id :space-id space-id
                     :terminal-address (plist-get pending :terminal-address)))))
       ((and (not authoritative-p) (eq status 'ready) version-advanced-p)
        (setf (herdr-layout-frame-view-pending-space-create view)
              (plist-put (copy-sequence pending) :after-version version))
        nil)))))

(defun herdr-layout--resolve-space-close (projection frame view &optional scope)
  "Resolve VIEW's pending Space close against PROJECTION and optional SCOPE."
  (when-let* ((pending (and projection
                            (herdr-layout-frame-view-pending-space-close view)))
              ((or (null scope)
                   (and (equal (plist-get pending :machine)
                               (plist-get scope :machine))
                        (equal (plist-get scope :name) "herdr-app")))))
    (pcase-let* ((`(,machine-id ,space-id ,_document ,status ,version)
                  (herdr-layout--space-transaction-document projection pending))
                 (space-key (herdr-layout-space-key machine-id space-id)))
      (cond
       ((and (eq status 'ready)
             (integerp version)
             (integerp (plist-get pending :version))
             (> version (plist-get pending :version))
             (not (herdr-layout--space-entry space-key projection)))
        (setf (herdr-layout-frame-view-pending-space-close view) nil)
        (herdr-layout--frame-view-space-tab-remove view space-key)
        (when (equal space-key (herdr-layout-frame-view-active-space view))
          (setf (herdr-layout-frame-view-active-space view) nil))
        (herdr-layout--frame-view-recent-insert
         view (plist-get pending :name) (plist-get pending :folder))
        (list :space-key space-key
              :effect
              (herdr-layout--space-transaction-effect
               'space-closed
               (list :frame frame :machine-id machine-id :space-id space-id
                     :terminal-addresses
                     (copy-tree (plist-get pending :terminal-addresses) t)))))
       ((memq status '(conflict error unavailable))
        (setf (herdr-layout-frame-view-pending-space-close view) nil))))))

(defun herdr-layout--reconcile-pane-space-transactions (state authoritative-p scope)
  "Return pending Space transaction effects for pane-aware STATE."
  (let ((projection (herdr-layout-ui-projection state))
        effects)
    (maphash
     (lambda (frame view)
       (when-let* ((result (herdr-layout--resolve-space-create
                            projection frame view authoritative-p scope)))
         (push (or (plist-get result :effect)
                   (list :kind 'local
                         :handler 'layout/b3b4-switch
                         :payload (list :frame frame
                                        :space-key (plist-get result :space-key)
                                        :tab-key (plist-get result :tab-key))))
               effects))
       (when-let* ((result
                    (herdr-layout--resolve-space-close projection frame view scope)))
         (push (plist-get result :effect) effects)))
     (herdr-layout-ui-frame-views state))
    (nreverse effects)))

(defun herdr-layout--reconcile-frame-view
    (state frame view &optional model-authoritative-p scope)
  "Reconcile FRAME's VIEW against STATE's projection.
Mutates the copied VIEW and returns a list of tab-sync and Space
transaction effects.  Create/close completions and failures are decided
here; the real tab-bar mutations run in the `layout/sync-space-tabs'
effect so the reducer stays pure.  MODEL-AUTHORITATIVE-P is non-nil
when the projection carries a freshly loaded shared model; a ready
document-state alone never decides Space create success or failure.
SCOPE, when non-nil, is a `(:machine M :name N)' plist naming the
document notification that triggered this reconcile; pending creates
for other documents are left untouched."
  (let* ((projection (herdr-layout-ui-projection state))
         (entries
          (and projection
               (herdr-layout--projection-space-entries projection)))
         (space-publication-p
          (and model-authoritative-p
               (herdr-layout--projection-startup-space-ready-p
                projection)))
         (tabs
          (and (frame-live-p frame)
               (herdr-layout--tab-bar-entries frame)))
         (effects nil)
         (create-actions nil)
         (delete-actions nil)
         (rename-actions nil)
         (select-action nil))
    (when-let* ((result
                 (herdr-layout--resolve-space-create
                  projection frame view model-authoritative-p scope)))
      (if-let* ((space-key (plist-get result :space-key))
                (tab-key (plist-get result :tab-key)))
          (progn
            (setf (herdr-layout-frame-view-active-space view)
                  (copy-tree space-key t)
                  (herdr-layout-frame-view-current-tab-key view)
                  (copy-tree space-key t))
            (herdr-layout--frame-view-space-tab-put view space-key tab-key)
            (unless (herdr-layout--tab-by-space-key space-key frame)
              (push (list :space-key space-key :name (plist-get result :name))
                    create-actions))
            (setq select-action space-key))
        (push (plist-get result :effect) effects)))
    (when-let* ((result (herdr-layout--resolve-space-close projection frame view))
                (space-key (plist-get result :space-key)))
      (push space-key delete-actions)
      (push (plist-get result :effect) effects))
    ;; A loaded shared model adopts every ready Herdr App Space, including
    ;; Spaces that were not created by this Layout.  Stable Space markers
    ;; make repeated loads idempotent; existing tabs are renamed in place.
    (when (and space-publication-p tabs)
      (dolist (entry entries)
        (let* ((space-key
                (herdr-layout-space-key
                 (plist-get entry :machine-id)
                 (plist-get entry :space-id)))
               (name
                (herdr-layout--space-display-name
                 (plist-get entry :name)))
               (pending-create
                (herdr-layout-frame-view-pending-space-create view))
               (pending-close
                (herdr-layout-frame-view-pending-space-close view))
               (tab
                (herdr-layout--tab-by-space-key space-key frame)))
          (unless
              (or
               (and pending-create
                    (equal
                     space-key
                     (herdr-layout-space-key
                      (plist-get pending-create :machine-id)
                      (plist-get pending-create :space-id))))
               (and pending-close
                    (equal
                     space-key
                     (herdr-layout-space-key
                      (plist-get pending-close :machine-id)
                      (plist-get pending-close :space-id))))
               (cl-find-if
                (lambda (action)
                  (equal space-key
                         (plist-get action :space-key)))
                create-actions))
            (if tab
                (unless (equal name
                               (herdr-layout-tab-name tab))
                  (push (list :space-key space-key
                              :name name)
                        rename-actions))
              (push (list :space-key space-key
                          :name name)
                    create-actions))))))
    ;; A Space tab whose Space left the shared document without our close
    ;; transaction is removed from the tab-bar; no terminal kill or recent
    ;; entry is fabricated for it.
    (dolist (tab tabs)
      (let* ((space-key (herdr-layout-tab-space-key tab))
             (pending-create
              (herdr-layout-frame-view-pending-space-create view))
             (pending-close
              (herdr-layout-frame-view-pending-space-close view))
             (document
              (and space-key
                   (herdr-layout--projection-herdr-app-document-by-machine-id
                    projection
                    (herdr-layout-key-machine-id space-key))))
             (document-ready-p
              (and document
                   (eq (herdr-layout--symbol
                        (herdr-layout--data-get
                         document "status"))
                       'ready))))
        (when (and space-key
                   space-publication-p
                   document-ready-p
                   (not (member space-key delete-actions))
                   (not (and pending-create
                             (equal
                              space-key
                              (herdr-layout-space-key
                               (plist-get pending-create :machine-id)
                               (plist-get pending-create :space-id)))))
                   (not (and pending-close
                             (equal
                              space-key
                              (herdr-layout-space-key
                               (plist-get pending-close :machine-id)
                               (plist-get pending-close :space-id)))))
                   (not
                    (cl-find-if
                     (lambda (candidate)
                       (herdr-layout--space-entry-matches-key-p
                        candidate space-key))
                     entries)))
          (herdr-layout--frame-view-space-tab-remove
           view space-key)
          (when (equal space-key
                       (herdr-layout-frame-view-active-space
                        view))
            (setf (herdr-layout-frame-view-active-space
                   view)
                  nil))
          (push space-key delete-actions))))
    (when space-publication-p
      (herdr-layout--reconcile-space-active-tabs view entries))
    (when (or create-actions delete-actions
              rename-actions select-action)
      (push
       (list :kind 'local
             :handler 'layout/sync-space-tabs
             :payload
             (list :frame frame
                   :create (nreverse create-actions)
                   :delete (nreverse delete-actions)
                   :rename (nreverse rename-actions)
                   :select select-action))
       effects))
    effects))

(defun herdr-layout--reconcile-space-tabs
    (state &optional model-authoritative-p scope)
  "Reconcile STATE's frame-views with the current projection.
MODEL-AUTHORITATIVE-P marks a freshly loaded shared model.  SCOPE, when
non-nil, restricts create decisions to one machine/document."
  (let ((effects nil))
    (maphash
     (lambda (frame view)
       (setq effects
             (append
              effects
              (herdr-layout--reconcile-frame-view
               state frame view model-authoritative-p scope))))
     (herdr-layout-ui-frame-views state))
    (cons state effects)))

(defun herdr-layout--sync-frame-view-selection (state frame)
  "Align STATE's frame-view for FRAME with the real selected tab.
This pure helper is safe inside the reducer: it only reads the
tab-bar and writes the copied frame-view."
  (let* ((view (herdr-layout--frame-view state frame))
         (tab (herdr-layout--current-tab frame))
         (space-key (herdr-layout-tab-space-key tab)))
    (when (and view
               (not (herdr-layout-ui-pane-projection state)))
      (setf (herdr-layout-frame-view-active-space view)
            (and space-key (copy-tree space-key t))
            (herdr-layout-frame-view-current-tab-key view)
            (if space-key
                (copy-tree space-key t)
              'ordinary)))
    state))

(defun herdr-layout--sync-frame-view-current-tab (layout frame)
  "Align FRAME's frame-view with the real selected tab."
  (when (and layout
             (frame-live-p frame)
             (herdr-layout--active-frame-p frame))
    (let* ((state (herdr-layout--copy-state
                   (herdr-layout--state layout)))
           (view (herdr-layout--frame-view state frame)))
      (when view
        (herdr-layout--sync-frame-view-selection
         state frame)
        (setf (herdr-layout-state layout) state)))))

(defun herdr-layout--remember-current-tab (frame)
  "Remember FRAME's current tab object and return it."
  (let ((tab
         (and (frame-live-p frame)
              (herdr-layout--current-tab frame))))
    (when tab
      (puthash frame tab herdr-layout--frame-current-tabs))
    tab))

(defun herdr-layout--replace-tab-entry (frame old new)
  "Replace FRAME tab entry OLD with NEW in place, preserving list cells."
  (let ((tail (herdr-layout--tab-bar-entries frame)))
    (while tail
      (when (eq (car tail) old)
        (setcar tail new))
      (setq tail (cdr tail))))
  new)

(defun herdr-layout--restore-tab-identity (frame old replacement)
  "Update OLD with REPLACEMENT contents and retain its object identity."
  (when (and old replacement (not (eq old replacement)))
    (setcar old (car replacement))
    (setcdr old (cdr replacement))
    (herdr-layout--replace-tab-entry frame replacement old))
  old)

(defun herdr-layout--tab-bar-current-entry (frame)
  "Return FRAME's live current-tab entry from the tab-bar parameter."
  (let ((tabs (frame-parameter frame 'tabs)))
    (or
     (cl-find-if
      (lambda (entry) (eq (car entry) 'current-tab))
      tabs)
     (car (last tabs)))))

(defun herdr-layout--mark-space-tab (frame space-key name)
  "Mark FRAME's current tab as Space tab SPACE-KEY named NAME.
The name is applied through `tab-bar-rename-tab'; the marker is
written into the live entry held in the frame's tab-bar parameter
because `tab-bar-tabs' returns copies."
  (let ((entry (herdr-layout--tab-bar-current-entry frame)))
    (when (and entry (listp (cdr entry)))
      (tab-bar-rename-tab
       (herdr-layout--space-display-name name))
      (let* ((tabs (frame-parameter frame 'tabs))
             (entry (herdr-layout--tab-bar-current-entry frame))
             (params (cdr entry)))
        (when (listp params)
          (setcdr
           (last params)
           (list
            (cons herdr-layout-space-tab-marker
                  (copy-tree space-key t))))
          (set-frame-parameter frame 'tabs tabs)
          (force-mode-line-update frame))
        entry))))

(defun herdr-layout--tab-window-fields (frame)
  "Return FRAME's current tab window-state fields for a shared Space tab."
  (let ((stored (tab-bar--tab frame))
        fields)
    (dolist (key
             '(ws wc wc-point wc-bl wc-bbl
               wc-history-back wc-history-forward))
      (let ((cell (assq key (cdr stored))))
        (when cell
          (push (cons key (cdr cell)) fields))))
    (nreverse fields)))

(defun herdr-layout--tab-set-window-fields (tab fields)
  "Apply shared window-state FIELDS to TAB."
  (dolist (field fields)
    (let ((cell (assq (car field) (cdr tab))))
      (if cell
          (setcdr cell (cdr field))
        (setcdr (last (cdr tab)) (list field)))))
  tab)

(defun herdr-layout--sync-space-tabs (layout payload)
  "Apply tab-bar mutations described by PAYLOAD.
`create' entries build Space tabs, `delete' removes them under
`herdr-layout--suppress-prevent-close', `rename' updates existing Space
tabs in place, and `select' selects one.  Ordinary tabs are never
touched."
  (let* ((frame (plist-get payload :frame))
         (creates (plist-get payload :create))
         (deletes (plist-get payload :delete))
         (renames (plist-get payload :rename))
         (select (plist-get payload :select)))
    (when (and (frame-live-p frame)
               (and (boundp 'tab-bar-mode) tab-bar-mode)
               (herdr-layout--active-frame-p frame))
      (with-selected-frame frame
        ;; `tab-bar-new-tab' makes each new tab current.  Remember the
        ;; caller's selection so non-transactional adoption and added
        ;; Spaces do not steal an ordinary or existing Space tab.
        (let* ((selected (herdr-layout--current-tab frame))
               (selected-key (herdr-layout-tab-space-key selected))
               (selected-index
                (and selected
                     (herdr-layout--tab-index selected frame)))
               (shared-window-fields
                (and creates selected
                     (herdr-layout--tab-window-fields frame))))
          (dolist (create creates)
            (let ((space-key (plist-get create :space-key)))
              (unless (herdr-layout--tab-by-space-key
                       space-key frame)
                (tab-bar-new-tab)
                (herdr-layout--mark-space-tab
                 frame space-key (plist-get create :name)))))
          (dolist (rename renames)
            (let* ((space-key (plist-get rename :space-key))
                   (tab (herdr-layout--tab-by-space-key
                         space-key frame))
                   (index (and tab
                               (herdr-layout--tab-index tab frame))))
              (when index
                (tab-bar-rename-tab
                 (herdr-layout--space-display-name
                  (plist-get rename :name))
                 index))))
          (dolist (space-key deletes)
            (let ((tab (herdr-layout--tab-by-space-key
                        space-key frame)))
              (when tab
                (when (= 1 (length (tab-bar-tabs frame)))
                  (let ((herdr-layout--suppress-prevent-close t))
                    (tab-bar-new-tab)))
                (let ((herdr-layout--suppress-prevent-close t)
                      (index (herdr-layout--tab-index
                              tab frame)))
                  (when index
                    (tab-bar-close-tab index))))))
          (when (and creates (null select))
            (let* ((entries (herdr-layout--tab-bar-entries frame))
                   (restored
                    (or
                     (and selected-key
                          (herdr-layout--tab-by-space-key
                           selected-key frame))
                     (and selected
                          (cl-find-if
                           (lambda (tab) (eq tab selected))
                           entries))
                     (and selected-index
                          (nth (1- selected-index) entries)))))
              (when restored
                (tab-bar-select-tab
                 (herdr-layout--tab-index restored frame)))))
          (when shared-window-fields
            (dolist (create creates)
              (when-let*
                  ((tab
                    (herdr-layout--tab-by-space-key
                     (plist-get create :space-key) frame)))
                (herdr-layout--tab-set-window-fields
                 tab shared-window-fields))))
          (when select
            (let ((tab (herdr-layout--tab-by-space-key
                        select frame)))
              (when tab
                (tab-bar-select-tab
                 (herdr-layout--tab-index tab frame)))))))
      (herdr-layout--sync-frame-view-current-tab
       layout frame))))

(defun herdr-layout--execute-space-transaction (layout payload)
  "Execute one Space transaction PAYLOAD through the composition root.
Without a configured port the operation fails loudly instead of
pretending a document or terminal changed."
  (let* ((operation (plist-get payload :operation))
         (port (herdr-layout-space-transaction-port layout)))
    (unless (functionp port)
      (signal 'herdr-layout-error
              (list "No Space transaction port is configured"
                    operation)))
    (funcall port operation payload)))

(defun herdr-layout--normalize-file-event (event)
  "Return (DIRECTORY PATH ACTION) from one file-notify EVENT."
  (cond
   ((and (listp event)
         (plist-member event :directory))
    (list (herdr-layout--normalize-directory
           (plist-get event :directory))
          (plist-get event :path)
          (or (plist-get event :action) 'change)))
   ((listp event)
    (let ((file (nth 2 event))
          (action (nth 1 event)))
      (list (and file
                 (herdr-layout--normalize-directory
                  (if (file-directory-p file)
                      file
                    (file-name-directory file))))
            file action)))
   (t nil)))

(defun herdr-layout-file-notify-batch (events)
  "Coalesce file-notify EVENTS into one safe refresh batch.
Return a plist with sorted unique :directories and :paths."
  (let ((directories (herdr-layout--empty-hash))
        (paths (herdr-layout--empty-hash))
        actions)
    (dolist (event events)
      (pcase-let ((`(,directory ,path ,action)
                   (herdr-layout--normalize-file-event event)))
        (when directory
          (puthash directory t directories))
        (when path
          (puthash path t paths))
        (when action
          (push action actions))))
    (list :directories
          (sort (hash-table-keys directories)
                #'string<)
          :paths (sort (hash-table-keys paths) #'string<)
          :actions
          (sort (delete-dups (mapcar #'prin1-to-string actions))
                #'string<))))

(defun herdr-layout--apply-file-notify (layout state event)
  "Apply layout/file-notify EVENT to STATE for LAYOUT."
  (let* ((context (plist-get event :context))
         (body (plist-get event :payload))
         (tree (herdr-layout-ui-tree state))
         (watch-generation
          (and context (plist-get context :watch-generation)))
         (events
          (or (herdr-layout--data-get body "events")
              (list body)))
         (batch (herdr-layout-file-notify-batch events)))
    (if (and watch-generation
             (not (equal watch-generation
                         (plist-get tree :watch-generation))))
        (cons (herdr-layout--mark-stale
               state 'watch-generation)
              nil)
      (setf tree
            (plist-put
             (plist-put
              (plist-put tree :dirty t)
              :revision
              (1+ (or (plist-get tree :revision) 0)))
             :last-batch batch)
            (herdr-layout-ui-tree state) tree
            (herdr-layout-ui-last-transition state)
            (list :kind 'file-notify
                  :directories
                  (plist-get batch :directories)))
      (cons state
            (herdr-layout--layout-effects
             layout
             (list
              (list :kind 'local
                    :handler 'layout/render-tree
                    :payload (list :state state :dirty t))
              (list :kind 'local
                    :handler 'layout/sync-watches
                    :payload (list :state state)))))
      )))

(defun herdr-layout--reduce-event (layout event)
  "Reduce EVENT against LAYOUT and return a Runtime reducer result."
  (let* ((state (herdr-layout--copy-state
                 (herdr-layout--state layout)))
         (type (plist-get event :type))
         result)
    (setq result
          (pcase type
            ('session/notification
             (herdr-layout--apply-session-notification
              layout state event))
            ('bridge/lifecycle
             (herdr-layout--apply-bridge-lifecycle
              layout state event))
            ('layout/focus
             (herdr-layout--apply-focus layout state event))
            ('layout/interaction-intent
             (herdr-layout--apply-interaction-intent
              layout state event))
            ('layout/file-notify
             (herdr-layout--apply-file-notify
              layout state event))
            ('layout/space-intent
             (herdr-layout--apply-space-intent
              state event))
            (_
             (setf (herdr-layout-ui-last-transition state)
                   (list :kind 'ignored :event-type type))
             (cons state nil))))
    (list :state (car result)
          :effects (cdr result))))

(defun herdr-layout-submit-event (layout event)
  "Submit control EVENT to LAYOUT and return a pure reducer result.

Runtime commits :state, then executes typed :effects.  Layout never
writes Session records or calls Core directly."
  (unless (and (listp event)
               (plist-get event :type)
               (plist-get event :source))
    (signal 'herdr-layout-event-error
            (list "Layout event lacks type or source" event)))
  (setf (herdr-layout-last-event layout) event)
  (herdr-layout--reduce-event layout event))

(defun herdr-layout-dispatch (layout event)
  "Dispatch EVENT through the LAYOUT public ingress."
  (herdr-layout-submit-event layout event))

;;; Runtime effects and event ingress

(defun herdr-layout-set-event-port (layout function)
  "Set LAYOUT's optional FUNCTION for `layout/focus' and file events.

FUNCTION receives (TYPE PAYLOAD CONTEXT).  The composition root should
fill an event envelope and submit it through the matching frozen binding."
  (unless (or (null function) (functionp function))
    (signal 'herdr-layout-error
            (list "Layout event port must be a function or nil"
                  function)))
  (setf (herdr-layout-event-port layout) function)
  function)

(defun herdr-layout-set-space-transaction-port (layout function)
  "Set LAYOUT's Space transaction FUNCTION, or nil to clear it.

FUNCTION receives (OPERATION PAYLOAD) for `close-commit',
`space-closed' and `create-failed'.  Only the composition root owns the
document CAS and terminal I/O behind these operations; without a port
the transaction effects signal `herdr-layout-error' instead of faking
success."
  (unless (or (null function) (functionp function))
    (signal 'herdr-layout-error
            (list "Space transaction port must be a function or nil"
                  function)))
  (setf (herdr-layout-space-transaction-port layout) function)
  function)

(defun herdr-layout-set-pane-host-request-port (layout function)
  "Set LAYOUT's composition-root Terminal request FUNCTION."
  (unless (or (null function) (functionp function))
    (signal 'herdr-layout-error
            (list "Pane Host request port must be a function or nil"
                  function)))
  (setf (herdr-layout-pane-host-request-port layout) function)
  function)

(defun herdr-layout--cleanup-terminal-buffer (buffer)
  "Kill terminal-owned BUFFER without touching file or tree buffers."
  (when (and (buffer-live-p buffer)
             (eq (buffer-local-value 'herdr-layout-buffer-role buffer)
                 'terminal)
             (not (buffer-file-name buffer))
             (not (string-prefix-p " *Herdr files"
                                   (buffer-name buffer))))
    (kill-buffer buffer)))

(defun herdr-layout--execute-local-effect (layout effect)
  "Execute one known local EFFECT for LAYOUT outside Runtime."
  (pcase (plist-get effect :handler)
    ('layout/sync-watches nil)
    ('layout/render-tree
     (herdr-layout--sync-file-tree-ui
      layout (plist-get (plist-get effect :payload) :frame)))
    ('layout/sync-side-window
     (herdr-layout--sync-side-windows layout (plist-get effect :payload)))
    ('layout/remove-legacy-space-tabs
     (herdr-layout--remove-legacy-space-tabs))
    ('layout/sync-pane-host
     (herdr-layout--sync-pane-host-all-frames layout))
    ('layout/b3b4-switch
     (let ((payload (plist-get effect :payload)))
       (herdr-layout-perform-b3b4-switch
        layout
        (plist-get payload :frame)
        (plist-get payload :space-key)
        (plist-get payload :tab-key)
        (plist-get payload :pane-key))))
    ('layout/cleanup-terminal
     (dolist (buffer
              (plist-get (plist-get effect :payload) :buffers))
       (herdr-layout--cleanup-terminal-buffer buffer)))
    ('layout/sync-space-tabs
     (herdr-layout--sync-space-tabs
      layout (plist-get effect :payload)))
    ('layout/space-transaction
     (herdr-layout--execute-space-transaction
      layout (plist-get effect :payload)))
    (_
     (signal 'herdr-layout-error
             (list "Unknown Layout local effect" effect)))))

(defun herdr-layout--commit-result (layout result)
  "Commit reducer RESULT to LAYOUT and execute local effects.
This fallback is used only when no Runtime event port is installed."
  (setf (herdr-layout-state layout) (plist-get result :state))
  (let ((effects (plist-get result :effects)))
    (if effects
        (dolist (effect effects)
          (herdr-layout--execute-local-effect layout effect))
      (progn
        (herdr-layout-sync-watches layout)
        (herdr-layout-render-tree layout))))
  (herdr-layout-state layout))

(defun herdr-layout--submit-side-window-hit (layout frame hit)
  "Submit validated Side Window HIT for FRAME through LAYOUT's event port."
  (let ((payload (append (copy-tree hit t)
                         (list :frame frame))))
    (if (herdr-layout-event-port layout)
        (funcall (herdr-layout-event-port layout)
                 'layout/interaction-intent payload
                 (list :source 'emacs-side-window
                       :frame frame))
      (let* ((event
              (list :event-id 0
                    :type 'layout/interaction-intent
                    :source 'emacs-side-window
                    :session-id (herdr-layout-id layout)
                    :payload payload
                    :context (list :frame frame)))
             (result (herdr-layout-submit-event layout event)))
        (herdr-layout--commit-result layout result)))))

(defun herdr-layout--emit-event (layout type payload context)
  "Emit TYPE with PAYLOAD and CONTEXT through LAYOUT's configured port.
Without a port, reduce and commit locally for direct UI use."
  (if (herdr-layout-event-port layout)
      (funcall (herdr-layout-event-port layout)
               type payload context)
    (if (eq type 'layout/space-close-request)
        (progn
          ;; Without a composition-root port there is no confirmation,
          ;; document CAS or terminal cleanup owner; the tab is left alone
          ;; and the close is prevented.
          (message "Herdr Space close requires the Herdr application")
          nil)
      (let* ((event
              (list :event-id 0
                    :type type
                    :source
                    (pcase type
                      ('layout/file-notify 'emacs-file-notify)
                      ('layout/interaction-intent 'emacs-side-window)
                      (_ 'emacs-focus))
                    :session-id (herdr-layout-id layout)
                    :payload payload
                    :context context))
             (result (herdr-layout-submit-event layout event)))
        (herdr-layout--commit-result layout result)))))

(defun herdr-layout-install-runtime-effects (runtime layout)
  "Register LAYOUT's local effects on RUNTIME.

The composition root must call this after creating App/Layout and before
processing a file-tree or terminal-cleanup event."
  (when (and (herdr-layout-effects-runtime layout)
             (not (eq runtime
                      (herdr-layout-effects-runtime layout))))
    (signal 'herdr-layout-error
            (list "Layout already has Runtime effects installed"
                  (herdr-layout-effects-runtime layout)
                  runtime)))
  (unless (eq runtime (herdr-layout-effects-runtime layout))
    (herdr-runtime-register-local-effect
     runtime 'layout/sync-watches
     (lambda (_runtime _payload)
       nil))
    (herdr-runtime-register-local-effect
     runtime 'layout/render-tree
     (lambda (_runtime payload)
       (herdr-layout--sync-file-tree-ui
        layout (plist-get payload :frame))))
    (herdr-runtime-register-local-effect
     runtime 'layout/sync-side-window
     (lambda (_runtime payload)
       (herdr-layout--sync-side-windows layout payload)))
    (herdr-runtime-register-local-effect
     runtime 'layout/remove-legacy-space-tabs
     (lambda (_runtime _payload)
       (herdr-layout--remove-legacy-space-tabs)))
    (herdr-runtime-register-local-effect
     runtime 'layout/sync-pane-host
     (lambda (_runtime _payload)
       (herdr-layout--sync-pane-host-all-frames layout)))
    (herdr-runtime-register-local-effect
     runtime 'layout/b3b4-switch
     (lambda (_runtime payload)
       (herdr-layout-perform-b3b4-switch
        layout
        (plist-get payload :frame)
        (plist-get payload :space-key)
        (plist-get payload :tab-key)
        (plist-get payload :pane-key))))
    (herdr-runtime-register-local-effect
     runtime 'layout/cleanup-terminal
     (lambda (_runtime payload)
       (dolist (buffer (plist-get payload :buffers))
         (herdr-layout--cleanup-terminal-buffer buffer))))
    (herdr-runtime-register-local-effect
     runtime 'layout/sync-space-tabs
     (lambda (_runtime payload)
       (herdr-layout--sync-space-tabs layout payload)))
    (herdr-runtime-register-local-effect
     runtime 'layout/space-transaction
     (lambda (_runtime payload)
       (herdr-layout--execute-space-transaction
        layout payload)))
    (setf (herdr-layout-effects-runtime layout) runtime
          (herdr-layout-effects-enabled-p layout) t))
  layout)

;;; Frame-view registry

(defun herdr-layout--frame-view (state frame)
  "Return STATE's frame-view for FRAME, creating one when absent.
Creating an entry mutates STATE's copied frame-views map."
  (or (gethash frame (herdr-layout-ui-frame-views state))
      (let ((view (herdr-layout--frame-view-create frame)))
        (puthash frame view
                 (herdr-layout-ui-frame-views state))
        view)))

(defun herdr-layout-frame-view (layout frame)
  "Return LAYOUT's frame-view snapshot for FRAME, or nil.
The returned record is a copy whose tab selection is synchronized with
the live tab-bar, so ordinary and Space tab switches are visible to
callers immediately.  Mutate it only through a state copy when a write
is needed."
  (let* ((state (herdr-layout--state layout))
         (view
          (and (frame-live-p frame)
               (gethash frame
                        (herdr-layout-ui-frame-views state)))))
    (when (and view
               (herdr-layout--active-frame-p frame))
      (setq view (herdr-layout--frame-view-make-copy view))
      (unless (herdr-layout-ui-pane-projection
               (herdr-layout--state layout))
        (let* ((tab (herdr-layout--current-tab frame))
               (space-key (herdr-layout-tab-space-key tab)))
          (setf (herdr-layout-frame-view-active-space view)
                (and space-key (copy-tree space-key t))
                (herdr-layout-frame-view-current-tab-key view)
                (if space-key
                    (copy-tree space-key t)
                  'ordinary)))))
    view))

;;; Local View persistence

(defun herdr-layout--primary-frame-view (state)
  "Return STATE's single local View record.
The selected frame's record wins because Layout keeps exactly one local
View; any other record is only a fallback for background frames."
  (let ((views (herdr-layout-ui-frame-views state)))
    (or (gethash (selected-frame) views)
        (let (view)
          (maphash (lambda (_frame value)
                     (unless view (setq view value)))
                   views)
          view))))

(defun herdr-layout--projection-space-tab-p
    (pane-projection space-key tab-key)
  "Return non-nil when TAB-KEY exists in SPACE-KEY under PANE-PROJECTION."
  (and pane-projection
       (herdr-layout--pane-projection-space
        pane-projection space-key)
       (herdr-layout--pane-projection-tab pane-projection tab-key)))

(defun herdr-layout-view-state-snapshot (layout)
  "Return LAYOUT's filtered local View snapshot, or nil.
Only targets present in LAYOUT's Pane projection are kept, so nothing
that the shared document does not contain reaches the local View file.
Zoom, settled state, Pane structure and Pane sizes are never included."
  (let* ((state (herdr-layout--state layout))
         (projection
          (herdr-layout-ui-pane-projection state))
         (view (herdr-layout--primary-frame-view state)))
    (when (and view projection)
      (let ((snapshot
             (herdr-layout--frame-view-create
              (herdr-layout-frame-view-frame view)))
            (active
             (herdr-layout-frame-view-active-space view)))
        (when (and (herdr-layout-space-key-p active)
                   (herdr-layout--pane-projection-space
                    projection active))
          (setf (herdr-layout-frame-view-active-space snapshot)
                (copy-tree active t)))
        (maphash
         (lambda (space-key entry)
           (let ((tab-key (plist-get entry :active-tab-key)))
             (when (herdr-layout--projection-space-tab-p
                    projection space-key tab-key)
               (herdr-layout--frame-view-space-tab-put
                snapshot space-key tab-key))))
         (or (herdr-layout-frame-view-space-tabs view)
             (herdr-layout--empty-hash)))
        (maphash
         (lambda (tab-key pane-key)
           (when (herdr-layout--pane-projection-pane
                  projection tab-key pane-key)
             (herdr-layout--frame-view-set-tab-focus
              snapshot tab-key pane-key)))
         (or (herdr-layout-frame-view-tab-focus view)
             (herdr-layout--empty-hash)))
        (setf (herdr-layout-frame-view-recent-spaces snapshot)
              (copy-tree
               (herdr-layout-frame-view-recent-spaces view) t)
              (herdr-layout-frame-view-current-tab-key snapshot)
              (or (herdr-layout-frame-view-active-tab-key
                   snapshot
                   (herdr-layout-frame-view-active-space snapshot))
                  'ordinary))
        snapshot))))

(defun herdr-layout-save-view-state (layout &optional path)
  "Persist LAYOUT's local View to PATH.  Return PATH or nil.
Saving never signals and never writes into the Core document or the
Vault.  Nothing is written when no View snapshot is available."
  (when (herdr-layout-view-state-persist-p)
    (condition-case nil
        (when-let* ((snapshot
                     (herdr-layout-view-state-snapshot layout)))
          (herdr-layout-view-state-write snapshot path))
      (error nil))))

(defun herdr-layout-restore-view-state (layout &optional path)
  "Record the local View at PATH as LAYOUT's pending restore.
The restore is applied against the last loaded Pane projection, so a View
read before the shared document arrives never invents structure.  When a
projection is already loaded the restore applies immediately."
  (when (herdr-layout-view-state-persist-p)
    (setf (herdr-layout-pending-view-restore layout)
          (condition-case nil
              (herdr-layout-view-state-read path)
            (error nil)))
    (when (herdr-layout-pending-view-restore layout)
      (let ((state
             (herdr-layout--copy-state
              (herdr-layout--state layout))))
        (herdr-layout--apply-view-restore layout state)
        (setf (herdr-layout-state layout) state))))
  layout)

(defun herdr-layout--seed-frame-view
    (view projection restore)
  "Seed VIEW from RESTORE, keeping only targets in PROJECTION."
  (when view
    (let (active-space-key)
      (dolist (entry (plist-get restore :space-tabs))
        (let ((space-key (plist-get entry :space-key))
              (tab-key (plist-get entry :tab-key)))
          (when (herdr-layout--projection-space-tab-p
                 projection space-key tab-key)
            (herdr-layout--frame-view-space-tab-put
             view space-key tab-key))))
      (dolist (entry (plist-get restore :tab-focus))
        (let ((tab-key (plist-get entry :tab-key))
              (pane-key (plist-get entry :pane-key)))
          (when (herdr-layout--pane-projection-pane
                 projection tab-key pane-key)
            (herdr-layout--frame-view-set-tab-focus
             view tab-key pane-key))))
      (let ((active (plist-get restore :active-space)))
        (when (and (herdr-layout-space-key-p active)
                   (herdr-layout--pane-projection-space
                    projection active))
          (setq active-space-key (copy-tree active t))
          (setf (herdr-layout-frame-view-active-space view)
                active-space-key)
          (let* ((tab-key
                  (herdr-layout-frame-view-active-tab-key
                   view active-space-key))
                 (tab
                  (herdr-layout--pane-projection-tab
                   projection tab-key)))
            (when tab
              (setf (herdr-layout-frame-view-current-tab-key view)
                    (copy-tree tab-key t))
              (let ((pane-key
                     (herdr-layout--frame-view-tab-focus
                      view tab-key)))
                (when (herdr-layout--pane-projection-pane
                       projection tab-key pane-key)
                  (setf (herdr-layout-frame-view-focused-pane view)
                        (copy-tree pane-key t))))))))
      (setf (herdr-layout-frame-view-recent-spaces view)
            (copy-tree (plist-get restore :recent-spaces) t)))
    view))

(defun herdr-layout--apply-view-restore (layout state)
  "Apply LAYOUT's pending local View restore to STATE's View records.
The pending restore is consumed once the Pane projection exists and at
least one View record can receive it."
  (let ((restore (herdr-layout-pending-view-restore layout))
        (projection (herdr-layout-ui-pane-projection state)))
    (when (and restore projection
               (> (hash-table-count
                   (herdr-layout-ui-frame-views state))
                  0))
      (maphash
       (lambda (_frame view)
         (herdr-layout--seed-frame-view
          view projection restore))
       (herdr-layout-ui-frame-views state))
      (setf (herdr-layout-pending-view-restore layout) nil))
    state))

(defun herdr-layout--side-window-live-window (record)
  "Return RECORD's first live right Side Window."
  (cl-find-if
   (lambda (window)
     (and (window-live-p window)
          (eq (window-parameter window 'window-side) 'right)))
   (append (plist-get record :windows)
           (list (plist-get record :window)))))

(defun herdr-layout--side-window-live-width (record)
  "Return RECORD's live Side Window width, falling back to its saved width."
  (let ((window (herdr-layout--side-window-live-window record)))
    (if window
        (window-total-width window)
      (let ((width (plist-get record :width)))
        (if (and (integerp width) (> width 0))
            width
          herdr-layout-side-window-width)))))

(defun herdr-layout--side-window-window-for-buffer (windows buffer)
  "Return the live WINDOWS entry displaying BUFFER, or nil."
  (and (buffer-live-p buffer)
       (cl-find-if
        (lambda (window)
          (and (window-live-p window)
               (eq (window-buffer window) buffer)))
        windows)))

(defun herdr-layout--side-window-record (view)
  "Return VIEW's normalized Side Window record."
  (let* ((record
          (and view
               (herdr-layout-frame-view-side-window view)))
         (spaces-buffer (plist-get record :buffer))
         (agents-buffer (plist-get record :agents-buffer))
         (settings-buffer (plist-get record :settings-buffer))
         (windows
          (delq nil
                (delete-dups
                 (copy-sequence
                  (append (plist-get record :windows) nil)))))
         (windows
          (cl-remove-if-not #'window-live-p windows))
         (spaces-window
          (or (herdr-layout--side-window-window-for-buffer
               windows spaces-buffer)
              (and (window-live-p (plist-get record :window))
                   (plist-get record :window))
              (car windows)))
         (agents-window
          (or (herdr-layout--side-window-window-for-buffer
               windows agents-buffer)
              (and (window-live-p (plist-get record :agents-window))
                   (plist-get record :agents-window))))
         (settings-window
          (or (herdr-layout--side-window-window-for-buffer
               windows settings-buffer)
              (and (window-live-p (plist-get record :settings-window))
                   (plist-get record :settings-window)))))
    (list :visible (and (plist-get record :visible) t)
          :manual-hidden
          (and (plist-get record :manual-hidden) t)
          :buffer spaces-buffer
          :window spaces-window
          :agents-buffer agents-buffer
          :agents-window agents-window
          :settings-buffer settings-buffer
          :settings-window settings-window
          :windows windows
          :buffers
          (delq nil (delete-dups
                     (list spaces-buffer agents-buffer
                           settings-buffer)))
          :width (herdr-layout--side-window-live-width record))))

(defun herdr-layout--side-window-commit (layout frame record)
  "Commit Side Window RECORD for FRAME to LAYOUT."
  (let ((state
         (herdr-layout--copy-state
          (herdr-layout--state layout))))
    (let* ((view (herdr-layout--frame-view state frame))
           (current
            (herdr-layout-frame-view-side-window view))
           (next (or current (copy-sequence record)))
           (tail record))
      (when current
        (while tail
          (let ((cell (plist-member next (car tail))))
            (if cell
                (setcar (cdr cell) (cadr tail))
              (setq next
                    (plist-put next (car tail) (cadr tail)))))
          (setq tail (cddr tail))))
      (setf
       (herdr-layout-frame-view-side-window view)
       next
       (herdr-layout-state layout)
       state))
    record))

(defun herdr-layout-note-view-windows-removed
    (layout frame side-removed tree-removed &optional side-width)
  "Record FRAME's explicitly removed Side Window and File Tree as View state.
SIDE-REMOVED and TREE-REMOVED say which windows were deleted.
SIDE-WIDTH preserves the Side Window's live width for a later toggle.
Buffers are never killed.  Marking the Side Window manual-hidden and the
tree invisible keeps passive reconcile from restoring them immediately."
  (let* ((state
          (herdr-layout--copy-state
           (herdr-layout--state layout)))
         (view (herdr-layout--frame-view state frame))
         (record
          (and view
               (herdr-layout-frame-view-side-window view))))
    (when side-removed
      (setf
       (herdr-layout-frame-view-side-window view)
       (list :visible nil
             :manual-hidden t
             :buffer (plist-get record :buffer)
             :window nil
             :agents-buffer (plist-get record :agents-buffer)
             :agents-window nil
             :settings-buffer (plist-get record :settings-buffer)
             :settings-window nil
             :windows nil
             :buffers (plist-get record :buffers)
             :width (or side-width
                        (herdr-layout--side-window-live-width record)
                        herdr-layout-side-window-width))))
    (when tree-removed
      (setf
       (herdr-layout-ui-tree state)
       (plist-put (herdr-layout-ui-tree state) :visible nil)))
    (setf (herdr-layout-state layout) state)
    (when tree-removed
      (herdr-layout-sync-watches layout))
    layout))

(defun herdr-layout--side-window-buffer-live-p (buffer)
  "Return non-nil when BUFFER is Layout's live Side Window buffer."
  (and (buffer-live-p buffer)
       (eq (buffer-local-value 'herdr-layout-buffer-role buffer)
           'side-window)))

(defun herdr-layout--side-window-role-buffer-name (role)
  "Return the dedicated buffer name for Side Window ROLE."
  (pcase role
    ('spaces herdr-layout-side-window-buffer-name)
    ('agents herdr-layout-side-window-agents-buffer-name)
    ('settings herdr-layout-side-window-settings-buffer-name)
    (_ herdr-layout-side-window-buffer-name)))

(defun herdr-layout--side-window-role-record-buffer (record role)
  "Return RECORD's saved buffer for ROLE."
  (pcase role
    ('spaces (plist-get record :buffer))
    ('agents (plist-get record :agents-buffer))
    ('settings (plist-get record :settings-buffer))
    (_ nil)))

(defun herdr-layout--ensure-side-window-role-buffer (record role)
  "Return the dedicated Side Window buffer for ROLE described by RECORD."
  (let* ((saved (herdr-layout--side-window-role-record-buffer
                 record role))
         (buffer
          (if (herdr-layout--side-window-buffer-live-p saved)
              saved
            (get-buffer-create
             (herdr-layout--side-window-role-buffer-name role)))))
    (with-current-buffer buffer
      (setq-local herdr-layout-buffer-role 'side-window)
      (herdr-layout-side-window-set-region role buffer))
    buffer))

(defun herdr-layout--ensure-side-window-buffer (record &optional role)
  "Return the dedicated Side Window buffer described by RECORD.
ROLE defaults to `spaces'."
  (herdr-layout--ensure-side-window-role-buffer
   record (or role 'spaces)))

(defun herdr-layout--side-window-buffer-window
    (frame buffer)
  "Return FRAME's right-side window displaying BUFFER, or nil."
  (cl-find-if
   (lambda (window)
     (and (eq (window-parameter window 'window-side) 'right)
          (eq (window-buffer window) buffer)))
   (window-list frame 'no-minibuf)))

(defun herdr-layout--delete-side-window (window)
  "Delete Layout-owned side WINDOW when it is still a right side window."
  (when (and (window-live-p window)
             (eq (window-parameter window 'window-side) 'right))
    (set-window-parameter
     window 'herdr-layout-side-window nil)
    (set-window-dedicated-p window nil)
    (condition-case nil
        (delete-window window)
      (error nil)))
  nil)

(defun herdr-layout--delete-side-window-windows
    (frame record)
  "Delete FRAME's Side Windows described by RECORD."
  (let ((windows
         (delete-dups
          (copy-sequence
           (append (plist-get record :windows)
                   (list (plist-get record :window)
                         (plist-get record :agents-window)
                         (plist-get record :settings-window))))))
        (buffers (make-hash-table :test #'eq)))
    (dolist (buffer (plist-get record :buffers))
      (when (buffer-live-p buffer)
        (puthash buffer t buffers)))
    (let ((herdr-layout--in-side-window-mutation t))
      (dolist (window windows)
        (when (window-live-p window)
          (puthash (window-buffer window) t buffers)
          (herdr-layout--delete-side-window window)))
      (when (frame-live-p frame)
        (dolist (window (window-list frame 'no-minibuf))
          (when (and (eq (window-parameter window 'window-side)
                         'right)
                     (or (gethash (window-buffer window) buffers)
                         (herdr-layout--side-window-buffer-live-p
                          (window-buffer window))))
            (herdr-layout--delete-side-window window))))))
  nil)

(defun herdr-layout--side-window-multi-renderer-available-p ()
  "Return non-nil when the multi-zone Side Window renderer is loaded."
  (and (fboundp 'herdr-layout-side-window-model)
       (fboundp 'herdr-layout-side-window-render-all-spaces)
       (fboundp 'herdr-layout-side-window-render-agents)
       (fboundp 'herdr-layout-side-window-render-settings)))

(defun herdr-layout--side-window-renderer-available-p ()
  "Return non-nil when a Side Window renderer is loaded."
  (or (and (fboundp 'herdr-layout-side-window-view-model)
           (fboundp 'herdr-layout-side-window-render))
      (herdr-layout--side-window-multi-renderer-available-p)))

(defun herdr-layout--side-window-available-p (layout frame)
  "Whether FRAME can show the Side Window for LAYOUT's current workspace."
  (and (frame-live-p frame)
       (or (herdr-layout-current-space-key frame)
           (and (herdr-layout--active-frame-p frame)
                (let ((state (herdr-layout--state layout)))
                  (herdr-layout--empty-workspace-p
                   (herdr-layout-ui-pane-projection state)
                   (memq (herdr-layout-ui-connection-state state)
                         '(lost recovering))))))))

(defun herdr-layout--side-window-model (layout frame)
  "Return LAYOUT's renderer model for FRAME, including a loaded empty workspace."
  (let* ((space-key
          (herdr-layout-current-space-key frame))
         (state (herdr-layout--state layout))
         (projection (herdr-layout-ui-projection state))
         (pane-projection
          (herdr-layout-ui-pane-projection state))
         (entry
          (and space-key projection
               (herdr-layout--space-entry
                space-key projection)))
         (view (herdr-layout-frame-view layout frame)))
    (when view
      (if pane-projection
          (let ((active-tab-keys (make-hash-table :test #'equal)))
            (dolist (space (plist-get pane-projection :spaces))
              (let ((key (plist-get space :space-key)))
                (when-let*
                    ((tab-key
                      (herdr-layout-frame-view-active-tab-key
                       view key)))
                  (puthash key tab-key active-tab-keys))))
            (herdr-layout-side-window-model
             (plist-get pane-projection :spaces)
             space-key
             active-tab-keys
             (or (plist-get pane-projection :agents)
                 (copy-tree
                  (herdr-layout--data-get projection "agents")
                  t))
             (herdr-layout-frame-view-focused-pane view)))
        (when entry
          (herdr-layout-side-window-view-model
           space-key
           entry
           (herdr-layout-frame-view-active-tab-key
            view space-key)
           (copy-tree
            (herdr-layout--data-get projection "agents")
            t)))))))

(defun herdr-layout--side-window-free-slot (frame)
  "Return FRAME's first unused right-side window slot.
Foreign right side windows keep their slots; Layout never reuses one."
  (let ((used (make-hash-table :test #'equal)))
    (dolist (window (window-list frame 'no-minibuf))
      (when (eq (window-parameter window 'window-side) 'right)
        (let ((slot (window-parameter window 'window-slot)))
          (when (integerp slot)
            (puthash slot t used)))))
    (let ((slot 0))
      (while (gethash slot used)
        (setq slot (1+ slot)))
      slot)))

(defun herdr-layout--side-window-free-slots (frame count)
  "Return FRAME's first COUNT unused right-side window slots."
  (let ((used (make-hash-table :test #'equal))
        (slots nil)
        (slot 0))
    (dolist (window (window-list frame 'no-minibuf))
      (when (eq (window-parameter window 'window-side) 'right)
        (let ((value (window-parameter window 'window-slot)))
          (when (integerp value)
            (puthash value t used)))))
    (while (< (length slots) count)
      (unless (gethash slot used)
        (push slot slots))
      (setq slot (1+ slot)))
    (nreverse slots)))

(defun herdr-layout--side-window-desired-width (frame record)
  "Return RECORD's saved Side Window width clamped to FRAME."
  (let* ((saved (plist-get record :width))
         (width (if (and (integerp saved) (> saved 0))
                    saved
                  herdr-layout-side-window-width))
         (minimum (max 1 window-min-width))
         (maximum (max minimum (- (frame-width frame) minimum))))
    (max minimum (min width maximum))))

(defun herdr-layout--ensure-side-window-zone
    (frame buffer tracked slot desired)
  "Display BUFFER as one FRAME right-side window in SLOT.
TRACKED may identify a reusable Layout-owned window.  Return
\(WINDOW . CREATED-P)."
  (let ((existing
         (and (window-live-p tracked)
              (eq (window-frame tracked) frame)
              (eq (window-parameter tracked 'window-side) 'right)
              tracked))
        (window nil)
        (created nil))
    (setq window
          (or existing
              (herdr-layout--side-window-buffer-window
               frame buffer)))
    (cond
     (window
      (set-window-dedicated-p window nil)
      (unless (eq (window-buffer window) buffer)
        (set-window-buffer window buffer)))
     (t
      (setq window
            (display-buffer-in-side-window
             buffer
             `((side . right)
               (slot . ,slot)
               (window-width . ,desired)
               (preserve-size . (t . t))
               (inhibit-same-window . t)
               (window-parameters
                (no-delete-other-windows . t)
                (herdr-layout-side-window . t)))))
      (setq created t)))
    (when (window-live-p window)
      (set-window-parameter
       window 'herdr-layout-side-window t)
      (set-window-parameter
       window 'no-delete-other-windows t)
      (set-window-dedicated-p window t)
      (when created
        (let ((delta (- desired (window-total-width window))))
          (unless (zerop delta)
            (condition-case nil
                (window-resize window delta t t)
              (error nil)))))
      (dolist (candidate (window-list frame 'no-minibuf))
        (when (and (not (eq candidate window))
                   (eq (window-parameter candidate 'window-side) 'right)
                   (eq (window-buffer candidate) buffer))
          (herdr-layout--delete-side-window candidate))))
    (cons window created)))

(defun herdr-layout--ensure-side-window
    (frame spaces-buffer agents-buffer settings-buffer record)
  "Display the three Side Window zones for FRAME and return their record.
An existing window keeps its live width and height; a new one starts at the
record width and the saved or default height split."
  (let* ((selected (frame-selected-window frame))
         (desired (herdr-layout--side-window-desired-width frame record))
         (free-slots (herdr-layout--side-window-free-slots frame 3))
         (tracked
          (list (plist-get record :window)
                (plist-get record :agents-window)
                (plist-get record :settings-window)))
         (created-p nil)
         spaces agents settings)
    (let ((herdr-layout--in-side-window-mutation t))
      (with-selected-frame frame
        (unwind-protect
            (progn
              (let* ((tracked-spaces (nth 0 tracked))
                     (existing
                      (and (window-live-p tracked-spaces)
                           (eq (window-frame tracked-spaces) frame)))
                     (slot (if existing
                               (window-parameter tracked-spaces 'window-slot)
                             (or (car free-slots) 0)))
                     (result
                      (herdr-layout--ensure-side-window-zone
                       frame spaces-buffer tracked-spaces slot desired)))
                (unless existing
                  (setq free-slots (cdr free-slots)))
                (setq spaces (car result)
                      created-p (or created-p (cdr result))))
              (let* ((tracked-agents (nth 1 tracked))
                     (existing
                      (and (window-live-p tracked-agents)
                           (eq (window-frame tracked-agents) frame)))
                     (slot (if existing
                               (window-parameter tracked-agents 'window-slot)
                             (or (car free-slots) 0)))
                     (result
                      (herdr-layout--ensure-side-window-zone
                       frame agents-buffer tracked-agents slot desired)))
                (unless existing
                  (setq free-slots (cdr free-slots)))
                (setq agents (car result)
                      created-p (or created-p (cdr result))))
              (let* ((tracked-settings (nth 2 tracked))
                     (existing
                      (and (window-live-p tracked-settings)
                           (eq (window-frame tracked-settings) frame)))
                     (slot (if existing
                               (window-parameter tracked-settings 'window-slot)
                             (or (car free-slots) 0)))
                     (result
                      (herdr-layout--ensure-side-window-zone
                       frame settings-buffer tracked-settings slot desired)))
                (unless existing
                  (setq free-slots (cdr free-slots)))
                (setq settings (car result)
                      created-p (or created-p (cdr result))))
              (when (and (window-live-p settings)
                         (/= 1 (window-total-height settings)))
                (condition-case nil
                    (window-resize
                     settings
                     (- 1 (window-total-height settings))
                     nil t)
                  (error nil)))
              (when (and created-p (window-live-p spaces)
                         (window-live-p agents))
                (let* ((preferred
                        (buffer-local-value
                         'herdr-layout-side-window--preferred-top-height
                         spaces-buffer))
                       (total (+ (window-total-height spaces)
                                 (window-total-height agents)
                                 (if (window-live-p settings)
                                     (window-total-height settings)
                                   0)))
                       (target
                        (or (and (integerp preferred)
                                 (> preferred 0)
                                 preferred)
                            (round (* total
                                      herdr-layout-side-window-split-ratio))))
                       (target (max window-min-height
                                    (min target
                                         (- total
                                            window-min-height
                                            (if (window-live-p settings)
                                                1 0)))))
                       (delta (- target
                                 (window-total-height spaces))))
                  (unless (zerop delta)
                    (condition-case nil
                        (window-resize spaces delta nil t)
                      (error nil)))))
              (when (window-live-p selected)
                (select-window selected t)))
          (when (window-live-p selected)
            (select-window selected t)))))
    (list :spaces spaces
          :agents agents
          :settings settings
          :windows (delq nil (list spaces agents settings))
          :width (if (window-live-p spaces)
                     (window-total-width spaces)
                   desired))))

(defun herdr-layout--side-window-hide (layout frame)
  "Hide FRAME's Side Window without changing its manual-hidden choice."
  (let* ((view (herdr-layout-frame-view layout frame))
         (record (herdr-layout--side-window-record view)))
    (herdr-layout--delete-side-window-windows frame record)
    (herdr-layout--side-window-commit
     layout frame
     (list :visible nil
           :manual-hidden
           (plist-get record :manual-hidden)
           :buffer
           (and (buffer-live-p (plist-get record :buffer))
                (plist-get record :buffer))
           :window nil
           :agents-buffer
           (and (buffer-live-p (plist-get record :agents-buffer))
                (plist-get record :agents-buffer))
           :agents-window nil
           :settings-buffer
           (and (buffer-live-p (plist-get record :settings-buffer))
                (plist-get record :settings-buffer))
           :settings-window nil
           :windows nil
           :buffers (plist-get record :buffers)
           :width (plist-get record :width)))
    nil))

(defun herdr-layout--side-window-install-buffer-functions
    (layout frame buffer)
  "Install LAYOUT's dispatch and refresh functions in BUFFER."
  (with-current-buffer buffer
    (setq-local herdr-layout-buffer-role 'side-window)
    (setq-local
     herdr-layout-side-window-dispatch-function
     (lambda (hit)
       (herdr-layout--submit-side-window-hit
        layout frame hit)))
    (setq-local
     herdr-layout-side-window-refresh-function
     (lambda ()
       (herdr-layout-side-window-refresh layout frame))))
  buffer)

(defun herdr-layout--side-window-refresh-multi
    (layout frame record model)
  "Refresh FRAME's multi-zone Side Window from RECORD and MODEL."
  (let* ((spaces-buffer
          (herdr-layout--ensure-side-window-buffer record 'spaces))
         (agents-buffer
          (herdr-layout--ensure-side-window-buffer record 'agents))
         (settings-buffer
          (herdr-layout--ensure-side-window-buffer record 'settings)))
    (herdr-layout-side-window-render-all-spaces spaces-buffer model)
    (with-current-buffer spaces-buffer
      (setq-local header-line-format
                  (when (memq (herdr-layout-ui-connection-state
                               (herdr-layout-ui-state layout))
                              '(lost recovering))
                    " Herdr: stale")))
    (herdr-layout-side-window-render-agents agents-buffer model)
    (herdr-layout-side-window-render-settings settings-buffer)
    (dolist (buffer (list spaces-buffer agents-buffer settings-buffer))
      (herdr-layout--side-window-install-buffer-functions
       layout frame buffer))
    (let* ((layout-record
            (herdr-layout--ensure-side-window
             frame spaces-buffer agents-buffer settings-buffer
             record))
           (spaces-window (plist-get layout-record :spaces))
           (agents-window (plist-get layout-record :agents))
           (settings-window (plist-get layout-record :settings)))
      (if (window-live-p spaces-window)
          (progn
            (herdr-layout--side-window-commit
             layout frame
             (list :visible t
                   :manual-hidden nil
                   :buffer spaces-buffer
                   :window spaces-window
                   :agents-buffer agents-buffer
                   :agents-window agents-window
                   :settings-buffer settings-buffer
                   :settings-window settings-window
                   :windows (plist-get layout-record :windows)
                   :buffers (list spaces-buffer agents-buffer
                                  settings-buffer)
                   :width (plist-get layout-record :width)))
            spaces-window)
        (herdr-layout--side-window-hide layout frame)))))

(defun herdr-layout-side-window-refresh (layout frame)
  "Refresh and show LAYOUT's Side Window for FRAME when allowed.
Show a loaded empty workspace as well as an active Space.  Creation and
rendering preserve FRAME's selected window."
  (let* ((view
          (and (frame-live-p frame)
               (herdr-layout-frame-view layout frame)))
         (record (herdr-layout--side-window-record view))
         (model
          (and view (herdr-layout--side-window-available-p layout frame)
               (not (plist-get record :manual-hidden))
               (herdr-layout--side-window-renderer-available-p)
               (herdr-layout--side-window-model layout frame))))
    (if (null model)
        (herdr-layout--side-window-hide layout frame)
      (if (and (plist-member model :spaces)
               (herdr-layout--side-window-multi-renderer-available-p))
          (herdr-layout--side-window-refresh-multi
           layout frame record model)
        ;; Legacy single-zone renderer.  It is still reachable before a
        ;; Pane projection is published.
        (let* ((buffer
                (herdr-layout--ensure-side-window-buffer record 'spaces))
               (selected (frame-selected-window frame)))
          (herdr-layout-side-window-render buffer model)
          (herdr-layout--side-window-install-buffer-functions
           layout frame buffer)
          (let* ((result
                  (herdr-layout--ensure-side-window-zone
                   frame buffer (plist-get record :window) 0
                   (herdr-layout--side-window-desired-width
                    frame record)))
                 (window (car result)))
            (when (window-live-p selected)
              (select-window selected t))
            (if (window-live-p window)
                (progn
                  (herdr-layout--side-window-commit
                   layout frame
                   (list :visible t
                         :manual-hidden nil
                         :buffer buffer
                         :window window
                         :agents-buffer nil
                         :agents-window nil
                         :settings-buffer nil
                         :settings-window nil
                         :windows (list window)
                         :buffers (list buffer)
                         :width (window-total-width window)))
                  window)
              (herdr-layout--side-window-hide layout frame))))))))

(defun herdr-layout--sync-side-windows (layout payload)
  "Apply committed LAYOUT sidebar changes described by PAYLOAD."
  (let ((key (plist-get payload :terminal-key)))
    (dolist (frame (frame-list))
      (when (herdr-layout--active-frame-p frame)
        (if (not key)
            (herdr-layout-side-window-sync-frame layout frame)
          (let ((record (herdr-layout--side-window-record
                         (herdr-layout-frame-view layout frame))))
            (when (and (plist-get record :visible)
                       (not (plist-get record :manual-hidden)))
              (herdr-layout-side-window-update-terminal
               (plist-get record :buffer) (plist-get record :agents-buffer)
               payload
               (unless (eq (plist-get payload :kind) 'title)
                 (herdr-layout--side-window-model layout frame))))))))))

(defun herdr-layout-side-window-sync-frame (layout frame)
  "Synchronize LAYOUT's Side Window with FRAME's selected Tab."
  (when (and (frame-live-p frame)
             (herdr-layout--active-frame-p frame))
    (herdr-layout--remember-current-tab frame)
    (let ((state
           (herdr-layout--copy-state
            (herdr-layout--state layout))))
      (herdr-layout--sync-frame-view-selection state frame)
      (setf (herdr-layout-state layout) state))
    (let* ((view (herdr-layout-frame-view layout frame))
           (record
            (herdr-layout--side-window-record view)))
      (if (and (herdr-layout--side-window-available-p layout frame)
               (not (plist-get record :manual-hidden)))
          (herdr-layout-side-window-refresh layout frame)
        (herdr-layout--side-window-hide layout frame)))))

(defun herdr-layout-side-window-toggle (layout frame)
  "Toggle LAYOUT's Side Window for FRAME's Space or loaded empty workspace."
  (unless (herdr-layout--side-window-available-p layout frame)
    (user-error
     "Herdr Side Window is available only on a Space Tab"))
  (let* ((view (herdr-layout-frame-view layout frame))
         (record (herdr-layout--side-window-record view))
         (manual-hidden
          (not (plist-get record :manual-hidden))))
    (herdr-layout--side-window-commit
     layout frame
     (list :visible (plist-get record :visible)
           :manual-hidden manual-hidden
           :buffer (plist-get record :buffer)
           :window (plist-get record :window)
           :agents-buffer (plist-get record :agents-buffer)
           :agents-window (plist-get record :agents-window)
           :settings-buffer (plist-get record :settings-buffer)
           :settings-window (plist-get record :settings-window)
           :windows (plist-get record :windows)
           :buffers (plist-get record :buffers)
           :width (plist-get record :width)))
    (if manual-hidden
        (herdr-layout--side-window-hide layout frame)
      (herdr-layout-side-window-refresh layout frame))))

(defun herdr-layout-side-window-clear (layout)
  "Remove LAYOUT's Side Windows and kill only their dedicated buffers."
  (let* ((state
          (herdr-layout--copy-state
           (herdr-layout--state layout)))
         (buffers (herdr-layout--empty-hash #'eq)))
    (maphash
     (lambda (frame view)
       (let* ((record
               (herdr-layout--side-window-record view)))
         (dolist (buffer (plist-get record :buffers))
           (when (buffer-live-p buffer)
             (puthash buffer t buffers)))
         (herdr-layout--delete-side-window-windows
          frame record)
         (setf
          (herdr-layout-frame-view-side-window view)
          (list :visible nil
                :manual-hidden nil
                :buffer nil
                :window nil
                :agents-buffer nil
                :agents-window nil
                :settings-buffer nil
                :settings-window nil
                :windows nil
                :buffers nil))))
     (herdr-layout-ui-frame-views state))
    (setf (herdr-layout-state layout) state)
    (maphash
     (lambda (buffer _present)
       (when (herdr-layout--side-window-buffer-live-p buffer)
         (kill-buffer buffer)))
     buffers)
    layout))

(defun herdr-layout-frame-views (layout)
  "Return LAYOUT's frame-view records sorted by frame name.
The data structure supports multiple frame-views even though the first
version keeps only one active Herdr Layout frame."
  (let (views)
    (maphash
     (lambda (frame view)
       (push (list :frame frame :view view) views))
     (herdr-layout-ui-frame-views
      (herdr-layout--state layout)))
    (sort views
          (lambda (left right)
            (string<
             (frame-parameter (plist-get left :frame) 'name)
             (frame-parameter (plist-get right :frame) 'name))))))

(defun herdr-layout-active-space (layout frame)
  "Return FRAME's active Space key, or nil."
  (let ((view (herdr-layout-frame-view layout frame)))
    (and view (herdr-layout-frame-view-active-space view))))

(defun herdr-layout-current-space-key (&optional frame)
  "Return FRAME's current Herdr Space key, or nil.
Pane-aware Layout state takes precedence over the legacy Space tab marker."
  (let* ((frame (or frame (selected-frame)))
         (layout (herdr-layout--frame-layout frame))
         (view (and layout
                    (frame-live-p frame)
                    (herdr-layout-frame-view layout frame)))
         (active (and view
                      (herdr-layout-frame-view-active-space view))))
    (or active
        (herdr-layout-tab-space-key
         (herdr-layout--current-tab frame)))))

(defun herdr-layout-space-candidates (layout)
  "Return `(LABEL . SPACE-KEY)' candidates from LAYOUT's Pane projection."
  (let* ((state (herdr-layout--state layout))
         (projection
          (herdr-layout-ui-pane-projection state))
         (current
          (herdr-layout-current-space-key (selected-frame))))
    (mapcar
     (lambda (space)
       (let ((key (plist-get space :space-key)))
         (cons
          (format "%s%s (tabs=%d agents=%d)"
                  (if (equal key current) "* " "  ")
                  (or (plist-get space :name) "Unnamed Space")
                  (or (plist-get space :tab-count) 0)
                  (or (plist-get space :agent-count) 0))
          key)))
     (plist-get projection :spaces))))

(defun herdr-layout-tab-candidates (layout &optional frame)
  "Return `(LABEL . TAB-KEY)' candidates for FRAME's current Space."
  (let* ((state (herdr-layout--state layout))
         (projection
          (herdr-layout-ui-pane-projection state))
         (frame (or frame (selected-frame)))
         (view (herdr-layout-frame-view layout frame))
         (space-key
          (and view
               (herdr-layout-frame-view-active-space view)))
         (active-tab
          (and view space-key
               (herdr-layout-frame-view-active-tab-key
                view space-key)))
         (space
          (herdr-layout--pane-projection-space
           projection space-key)))
    (mapcar
     (lambda (tab)
       (let ((key (plist-get tab :tab-key)))
         (cons
          (format "%s%s"
                  (if (equal key active-tab) "* " "  ")
                  (or (plist-get tab :name) "Unnamed Tab"))
          key)))
     (plist-get space :tabs))))

(defun herdr-layout-agent-candidates (layout &optional frame)
  "Return `(LABEL . TERMINAL-KEY)' Agent candidates for FRAME's Space."
  (let* ((state (herdr-layout--state layout))
         (projection
          (herdr-layout-ui-pane-projection state))
         (space-key
          (herdr-layout-current-space-key frame))
         agents)
    (dolist (agent (plist-get projection :agents))
      (let ((path (plist-get agent :path)))
        (when (equal space-key
                     (plist-get path :space-key))
          (push
           (cons
            (format "%s [%s]"
                    (or (plist-get agent :title) "Untitled Agent")
                    (or (plist-get agent :status-word) "unknown"))
            (plist-get agent :key))
           agents))))
    (nreverse agents)))

(defun herdr-layout-neighbor-space-key (layout direction &optional frame)
  "Return the next or previous Space key in DIRECTION for FRAME."
  (let* ((state (herdr-layout--state layout))
         (spaces
          (plist-get
           (herdr-layout-ui-pane-projection state)
           :spaces))
         (keys
          (mapcar (lambda (space)
                    (plist-get space :space-key))
                  spaces))
         (current
          (herdr-layout-current-space-key frame))
         (position
          (cl-position current keys :test #'equal)))
    (when keys
      (let ((index
             (pcase direction
               ('next
                (mod (1+ (or position -1)) (length keys)))
               ('previous
                (mod (1- (or position 0)) (length keys)))
               (_
                (signal 'herdr-layout-error
                        (list "Unknown Space direction" direction))))))
        (nth index keys)))))

(defun herdr-layout-space-create-pending-p (layout frame)
  "Return non-nil when FRAME has a pending Space create transaction."
  (let ((view (herdr-layout-frame-view layout frame)))
    (and view
         (herdr-layout-frame-view-pending-space-create view))))

(defun herdr-layout-space-close-pending-p (layout frame)
  "Return non-nil when FRAME has a pending Space close transaction."
  (let ((view (herdr-layout-frame-view layout frame)))
    (and view
         (herdr-layout-frame-view-pending-space-close view))))

(defun herdr-layout-pending-space-creates (layout)
  "Return a snapshot list of LAYOUT's pending Space create transactions.
Each entry is the pending plist plus :frame.  The App supervisor uses
this public read to decide when a recovery document read is due."
  (let (pending)
    (maphash
     (lambda (frame view)
       (let ((create
              (herdr-layout-frame-view-pending-space-create view)))
         (when create
           (push (append (list :frame frame)
                         (copy-tree create t))
                 pending))))
     (herdr-layout-ui-frame-views
      (herdr-layout--state layout)))
    (nreverse pending)))

(defun herdr-layout-space-create-recovery-started
    (layout frame machine-id space-id)
  "Mark pending Space create MACHINE-ID/SPACE-ID on FRAME as reading.
Return non-nil when the pending transaction was found and updated."
  (let* ((state
          (herdr-layout--copy-state
           (herdr-layout--state layout)))
         (view
          (and (frame-live-p frame)
               (herdr-layout--frame-view state frame)))
         (pending
          (and view
               (herdr-layout-frame-view-pending-space-create
                view))))
    (when (and pending
               (equal machine-id
                      (plist-get pending :machine-id))
               (equal space-id
                      (plist-get pending :space-id)))
      (setf (herdr-layout-frame-view-pending-space-create view)
            (plist-put (copy-sequence pending)
                       :recovery-in-flight t)
            (herdr-layout-state layout) state)
      t)))

(defun herdr-layout-space-info (layout space-key)
  "Return LAYOUT's projection summary for SPACE-KEY, or nil.
The plist carries :machine, :machine-id, :name, :folder, :tab-count and
:terminal-count.  It reads only Layout's stored Session projection."
  (let* ((state (herdr-layout--state layout))
         (projection (herdr-layout-ui-projection state))
         (entry
          (and projection
               (herdr-layout--space-entry
                space-key projection)))
         (machine
          (and projection
               (cl-find-if
                (lambda (document)
                  (equal
                   (herdr-layout--data-get
                    document "machine-id")
                   (plist-get space-key :machine-id)))
                (append
                 (herdr-layout--data-get
                  projection "documents")
                 nil)))))
    (when entry
      (list :machine
            (and machine
                 (herdr-layout--data-get machine "machine"))
            :machine-id (plist-get space-key :machine-id)
            :space-id (plist-get entry :space-id)
            :name (plist-get entry :name)
            :folder (plist-get entry :folder)
            :tab-count (herdr-layout--space-tab-count entry)
            :terminal-count
            (herdr-layout--space-terminal-count entry)))))

(defun herdr-layout-space-close-descriptor (layout space-key)
  "Return the data needed to close SPACE-KEY, or nil.
The composition root uses this public projection read to build the
close transaction: :machine, :machine-id, :space-id, :name, :folder,
:version and :terminal-addresses."
  (let* ((info (herdr-layout-space-info layout space-key))
         (state (herdr-layout--state layout))
         (projection (herdr-layout-ui-projection state))
         (entry
          (and projection
               (herdr-layout--space-entry
                space-key projection))))
    (when (and info entry)
      (list :machine (plist-get info :machine)
            :machine-id (plist-get info :machine-id)
            :space-id (plist-get info :space-id)
            :name (plist-get info :name)
            :folder (plist-get info :folder)
            :tab-count (plist-get info :tab-count)
            :terminal-count (plist-get info :terminal-count)
            :terminal-addresses
            (herdr-layout--space-terminal-addresses entry)))))

;;; Frame and window mapping

(defun herdr-layout--active-frame-p (frame)
  "Return non-nil when FRAME has Layout mode enabled."
  (and (frame-live-p frame)
       (eq (frame-parameter frame 'alita-herdr-layout-mode) t)
       (gethash frame herdr-layout--active-frames)))

(defun herdr-layout--prune-dead-frames ()
  "Forget mappings for frames that Emacs has already deleted."
  (let (dead)
    (maphash
     (lambda (frame _value)
       (unless (and (frame-live-p frame)
                    (eq (frame-parameter
                         frame 'alita-herdr-layout-mode)
                        t))
         (push frame dead)))
     herdr-layout--active-frames)
    (dolist (frame dead)
      (remhash frame herdr-layout--active-frames)
      (remhash frame herdr-layout--frame-layouts)))
    (let ((layout herdr-layout--active-instance))
      (when layout
        (let ((state
               (herdr-layout--copy-state
                (herdr-layout--state layout))))
          (maphash
           (lambda (frame _view)
             (unless (frame-live-p frame)
               (remhash frame
                        (herdr-layout-ui-frame-views state))))
           (herdr-layout-ui-frame-views state))
          (setf (herdr-layout-state layout) state))))
  (hash-table-count herdr-layout--active-frames))

(defun herdr-layout-frame-mode-active-p (&optional frame)
  "Return non-nil when optional FRAME has `alita-herdr-layout-mode' enabled."
  (herdr-layout--active-frame-p (or frame (selected-frame))))

(defun herdr-layout--frame-layout (frame)
  "Return the Layout associated with FRAME, or nil."
  (and (frame-live-p frame)
       (gethash frame herdr-layout--frame-layouts)))

(defun herdr-layout--install-hooks ()
  "Install Layout's global frame/window observation hooks once."
  (dolist (hook herdr-layout--window-hooks)
    (unless (memq #'herdr-layout--on-window-change
                  (symbol-value hook))
      (add-hook hook #'herdr-layout--on-window-change)))
  (unless (memq #'herdr-layout--on-frame-created
                after-make-frame-functions)
    (add-hook 'after-make-frame-functions
              #'herdr-layout--on-frame-created))
  (unless (memq #'herdr-layout--on-frame-deleted
                delete-frame-functions)
    (add-hook 'delete-frame-functions
              #'herdr-layout--on-frame-deleted))
  (when (boundp 'tab-bar-tab-post-open-functions)
    (unless (memq #'herdr-layout--tab-post-open
                  tab-bar-tab-post-open-functions)
      (add-hook 'tab-bar-tab-post-open-functions
                #'herdr-layout--tab-post-open)))
  (when (boundp 'tab-bar-tab-post-select-functions)
    (unless (memq #'herdr-layout--on-tab-select
                  tab-bar-tab-post-select-functions)
      (add-hook 'tab-bar-tab-post-select-functions
                #'herdr-layout--on-tab-select)))
  (when (boundp 'tab-bar-tab-prevent-close-functions)
    (unless (memq #'herdr-layout--tab-prevent-close
                  tab-bar-tab-prevent-close-functions)
      (add-hook 'tab-bar-tab-prevent-close-functions
                #'herdr-layout--tab-prevent-close)))
  (herdr-layout-window-commands-install))

(defun herdr-layout--remove-hooks ()
  "Remove Layout's hooks after the last active frame exits."
  (dolist (hook herdr-layout--window-hooks)
    (remove-hook hook #'herdr-layout--on-window-change))
  (remove-hook 'after-make-frame-functions
               #'herdr-layout--on-frame-created)
  (remove-hook 'delete-frame-functions
               #'herdr-layout--on-frame-deleted)
  (when (boundp 'tab-bar-tab-post-open-functions)
    (remove-hook 'tab-bar-tab-post-open-functions
                 #'herdr-layout--tab-post-open))
  (when (boundp 'tab-bar-tab-post-select-functions)
    (remove-hook 'tab-bar-tab-post-select-functions
                 #'herdr-layout--on-tab-select))
  (when (boundp 'tab-bar-tab-prevent-close-functions)
    (remove-hook 'tab-bar-tab-prevent-close-functions
                 #'herdr-layout--tab-prevent-close))
  (herdr-layout-window-commands-uninstall))

(defun herdr-layout--tab-post-open (tab)
  "Keep a newly opened TAB ordinary and on `*scratch*'.
This runs only while at least one frame enables Herdr Layout mode.
Default `tab-bar-new-tab' behavior is untouched outside Layout frames;
inside them a fresh tab is ordinary (no `herdr-space-id' marker) and
displays `*scratch*'.  Space tabs are only created by the explicit
Space command, which marks them after this hook has run."
  (let ((frame (selected-frame)))
    (when (herdr-layout--active-frame-p frame)
      (puthash frame tab herdr-layout--frame-current-tabs)
      (herdr-layout-tab-clear-space-key tab)
      (when (eq frame (selected-frame))
        (switch-to-buffer "*scratch*")))))

(defun herdr-layout--tab-prevent-close (tab &optional _exit)
  "Prevent closing TAB when it is a Herdr Space tab in a Layout frame.
The close is routed to the composition root as a
`layout/space-close-request' so confirmation, document CAS, terminal
cleanup and recent recording follow `space.close'.  Ordinary tabs and
Space tabs on non-Layout frames keep Emacs' native close behavior."
  (when (and (not herdr-layout--suppress-prevent-close)
             (herdr-layout-tab-space-p tab))
    (let* ((frame (selected-frame))
           (layout (herdr-layout--frame-layout frame)))
      (when (and layout
                 (herdr-layout--active-frame-p frame))
        (let ((space-key (herdr-layout-tab-space-key tab)))
          (herdr-layout--emit-event
           layout 'layout/space-close-request
           (list :frame frame
                 :tab tab
                 :space-key space-key)
           (list :frame frame))
          t)))))

(defun herdr-layout--frame-window-descriptors (layout frame)
  "Return all real window descriptors for FRAME under LAYOUT."
  (let ((state (herdr-layout--state layout)))
    (mapcar
     (lambda (window)
       (herdr-layout--window-descriptor state frame window))
     (window-list frame 'no-minibuffer))))

(defun herdr-layout--refresh-frame-event (layout frame)
  "Send a full window/focus snapshot for LAYOUT and FRAME."
  (when (and (frame-live-p frame)
             (herdr-layout--active-frame-p frame))
    (let* ((selected (frame-selected-window frame))
           (payload
            (list :frame frame
                  :window selected
                  :windows
                  (herdr-layout--frame-window-descriptors
                   layout frame)))
           (context
            (list :frame-id frame
                  :window-id (and (fboundp 'window-id)
                                  (window-id selected))
                  :layout-generation 1)))
      (herdr-layout--emit-event
       layout 'layout/focus payload context))))

(defun herdr-layout--window-frame-safe (window)
  "Return WINDOW's frame when WINDOW is still live."
  (and (window-live-p window)
       (window-frame window)))

(defun herdr-layout--on-window-change
    (&optional window &rest _arguments)
  "Refresh active FRAME after WINDOW changes.
Pane Host split/delete/buffer mutations are guarded so they cannot feed a
synthetic focus event back into Layout."
  (unless (or herdr-layout--in-side-window-mutation
              herdr-layout-pane-host--in-mutation)
    (let* ((window (or (and (window-live-p window) window)
                       (selected-window)))
           (frame (herdr-layout--window-frame-safe window))
           (layout (herdr-layout--frame-layout frame)))
      (when (and layout
                 (herdr-layout--active-frame-p frame))
        (herdr-layout--refresh-frame-event layout frame)
        (when (herdr-layout-ui-pane-projection
               (herdr-layout--state layout))
          (herdr-layout-sync-pane-host-resize layout frame))))))

(defun herdr-layout--on-tab-select (previous-tab new-tab)
  "Refresh Layout after the selected frame's Tab changes."
  (unless (or herdr-layout--in-side-window-mutation
              herdr-layout-pane-host--in-mutation)
    (let* ((frame (selected-frame))
           (layout (herdr-layout--frame-layout frame)))
      (when (and layout
                 (herdr-layout--active-frame-p frame))
        (let* ((tabs
                (herdr-layout--tab-bar-entries frame))
               (current-index
                (and tabs
                     (cl-position
                      (herdr-layout--current-tab frame)
                      tabs :test #'eq)))
               (current-entry
                (and current-index
                     (nth current-index tabs)))
               (stable-current
                (gethash frame
                         herdr-layout--frame-current-tabs)))
          (herdr-layout--restore-tab-identity
           frame stable-current previous-tab)
          (herdr-layout--restore-tab-identity
           frame new-tab current-entry)
          (when (and new-tab
                     (memq new-tab tabs))
            (puthash frame new-tab
                     herdr-layout--frame-current-tabs)))
        (herdr-layout--refresh-frame-event layout frame)))))

(defun herdr-layout--on-frame-created (frame)
  "Keep hooks installed when new FRAME is created.

A new frame stays isolated until it explicitly enables
`alita-herdr-layout-mode'; this hook intentionally does not inherit mode."
  (when alita-herdr-layout-mode
    (herdr-layout--install-hooks))
  frame)

(defun herdr-layout--remove-frame-rows (state frame)
  "Remove STATE's windows and frame row belonging to FRAME."
  (let (remove)
    (maphash
     (lambda (window mapping)
       (when (eq (plist-get mapping :frame) frame)
         (push window remove)))
     (herdr-layout-ui-windows state))
    (dolist (window remove)
      (remhash window (herdr-layout-ui-windows state)))
    (remhash frame (herdr-layout-ui-frames state)))
  state)

(defun herdr-layout--cleanup-frame (layout frame &optional preserve-blank)
  "Forget FRAME's mappings in LAYOUT without closing user buffers.
PRESERVE-BLANK keeps a displayed zero Space buffer for reactivation."
  (when layout
    (let ((state (herdr-layout--copy-state
                  (herdr-layout--state layout))))
      (herdr-layout--remove-frame-rows state frame)
      (remhash frame (herdr-layout-ui-frame-views state))
      (when-let*
          ((engine
            (gethash frame
                     (herdr-layout-ui-space-states state))))
        (ignore-errors
          (herdr-layout-space-state-cleanup engine)))
      (remhash frame (herdr-layout-ui-space-states state))
      (remhash frame herdr-layout--frame-current-tabs)
      (remhash frame herdr-layout--frame-original-tab-bar-mode)
      (when (eq (plist-get (herdr-layout-ui-focus state) :frame)
                frame)
        (setf (herdr-layout-ui-focus state) nil))
      (setf (herdr-layout-state layout) state)
      (remhash frame herdr-layout--active-frames)
      (remhash frame herdr-layout--frame-layouts)
      (when (frame-live-p frame)
        (herdr-layout-pane-host-reset-frame frame nil preserve-blank)
        (set-frame-parameter frame 'alita-herdr-layout-mode nil)
        (set-frame-parameter frame 'herdr-layout nil))
      (herdr-layout-sync-watches layout)
      (herdr-layout-render-tree layout))))

(defun herdr-layout--retain-frame-view (layout frame)
  "Keep FRAME's local View on LAYOUT when the last Layout frame goes away.
Layout keeps exactly one View.  Retaining it instead of dropping it means
a frame that is opened afterwards adopts the same View rather than
starting a second, divergent one."
  (let* ((state (and layout (herdr-layout--state layout)))
         (view (and state
                    (gethash frame
                             (herdr-layout-ui-frame-views state))))
         (other
          (cl-find-if
           (lambda (candidate)
             (and (not (eq candidate frame))
                  (herdr-layout--active-frame-p candidate)))
           (hash-table-keys herdr-layout--active-frames))))
    (when (and layout view (not other))
      (let ((retained (herdr-layout--frame-view-make-copy view)))
        (setf (herdr-layout-frame-view-frame retained) nil
              (herdr-layout-retained-view layout) retained))))
  layout)

(defun herdr-layout--adopt-retained-view (layout state frame)
  "Install LAYOUT's retained View as FRAME's View when FRAME has none."
  (let ((retained (herdr-layout-retained-view layout)))
    (when (and retained (frame-live-p frame)
               (not (gethash frame
                             (herdr-layout-ui-frame-views state))))
      (let ((view (herdr-layout--frame-view-make-copy retained)))
        (setf (herdr-layout-frame-view-frame view) frame)
        (puthash frame view
                 (herdr-layout-ui-frame-views state))
        (setf (herdr-layout-retained-view layout) nil)
        view))))

(defun herdr-layout--on-frame-deleted (frame)
  "Release FRAME's Layout mappings before FRAME is deleted.
The local View survives when FRAME was the last Layout frame."
  (let ((layout (herdr-layout--frame-layout frame)))
    (when layout
      (herdr-layout--retain-frame-view layout frame))
    (herdr-layout--cleanup-frame layout frame)
    (when (zerop (herdr-layout--prune-dead-frames))
      (setq alita-herdr-layout-mode nil)
      (herdr-layout--remove-hooks)))
  frame)

(defun herdr-layout--prune-unowned-space-tabs (layout frame)
  "Remove FRAME's Space tabs scoped to machines outside LAYOUT's projection."
  (let* ((state (herdr-layout--state layout))
         (projection (herdr-layout-ui-projection state))
         (machine-ids
          (cl-loop
           for document in
           (append
            (herdr-layout--data-get projection "documents")
            nil)
           for machine-id =
           (herdr-layout--data-get document "machine-id")
           when (and (stringp machine-id)
                     (not (string-empty-p machine-id)))
           collect machine-id))
         (deletes
          (cl-loop
           for tab in (herdr-layout--tab-bar-entries frame)
           for space-key = (herdr-layout-tab-space-key tab)
           when (and space-key
                     (not
                      (member
                       (herdr-layout-key-machine-id space-key)
                       machine-ids)))
           collect space-key)))
    (when deletes
      (herdr-layout--sync-space-tabs
       layout
       (list :frame frame :delete deletes)))))

(defun herdr-layout-activate-frame (layout &optional frame)
  "Associate LAYOUT with FRAME and enable its per-frame mode."
  (let ((frame (or frame (selected-frame))))
    (unless (frame-live-p frame)
      (signal 'herdr-layout-error
              (list "Cannot activate a deleted frame" frame)))
    (let ((other
           (cl-find-if
            (lambda (candidate)
              (and (not (eq candidate frame))
                   (frame-live-p candidate)))
            (hash-table-keys herdr-layout--active-frames))))
      (when other
        (signal 'herdr-layout-error
                (list
                 "Only one Herdr Layout frame may be active at a time"
                 other frame))))
    (setq herdr-layout--active-instance layout)
    (puthash frame layout herdr-layout--frame-layouts)
    (puthash frame t herdr-layout--active-frames)
    (let ((state (herdr-layout--copy-state
                  (herdr-layout--state layout))))
      (herdr-layout--adopt-retained-view layout state frame)
      (herdr-layout--frame-view state frame)
      (setf (herdr-layout-state layout) state))
    (set-frame-parameter frame 'herdr-layout layout)
    (set-frame-parameter frame 'alita-herdr-layout-mode t)
    (when (fboundp 'tab-bar-mode)
      (unless
          (not
           (eq :missing
               (gethash
                frame
                herdr-layout--frame-original-tab-bar-mode
                :missing)))
        (puthash frame (and tab-bar-mode t)
                 herdr-layout--frame-original-tab-bar-mode))
      (tab-bar-mode 1)
      (when (and tab-bar-mode
                 (fboundp 'tab-bar-tabs)
                 (null (frame-parameter frame 'tabs)))
        ;; `tab-bar-mode' installs the UI but may leave the initial tab
        ;; lazy until tab-bar first reads it.  Materialize that ordinary
        ;; tab now so startup adoption always has a stable tab to preserve.
        (tab-bar-tabs frame)))
    (herdr-layout--install-hooks)
    (setq alita-herdr-layout-mode t)
    (herdr-layout--prune-unowned-space-tabs layout frame)
    (herdr-layout-pane-host-reclaim-empty-workspace frame)
    (herdr-layout--refresh-frame-event layout frame)
    layout))

(defun herdr-layout-deactivate-frame (&optional frame)
  "Disable Layout for FRAME while leaving all buffers open."
  (let* ((frame (or frame (selected-frame)))
         (layout (herdr-layout--frame-layout frame)))
    (when layout
      (herdr-layout--side-window-hide layout frame)
      (herdr-layout--cleanup-frame
       layout frame
       (herdr-layout--empty-workspace-p
        (herdr-layout-ui-pane-projection (herdr-layout--state layout)))))
    (remhash frame herdr-layout--active-frames)
    (remhash frame herdr-layout--frame-layouts)
    (when (frame-live-p frame)
      (set-frame-parameter frame 'alita-herdr-layout-mode nil)
      (set-frame-parameter frame 'herdr-layout nil))
    (let ((remaining (herdr-layout--prune-dead-frames)))
      (setq alita-herdr-layout-mode (and (> remaining 0) t))
      (when (zerop remaining)
        (herdr-layout--remove-hooks)))
    layout))

(defun herdr-layout-clear-space-tabs (layout)
  "Remove every Space tab owned by LAYOUT.
Only tabs marked with a Herdr Space key are removed.  Ordinary user
tabs and their buffers are left untouched.  If a Space tab is current,
tab-bar selects an ordinary tab before the last Space tab disappears."
  (dolist (frame (frame-list))
    (when (and (frame-live-p frame)
               (eq (frame-parameter frame 'herdr-layout) layout))
      (let (deletes)
        (dolist (tab (herdr-layout--tab-bar-entries frame))
          (let ((space-key (herdr-layout-tab-space-key tab)))
            (when space-key
              (push space-key deletes))))
        (when deletes
          (herdr-layout--sync-space-tabs
           layout
           (list :frame frame :delete (nreverse deletes)))))))
  layout)

(defun alita-herdr-layout-mode (&optional argument)
  "Toggle per-frame Herdr Layout mode for the selected frame.

ARGUMENT follows minor-mode conventions: positive enables only the
selected frame, zero disables only that frame, and nil toggles it.
`toggle' toggles the selected frame.  No file major mode is changed."
  (interactive (list 'toggle))
  (let* ((frame (selected-frame))
         (currently-active
          (herdr-layout--active-frame-p frame))
         (enable
          (cond
           ((eq argument 'toggle) (not currently-active))
           ((null argument) (not currently-active))
           ((integerp argument) (> argument 0))
           (t (> (prefix-numeric-value argument) 0)))))
    (if enable
        (herdr-layout-activate-frame
         (or (herdr-layout--frame-layout frame)
             herdr-layout--active-instance
             (herdr-layout-create))
         frame)
      (herdr-layout-deactivate-frame frame))
    alita-herdr-layout-mode))

(defun herdr-layout-register-window (layout window &optional frame)
  "Register real WINDOW in FRAME as part of LAYOUT."
  (let* ((frame (or frame (window-frame window)))
         (state (herdr-layout--state layout))
         (descriptor
          (herdr-layout--window-descriptor state frame window))
         (copy (herdr-layout--copy-state state)))
    (puthash window descriptor
             (herdr-layout-ui-windows copy))
    (puthash frame
             (list :active t
                   :window-count
                   (length
                    (window-list frame 'no-minibuffer))
                   :layout-generation 1)
             (herdr-layout-ui-frames copy))
    (setf (herdr-layout-state layout) copy)
    descriptor))

(defun herdr-layout-window-role (layout window)
  "Return LAYOUT's role symbol for WINDOW."
  (plist-get
   (gethash window
            (herdr-layout-ui-windows
             (herdr-layout--state layout)))
   :role))

(defun herdr-layout-window-registry (layout)
  "Return LAYOUT's window mappings sorted by frame and window id."
  (let (rows)
    (maphash
     (lambda (window mapping)
       (push (plist-put (copy-sequence mapping)
                        :window-id
                        (and (fboundp 'window-id)
                             (window-id window)))
             rows))
     (herdr-layout-ui-windows
      (herdr-layout--state layout)))
    (sort rows
          (lambda (left right)
            (string<
             (format "%s:%s"
                     (if (fboundp 'window-id)
                         (window-id (plist-get left :window))
                       0)
                     (plist-get left :role))
             (format "%s:%s"
                     (if (fboundp 'window-id)
                         (window-id (plist-get right :window))
                       0)
                     (plist-get right :role)))))))

(defun herdr-layout-focus-window (layout window)
  "Focus WINDOW and refresh LAYOUT's frame mapping."
  (unless (window-live-p window)
    (signal 'herdr-layout-error
            (list "Cannot focus a deleted window" window)))
  (select-window window)
  (herdr-layout--refresh-frame-event
   layout (window-frame window))
  (herdr-layout--state layout))

;;; Session projection and file-tree policy

(defun herdr-layout-sync-projection (layout projection)
  "Replace LAYOUT's read-only Session view with PROJECTION."
  (let* ((state
          (herdr-layout--copy-state
           (herdr-layout--state layout)))
         (result
          (herdr-layout--apply-projection
           layout state projection)))
    (herdr-layout--commit-result
     layout
     (list :state (car result)
           :effects (cdr result)))
    (herdr-layout--state layout)))

(defun herdr-layout-bind-terminal-buffer
    (layout terminal-id buffer)
  "Bind terminal-owned BUFFER to TERMINAL-ID in LAYOUT.
Pane Host windows waiting for the matching stable Terminal key are updated
without recreating their window tree."
  (unless (buffer-live-p buffer)
    (signal 'herdr-layout-error
            (list "Terminal buffer is not live" buffer)))
  (let* ((state (herdr-layout--copy-state
                 (herdr-layout--state layout)))
         (terminal
          (or (gethash terminal-id
                       (herdr-layout-ui-terminals state))
              (list :address terminal-id
                    :identity terminal-id
                    :state 'live
                    :last-seq 0
                    :attach-epoch 0
                    :connection-generation 0))))
    (with-current-buffer buffer
      (setq-local herdr-layout-buffer-role 'terminal)
      (add-hook 'kill-buffer-hook
                #'herdr-layout-pane-host-release-terminal-window nil t))
    (setq terminal (plist-put terminal :buffer buffer))
    (puthash terminal-id
             terminal
             (herdr-layout-ui-terminals state))
    (setf (herdr-layout-state layout) state)
    (let ((terminal-key (plist-get terminal :terminal-key)))
      (when terminal-key
        (dolist (frame (frame-list))
          (when (and (frame-live-p frame)
                     (herdr-layout--active-frame-p frame))
            (let* ((view (herdr-layout-frame-view layout frame))
                   (pane-projection
                    (herdr-layout-ui-pane-projection
                     (herdr-layout--state layout)))
                   (space-key
                    (and view
                         (herdr-layout-frame-view-active-space view)))
                   (tab
                    (and view space-key
                         (herdr-layout--pane-projection-tab
                          pane-projection
                          (herdr-layout-frame-view-active-tab-key
                           view space-key)))))
              (dolist (pane (plist-get tab :panes))
                (when (equal terminal-key
                             (plist-get pane :terminal-key))
                  (herdr-layout-pane-host-bind-buffer
                   frame (plist-get pane :pane-key) buffer)))))))
    (herdr-layout--align-tree state)
    buffer)))

(cl-defun herdr-layout-sync-terminals
    (layout terminals
            &key seq connection-generation subscription-epoch missed)
  "Project canonical TERMINALS into LAYOUT's non-canonical UI mirror.
TERMINALS may be Session plists or parsed JSON objects.  This API never
writes a Session registry or CWD."
  (let* ((state (herdr-layout--copy-state
                 (herdr-layout--state layout)))
         (context
          (list :connection-generation connection-generation
                :subscription-epoch subscription-epoch)))
    (if (not (herdr-layout--generation-valid-p state context))
        (progn
          (herdr-layout--mark-stale state 'generation)
          (setf (herdr-layout-state layout) state))
      (herdr-layout--commit-generation-scope state context)
      (let ((normalized
             (mapcar #'herdr-layout--normalize-terminal
                     (append terminals nil))))
        (herdr-layout--apply-terminal-snapshot
         state normalized seq)
        (setf (herdr-layout-ui-connection-state state) 'ready
              (herdr-layout-ui-session-sync-required state) nil
              (herdr-layout-state layout) state)
        (when missed
          (setf (herdr-layout-ui-missed-count state)
                (1+ (herdr-layout-ui-missed-count state))))
        (herdr-layout--align-tree state)
        (herdr-layout--sync-file-tree-ui layout)))
    (herdr-layout--state layout)))

(defun herdr-layout-terminal-state (layout terminal-id)
  "Return LAYOUT's projected state for TERMINAL-ID."
  (plist-get
   (gethash terminal-id
            (herdr-layout-ui-terminals
             (herdr-layout--state layout)))
   :state))

(defun herdr-layout-terminal-cwd (layout terminal-id)
  "Return LAYOUT's last display CWD for TERMINAL-ID.
The Session record remains the canonical CWD owner."
  (herdr-layout--terminal-display-cwd
   (herdr-layout--state layout) terminal-id))

(defun herdr-layout-tree-root (layout)
  "Return LAYOUT's file-tree root."
  (plist-get (herdr-layout-ui-tree
              (herdr-layout--state layout))
             :root))

(defun herdr-layout-tree-follow-mode (layout)
  "Return LAYOUT's tree policy: `follow' or `pinned'."
  (plist-get (herdr-layout-ui-tree
              (herdr-layout--state layout))
             :mode))

(defun herdr-layout--commit-visual-state (layout state)
  "Commit a direct UI-only STATE and synchronize LAYOUT resources."
  (setf (herdr-layout-state layout) state)
  (herdr-layout--sync-file-tree-ui layout)
  state)

(defun herdr-layout-set-tree-root (layout root)
  "Set LAYOUT's tree ROOT without changing follow mode."
  (let ((state (herdr-layout--copy-state
                (herdr-layout--state layout))))
    (herdr-layout--set-tree-root state root nil)
    (herdr-layout--commit-visual-state layout state)))

(defun herdr-layout-follow (layout)
  "Set LAYOUT to follow the current terminal CWD."
  (let* ((state (herdr-layout--copy-state
                 (herdr-layout--state layout)))
         (tree (herdr-layout-ui-tree state)))
    (setf tree (plist-put tree :mode 'follow)
          (herdr-layout-ui-tree state) tree)
    (herdr-layout--align-tree state t)
    (herdr-layout--commit-visual-state layout state)))

(defun herdr-layout-pin (layout)
  "Pin LAYOUT's tree at its current root."
  (let* ((state (herdr-layout--copy-state
                 (herdr-layout--state layout)))
         (tree (herdr-layout-ui-tree state)))
    (setf tree (plist-put tree :mode 'pinned)
          (herdr-layout-ui-tree state) tree)
    (herdr-layout--commit-visual-state layout state)))

(defun herdr-layout-resume-follow (layout)
  "Resume follow mode and realign LAYOUT to its current terminal."
  (herdr-layout-follow layout))

;;; File tree rendering and file notification

(define-derived-mode herdr-file-tree-mode special-mode "Herdr-Tree"
  "Major mode for the Herdr file tree."
  (setq-local herdr-layout-buffer-role 'tree)
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function
              (lambda (&rest _)
                (let ((layout herdr-layout--active-instance))
                  (when layout
                    (herdr-layout-render-tree layout))))))

(defun herdr-layout--ensure-tree-buffer (layout)
  "Return LAYOUT's live file-tree buffer, creating it when needed."
  (let* ((state (herdr-layout--state layout))
         (tree (herdr-layout-ui-tree state))
         (buffer (plist-get tree :buffer)))
    (unless (buffer-live-p buffer)
      (setq buffer
            (get-buffer-create " *Herdr files*"))
      (with-current-buffer buffer
        (unless (derived-mode-p 'herdr-file-tree-mode)
          (herdr-file-tree-mode))
        (setq-local herdr-layout-buffer-role 'tree))
      (let ((copy (herdr-layout--copy-state state)))
        (setf (herdr-layout-ui-tree copy)
              (plist-put (herdr-layout-ui-tree copy)
                         :buffer buffer)
              (herdr-layout-state layout) copy)))
    buffer))

(defun herdr-layout-tree-buffer (layout)
  "Return LAYOUT's file-tree buffer."
  (herdr-layout--ensure-tree-buffer layout))

(defun herdr-layout--inside-directory-p (path directory)
  "Return non-nil when PATH is DIRECTORY or is below it."
  (let ((path (file-name-as-directory
               (expand-file-name path)))
        (directory (file-name-as-directory
                    (expand-file-name directory))))
    (string-prefix-p directory path)))

(defun herdr-layout-watch-directories (layout)
  "Return LAYOUT's sorted root and expanded watch directories."
  (let* ((state (herdr-layout--state layout))
         (tree (herdr-layout-ui-tree state))
         (root (plist-get tree :root))
         (visible (plist-get tree :visible))
         directories)
    (when (and visible root (file-directory-p root))
      (push (herdr-layout--normalize-directory root)
            directories)
      (maphash
       (lambda (directory expanded)
         (when (and expanded
                    (file-directory-p directory)
                    (herdr-layout--inside-directory-p
                     directory root))
           (push (herdr-layout--normalize-directory directory)
                 directories)))
       (or (plist-get tree :expanded)
           (herdr-layout--empty-hash))))
    (sort (delete-dups directories) #'string<)))

(defun herdr-layout-active-watch-directories (layout)
  "Return directories currently watched by LAYOUT."
  (sort (hash-table-keys (herdr-layout-watches layout))
        #'string<))

(defun herdr-layout--remove-watch (layout directory)
  "Remove LAYOUT's watch for DIRECTORY."
  (when-let* ((watch (gethash directory
                              (herdr-layout-watches layout))))
    (condition-case err
        (file-notify-rm-watch watch)
      (error
       (setf (herdr-layout-last-watch-error layout) err)))
    (remhash directory (herdr-layout-watches layout))))

(defun herdr-layout--add-watch (layout directory)
  "Add a non-recursive LAYOUT watch for DIRECTORY."
  (condition-case err
      (let ((watch
             (file-notify-add-watch
              directory '(change attribute-change)
              (lambda (event)
                (herdr-layout--watch-callback
                 layout directory event)))))
        (puthash (herdr-layout--normalize-directory directory)
                 watch
                 (herdr-layout-watches layout))
        (setf (herdr-layout-last-watch-error layout) nil)
        watch)
    (error
     (setf (herdr-layout-last-watch-error layout) err)
     nil)))

(defun herdr-layout-sync-watches (layout)
  "Make LAYOUT's watches exactly match its root and expanded directories."
  (let ((desired
         (herdr-layout-watch-directories layout))
        (current
         (hash-table-keys
          (herdr-layout-watches layout))))
    (dolist (directory current)
      (unless (member directory desired)
        (herdr-layout--remove-watch layout directory)))
    (dolist (directory desired)
      (unless (gethash directory
                       (herdr-layout-watches layout))
        (herdr-layout--add-watch layout directory)))
    (herdr-layout-active-watch-directories layout)))

(defun herdr-layout--cancel-watch-timer (layout)
  "Cancel LAYOUT's pending debounce timer."
  (when-let* ((timer (herdr-layout-watch-timer layout)))
    (when (timerp timer)
      (cancel-timer timer)))
  (setf (herdr-layout-watch-timer layout) nil))

(defun herdr-layout--flush-watch-events (layout)
  "Flush LAYOUT's coalesced file-notify events once."
  (setf (herdr-layout-watch-timer layout) nil)
  (let ((events
         (sort
          (hash-table-values
           (herdr-layout-pending-watch-events layout))
          (lambda (left right)
            (string<
             (or (plist-get left :path) "")
             (or (plist-get right :path) ""))))))
    (clrhash (herdr-layout-pending-watch-events layout))
    (when events
      (let* ((batch (herdr-layout-file-notify-batch events))
             (watch-generation
              (plist-get
               (herdr-layout-ui-tree
                (herdr-layout--state layout))
               :watch-generation)))
        (herdr-layout--emit-event
         layout 'layout/file-notify
         (list :events events
               :batch batch)
         (list :watch-generation watch-generation
               :paths (plist-get batch :paths)
               :directories
               (plist-get batch :directories)))))))

(defun herdr-layout--watch-callback
    (layout directory event)
  "Queue one file-notify EVENT for watched DIRECTORY in LAYOUT."
  (when (and (gethash directory
                      (herdr-layout-watches layout))
             (plist-get
              (herdr-layout-ui-tree
               (herdr-layout--state layout))
              :visible))
    (let* ((normalized
            (pcase-let
                ((`(,_directory ,path ,action)
                  (herdr-layout--normalize-file-event event)))
              (list :directory
                    (herdr-layout--normalize-directory directory)
                    :path path
                    :action action)))
           (key (or (plist-get normalized :path) directory)))
      (puthash key normalized
               (herdr-layout-pending-watch-events layout))
      (unless (herdr-layout-watch-timer layout)
        (setf (herdr-layout-watch-timer layout)
              (run-at-time
               0.08 nil
               (lambda ()
                 (when (eq layout herdr-layout--active-instance)
                   (herdr-layout--flush-watch-events layout)))))))))

(defun herdr-layout--tree-entry-sort-predicate (left right)
  "Sort directory entries LEFT before RIGHT, then by path."
  (let ((left-dir
         (file-directory-p left))
        (right-dir
         (file-directory-p right)))
    (cond
     ((and left-dir (not right-dir)) t)
     ((and right-dir (not left-dir)) nil)
     (t (string< (file-name-nondirectory left)
                 (file-name-nondirectory right))))))

(defun herdr-layout--tree-directory-entries (directory)
  "Return DIRECTORY's safe sorted entries."
  (condition-case nil
      (sort
       (cl-remove-if
        (lambda (path)
          (member (file-name-nondirectory path)
                  '("." "..")))
        (directory-files directory t nil t))
       #'herdr-layout--tree-entry-sort-predicate)
    (error nil)))

(defun herdr-layout--insert-tree-directory
    (directory depth expanded)
  "Insert DIRECTORY at DEPTH and recurse through EXPANDED."
  (dolist (path
           (herdr-layout--tree-directory-entries directory))
    (let* ((name (file-name-nondirectory
                  (directory-file-name path)))
           (is-directory (file-directory-p path))
           (is-expanded
            (and is-directory (gethash path expanded)))
           (marker
            (if is-directory
                (if is-expanded "[-] " "[+] ")
              "    ")))
      (insert
       (propertize
        (concat (make-string (* 2 depth) ?\s)
                marker name
                (if is-directory "/" ""))
        'herdr-layout-path path
        'help-echo path
        'face (if is-directory 'font-lock-builtin-face
                 'default))
       "\n")
      (when is-expanded
        (herdr-layout--insert-tree-directory
         path (1+ depth) expanded)))))

(defun herdr-layout--tree-window-starts (buffer)
  "Return BURY window starts displaying BUFFER."
  (let (starts)
    (dolist (frame (frame-list))
      (dolist (window (window-list frame 'no-minibuffer))
        (when (eq (window-buffer window) buffer)
          (push (cons window (window-start window)) starts))))
    starts))

(defun herdr-layout-render-tree (layout)
  "Render LAYOUT's tree buffer, preserving cursor and window positions."
  (let* ((state (herdr-layout--state layout))
         (tree (herdr-layout-ui-tree state))
         (buffer (herdr-layout--ensure-tree-buffer layout))
         (visible (plist-get tree :visible)))
    (setq state (herdr-layout--state layout)
          tree (herdr-layout-ui-tree state))
    (when (and visible (buffer-live-p buffer))
      (with-current-buffer buffer
        (let* ((old-path
                (get-text-property (point) 'herdr-layout-path))
               (old-point (point))
               (starts (herdr-layout--tree-window-starts buffer))
               (inhibit-read-only t)
               (root (plist-get tree :root))
               (expanded
                (or (plist-get tree :expanded)
                    (herdr-layout--empty-hash))))
          (erase-buffer)
          (insert
           (propertize
            (format "Herdr files %s\n" (or root "(no terminal cwd)"))
            'herdr-layout-root root
            'face 'font-lock-keyword-face))
          (when (and root (file-directory-p root))
            (herdr-layout--insert-tree-directory
             root 0 expanded))
          (goto-char (point-min))
          (cond
           ((and old-path
                 (text-property-search-forward
                  'herdr-layout-path old-path t nil))
            nil)
           ((<= old-point (point-max))
            (goto-char old-point)))
          (dolist (pair starts)
            (when (and (window-live-p (car pair))
                       (eq (window-buffer (car pair)) buffer))
              (set-window-start
               (car pair)
               (min (cdr pair) (point-max))))))))
    (let ((copy (herdr-layout--copy-state
                 (herdr-layout--state layout))))
      (setf (herdr-layout-ui-tree copy)
            (plist-put (herdr-layout-ui-tree copy)
                       :dirty nil)
            (herdr-layout-ui-tree copy)
            (plist-put (herdr-layout-ui-tree copy)
                       :buffer buffer)
            (herdr-layout-state layout) copy))
    buffer))

(defun herdr-layout-show-tree (layout &optional root)
  "Show LAYOUT's existing file tree at ROOT and focus the tree window.
Layout remains the canonical owner of root and visibility; the existing
`file-tree' package owns widgets, file operations and notifications."
  (when (herdr-layout--file-tree-adapter-available-p)
    (herdr-layout-file-tree-ensure-package))
  (let* ((frame (selected-frame))
         (state (herdr-layout--copy-state
                 (herdr-layout--state layout))))
    (if root
        (herdr-layout--set-tree-root state root nil)
      ;; Opening from a file still follows the last focused Terminal.
      (herdr-layout--align-tree state t))
    (setf (herdr-layout-ui-tree state)
          (plist-put (herdr-layout-ui-tree state)
                     :visible t))
    (setf (herdr-layout-state layout) state)
    (let ((root (or (plist-get (herdr-layout-ui-tree state) :root)
                    default-directory)))
      (herdr-layout--show-file-tree-ui layout root frame))))

(defun herdr-layout-hide-tree (layout)
  "Hide LAYOUT's existing file tree and restore the pre-tree focus."
  (let* ((frame (selected-frame))
         (state (herdr-layout--copy-state
                 (herdr-layout--state layout))))
    (setf (herdr-layout-ui-tree state)
          (plist-put (herdr-layout-ui-tree state)
                     :visible nil)
          (herdr-layout-state layout) state)
    (herdr-layout--hide-file-tree-ui layout frame)))

(defun herdr-layout-close-tree (layout)
  "Hide LAYOUT's file tree without closing its reusable `*File Tree*' buffer."
  (herdr-layout-hide-tree layout)
  (herdr-layout--cancel-watch-timer layout)
  (let* ((state (herdr-layout--state layout))
         (copy (herdr-layout--copy-state state)))
    (setf (herdr-layout-ui-tree copy)
          (plist-put (herdr-layout-ui-tree copy)
                     :buffer nil)
          (herdr-layout-state layout) copy)
    nil))

(defun herdr-layout-expand-tree-directory (layout directory)
  "Expand DIRECTORY in LAYOUT and build its file watch."
  (let* ((directory
          (herdr-layout--normalize-directory directory))
         (state (herdr-layout--copy-state
                 (herdr-layout--state layout)))
         (tree (herdr-layout-ui-tree state))
         (expanded (or (plist-get tree :expanded)
                       (herdr-layout--empty-hash))))
    (puthash directory t expanded)
    (setf tree (plist-put tree :expanded expanded)
          (herdr-layout-ui-tree state) tree)
    (herdr-layout--commit-visual-state layout state)))

(defun herdr-layout-collapse-tree-directory (layout directory)
  "Collapse DIRECTORY in LAYOUT and release its and descendants' watches."
  (let* ((directory
          (herdr-layout--normalize-directory directory))
         (state (herdr-layout--copy-state
                 (herdr-layout--state layout)))
         (tree (herdr-layout-ui-tree state))
         (expanded (or (plist-get tree :expanded)
                       (herdr-layout--empty-hash)))
         (remove nil))
    (maphash
     (lambda (path _)
       (when (herdr-layout--inside-directory-p path directory)
         (push path remove)))
     expanded)
    (dolist (path remove)
      (remhash path expanded))
    (setf tree (plist-put tree :expanded expanded)
          (herdr-layout-ui-tree state) tree)
    (herdr-layout--commit-visual-state layout state)))

(defun herdr-layout-refresh-tree (layout)
  "Redraw LAYOUT's tree without changing its root."
  (herdr-layout-render-tree layout))

(provide 'herdr-layout)

;;; herdr-layout.el ends here
