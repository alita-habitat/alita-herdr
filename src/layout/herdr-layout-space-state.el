;;; herdr-layout-space-state.el --- Per-Space/Tab Herdr-managed window state  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; This file is Layout's pure Space/Tab workspace-state engine.  It owns:
;;
;;   frame -> active Space -> active Tab -> saved Herdr-managed window state
;;
;; The engine never reads Terminal bytes, Session facts or Runtime effects.
;; It never creates, reads, closes or renames tab-bar tabs.  Stable Space,
;; Tab and Pane keys come from `herdr-layout-frame-view'; Pane selection
;; hooks are data only (`selected-pane-key', `pane-order',
;; `pane-window-map').
;;
;; A workspace payload contains only FRAME's maximal Herdr-managed Pane Host
;; subtree: it starts at a Pane Host leaf, climbs while the parent contains
;; only Pane Host leaves, and stops before `frame-root-window' or any parent
;; that contains an ordinary editor window or a side window.  Ordinary Emacs
;; editing windows are independent of Space/Tab, so they are never captured,
;; replaced or resized by a switch.  Foreign side windows are observed and
;; verified, never captured, deleted, recreated or resized.
;;
;; Space/Tab switches are explicit prepared transactions.  A prepare captures
;; the old tab, pauses Layout window hooks and freezes a transaction
;; generation.  Commit or rollback must use that exact pending transaction;
;; older or repeated transactions are rejected as stale.  A failed commit
;; restores the previous active Space/Tab and Herdr-managed window state,
;; resumes hooks and then re-signals the original error.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'herdr-layout-frame-view)

(defvar herdr-layout--suppress-prevent-close)

(defconst herdr-layout-space-state--layout-hook-variables
  '(window-buffer-change-functions
    window-selection-change-functions
    window-state-change-functions
    window-configuration-change-hook)
  "Layout window/focus hooks paused during a Space/Tab transaction.")

(defconst herdr-layout-space-state-pane-key-parameter
  'herdr-layout-pane-key
  "Window parameter carrying a Layout Pane key.")

(defconst herdr-layout-space-state-window-role-parameter
  'herdr-layout-window-role
  "Window parameter carrying a Layout window role.")

;; Pane keys are Layout data attached to windows.  Registering them as
;; persistent keeps the Pane Host map recoverable from a saved window state
;; without asking Session for Pane identity.
(when (boundp 'window-persistent-parameters)
  (let ((parameters (symbol-value 'window-persistent-parameters)))
    (dolist (parameter
             (list herdr-layout-space-state-pane-key-parameter
                   herdr-layout-space-state-window-role-parameter))
      (unless (assq parameter parameters)
        (push (cons parameter t) parameters)))
    (set 'window-persistent-parameters parameters)))

(unless (get 'herdr-layout-error 'error-conditions)
  (define-error 'herdr-layout-error "Herdr layout error"))

(define-error 'herdr-layout-space-state-error
  "Herdr layout Space-state error"
  'herdr-layout-error)

(define-error 'herdr-layout-space-state-stale-transaction
  "Herdr layout Space-state transaction is stale"
  'herdr-layout-space-state-error)

(defconst herdr-layout-space-state--empty-workspace
  'herdr-layout-space-state-empty-workspace
  "Marker recording a captured Tab that had no Herdr-managed window subtree.")

;;; Data model

(cl-defstruct (herdr-layout-space-state
               (:constructor herdr-layout-space-state--make))
  frame
  spaces
  space-order
  active-space
  generation
  pending
  switch-count
  last-switch)

(cl-defstruct (herdr-layout-space-state-space
               (:constructor herdr-layout-space-state--space-make))
  space-key
  name
  folder
  tabs
  tab-order
  active-tab-key
  live-p
  revision)

(cl-defstruct (herdr-layout-space-state-tab
               (:constructor herdr-layout-space-state--tab-make))
  tab-key
  space-key
  saved-window-state
  snapshot
  pane-order
  pane-window-map
  selected-pane-key
  transaction-generation
  capture-count
  size
  live-p
  revision)

(cl-defstruct (herdr-layout-space-state-transaction
               (:constructor herdr-layout-space-state--transaction-make))
  state
  frame
  generation
  from-space
  from-tab
  target-space
  target-tab
  previous-tab-workspace
  previous-foreign
  hooks
  phase
  window-mutated)

;;; Validation and small data helpers

(defun herdr-layout-space-state--copy-key (key)
  "Return a detached copy of stable KEY."
  (copy-tree key t))

(defun herdr-layout-space-state--validate-state (state)
  "Signal unless STATE is a live Space-state engine."
  (unless (herdr-layout-space-state-p state)
    (signal 'herdr-layout-space-state-error
            (list "Not a Space-state engine" state)))
  state)

(defun herdr-layout-space-state--validate-frame (state frame)
  "Signal unless FRAME is STATE's live frame."
  (herdr-layout-space-state--validate-state state)
  (unless (eq frame (herdr-layout-space-state-frame state))
    (signal 'herdr-layout-space-state-error
            (list "Space-state frame identity mismatch"
                  :expected (herdr-layout-space-state-frame state)
                  :actual frame)))
  (unless (frame-live-p frame)
    (signal 'herdr-layout-space-state-error
            (list "Space-state frame is dead" frame)))
  frame)

(defun herdr-layout-space-state--validate-space-key (space-key)
  "Signal unless SPACE-KEY is a stable Layout Space key."
  (unless (herdr-layout-space-key-p space-key)
    (signal 'herdr-layout-space-state-error
            (list "Invalid Space key" space-key)))
  space-key)

(defun herdr-layout-space-state--validate-tab-key (space-key tab-key)
  "Signal unless TAB-KEY is a stable Layout Tab key inside SPACE-KEY."
  (unless (herdr-layout-tab-key-p tab-key)
    (signal 'herdr-layout-space-state-error
            (list "Invalid Tab key" tab-key)))
  (unless (and (equal (plist-get space-key :machine-id)
                      (plist-get tab-key :machine-id))
               (equal (plist-get space-key :space-id)
                      (plist-get tab-key :space-id)))
    (signal 'herdr-layout-space-state-error
            (list "Tab key does not belong to Space key"
                  :space-key space-key
                  :tab-key tab-key)))
  tab-key)

(defun herdr-layout-space-state--space (state space-key)
  "Return STATE's Space workspace for SPACE-KEY, or nil."
  (gethash space-key (herdr-layout-space-state-spaces state)))

(defun herdr-layout-space-state--ensure-space
    (state space-key &optional name folder)
  "Return STATE's Space workspace for SPACE-KEY, creating it when needed."
  (let ((space (herdr-layout-space-state--space state space-key)))
    (unless space
      (setq space
            (herdr-layout-space-state--space-make
             :space-key (herdr-layout-space-state--copy-key space-key)
             :name name
             :folder folder
             :tabs (make-hash-table :test #'equal)
             :tab-order nil
             :active-tab-key nil
             :live-p t
             :revision 1))
      (puthash (herdr-layout-space-state--copy-key space-key)
               space
               (herdr-layout-space-state-spaces state))
      (setf (herdr-layout-space-state-space-order state)
            (append (herdr-layout-space-state-space-order state)
                    (list (herdr-layout-space-state--copy-key space-key)))))
    space))

(defun herdr-layout-space-state--tab (state space-key tab-key)
  "Return STATE's Tab workspace for SPACE-KEY and TAB-KEY, or nil."
  (let ((space (herdr-layout-space-state--space state space-key)))
    (and space
         (gethash tab-key
                  (herdr-layout-space-state-space-tabs space)))))

(defun herdr-layout-space-state--ensure-tab (state space-key tab-key)
  "Return STATE's Tab workspace for SPACE-KEY and TAB-KEY, creating it."
  (let* ((space (herdr-layout-space-state--ensure-space state space-key))
         (tab (gethash tab-key
                       (herdr-layout-space-state-space-tabs space))))
    (unless tab
      (setq tab
            (herdr-layout-space-state--tab-make
             :tab-key (herdr-layout-space-state--copy-key tab-key)
             :space-key (herdr-layout-space-state--copy-key space-key)
             :saved-window-state nil
             :snapshot nil
             :pane-order nil
             :pane-window-map nil
             :selected-pane-key nil
             :transaction-generation
             (herdr-layout-space-state-generation state)
             :capture-count 0
             :size 0
             :live-p t
             :revision 1))
      (puthash (herdr-layout-space-state--copy-key tab-key)
               tab
               (herdr-layout-space-state-space-tabs space))
      (setf (herdr-layout-space-state-space-tab-order space)
            (append (herdr-layout-space-state-space-tab-order space)
                    (list (herdr-layout-space-state--copy-key tab-key)))))
    tab))

;;; Public lifecycle

(defun herdr-layout-space-state-create (&optional frame)
  "Create an empty Space-state engine bound to FRAME.
FRAME defaults to the selected frame.  The engine owns no buffers and no
windows until it captures a Tab workspace."
  (let ((frame (or frame (selected-frame))))
    (unless (frame-live-p frame)
      (signal 'herdr-layout-space-state-error
              (list "Cannot create Space state for a dead frame" frame)))
    (herdr-layout-space-state--make
     :frame frame
     :spaces (make-hash-table :test #'equal)
     :space-order nil
     :active-space nil
     :generation 0
     :pending nil
     :switch-count 0
     :last-switch nil)))

(defun herdr-layout-space-state-space (state space-key)
  "Return STATE's Space workspace for SPACE-KEY, or nil."
  (herdr-layout-space-state--validate-state state)
  (herdr-layout-space-state--space state space-key))

(defun herdr-layout-space-state-tab-workspace (state space-key tab-key)
  "Return STATE's Tab workspace for SPACE-KEY and TAB-KEY, or nil."
  (herdr-layout-space-state--validate-state state)
  (herdr-layout-space-state--tab state space-key tab-key))

(defun herdr-layout-space-state-create-space
    (state space-key &optional name folder)
  "Create or update STATE's Space workspace for SPACE-KEY.
NAME and FOLDER are optional display metadata.  The stable key is not
derived from either.  Existing Tab workspaces are retained."
  (herdr-layout-space-state--validate-state state)
  (herdr-layout-space-state--validate-space-key space-key)
  (let ((space
         (herdr-layout-space-state--ensure-space
          state space-key name folder)))
    (when name
      (setf (herdr-layout-space-state-space-name space) name))
    (when folder
      (setf (herdr-layout-space-state-space-folder space) folder))
    (setf (herdr-layout-space-state-space-live-p space) t)
    space))

(defun herdr-layout-space-state-rename-space
    (state space-key name &optional folder)
  "Rename STATE's Space SPACE-KEY to NAME, optionally changing FOLDER.
The stable Space key never changes; Tab workspaces are retained."
  (herdr-layout-space-state--validate-state state)
  (herdr-layout-space-state--validate-space-key space-key)
  (let ((space (herdr-layout-space-state--space state space-key)))
    (unless space
      (signal 'herdr-layout-space-state-error
              (list "Cannot rename an unknown Space" space-key)))
    (unless (or (null name) (stringp name))
      (signal 'herdr-layout-space-state-error
              (list "Space name must be a string or nil" name)))
    (setf (herdr-layout-space-state-space-name space) name)
    (when folder
      (setf (herdr-layout-space-state-space-folder space) folder))
    (cl-incf (herdr-layout-space-state-space-revision space))
    space))

(defun herdr-layout-space-state-forget-space (state space-key)
  "Forget STATE's Space workspace for SPACE-KEY.
No buffer or window is closed.  When SPACE-KEY is active, the active Space
becomes nil.  Return non-nil when a workspace was removed."
  (herdr-layout-space-state--validate-state state)
  (herdr-layout-space-state--validate-space-key space-key)
  (when (herdr-layout-space-state-pending state)
    (signal 'herdr-layout-space-state-stale-transaction
            (list "Cannot forget a Space while a switch is pending"
                  space-key)))
  (let ((space (herdr-layout-space-state--space state space-key)))
    (when space
      (remhash space-key (herdr-layout-space-state-spaces state))
      (setf (herdr-layout-space-state-space-order state)
            (cl-delete space-key
                       (herdr-layout-space-state-space-order state)
                       :test #'equal)
            (herdr-layout-space-state-space-live-p space) nil
            (herdr-layout-space-state-space-revision space)
            (1+ (herdr-layout-space-state-space-revision space)))
      (when (equal space-key
                   (herdr-layout-space-state-active-space state))
        (setf (herdr-layout-space-state-active-space state) nil))
      t)))

(defun herdr-layout-space-state-forget-tab (state space-key tab-key)
  "Forget STATE's Tab workspace for SPACE-KEY and TAB-KEY.
No buffer or window is closed.  When TAB-KEY is the active Tab of its
Space, the next surviving Tab becomes active, or nil.  Return non-nil when
a workspace was removed."
  (herdr-layout-space-state--validate-state state)
  (herdr-layout-space-state--validate-space-key space-key)
  (herdr-layout-space-state--validate-tab-key space-key tab-key)
  (when (herdr-layout-space-state-pending state)
    (signal 'herdr-layout-space-state-stale-transaction
            (list "Cannot forget a Tab while a switch is pending"
                  space-key tab-key)))
  (let ((space (herdr-layout-space-state--space state space-key)))
    (when space
      (let ((tab (gethash tab-key
                          (herdr-layout-space-state-space-tabs space))))
        (when tab
          (remhash tab-key
                   (herdr-layout-space-state-space-tabs space))
          (setf (herdr-layout-space-state-space-tab-order space)
                (cl-delete tab-key
                           (herdr-layout-space-state-space-tab-order space)
                           :test #'equal)
                (herdr-layout-space-state-tab-live-p tab) nil
                (herdr-layout-space-state-tab-revision tab)
                (1+ (herdr-layout-space-state-tab-revision tab)))
          (when (equal tab-key
                       (herdr-layout-space-state-space-active-tab-key space))
            (setf (herdr-layout-space-state-space-active-tab-key space)
                  (car (herdr-layout-space-state-space-tab-order space))))
          t)))))

(defun herdr-layout-space-state-recreate-space
    (state space-key &optional name folder)
  "Delete and recreate STATE's Space workspace for SPACE-KEY.
The stable key survives; saved Tabs do not.  User buffers and windows are
not closed.  The recreated Space starts without an active Tab."
  (herdr-layout-space-state-forget-space state space-key)
  (herdr-layout-space-state-create-space state space-key name folder))

(defun herdr-layout-space-state-delete-space (state space-key)
  "Alias for `herdr-layout-space-state-forget-space'."
  (herdr-layout-space-state-forget-space state space-key))

(defun herdr-layout-space-state-delete-tab (state space-key tab-key)
  "Alias for `herdr-layout-space-state-forget-tab'."
  (herdr-layout-space-state-forget-tab state space-key tab-key))

;;; Active lookup and update

(defun herdr-layout-space-state-active-tab-key (state)
  "Return STATE's active Tab key, or nil."
  (let ((space (herdr-layout-space-state--space
                state
                (herdr-layout-space-state-active-space state))))
    (and space
         (herdr-layout-space-state-space-active-tab-key space))))

(defun herdr-layout-space-state-active-tab-workspace (state)
  "Return STATE's active Tab workspace, or nil."
  (let* ((space (herdr-layout-space-state--space
                 state
                 (herdr-layout-space-state-active-space state)))
         (tab-key (and space
                       (herdr-layout-space-state-space-active-tab-key
                        space))))
    (and space tab-key
         (gethash tab-key
                  (herdr-layout-space-state-space-tabs space)))))

(defun herdr-layout-space-state-set-active-space (state space-key)
  "Make STATE's Space SPACE-KEY active.
SPACE-KEY must already have a workspace.  Return the Space workspace."
  (herdr-layout-space-state--validate-state state)
  (herdr-layout-space-state--validate-space-key space-key)
  (let ((space (herdr-layout-space-state--space state space-key)))
    (unless space
      (signal 'herdr-layout-space-state-error
              (list "Cannot activate an unknown Space" space-key)))
    (setf (herdr-layout-space-state-active-space state)
          (herdr-layout-space-state--copy-key space-key))
    space))

(defun herdr-layout-space-state-set-active-tab
    (state space-key tab-key)
  "Make TAB-KEY active inside SPACE-KEY and make that Space active.
The Tab workspace is created when missing.  Return the Tab workspace."
  (herdr-layout-space-state--validate-state state)
  (herdr-layout-space-state--validate-space-key space-key)
  (herdr-layout-space-state--validate-tab-key space-key tab-key)
  (let* ((space (herdr-layout-space-state--ensure-space state space-key))
         (tab (herdr-layout-space-state--ensure-tab
               state space-key tab-key)))
    (setf (herdr-layout-space-state-space-active-tab-key space)
          (herdr-layout-space-state--copy-key tab-key)
          (herdr-layout-space-state-active-space state)
          (herdr-layout-space-state--copy-key space-key))
    tab))

(defun herdr-layout-space-state-space-keys (state)
  "Return STATE's Space keys in creation order."
  (herdr-layout-space-state--validate-state state)
  (copy-sequence (herdr-layout-space-state-space-order state)))

(defun herdr-layout-space-state-tab-keys (state space-key)
  "Return STATE's Tab keys for SPACE-KEY in creation order."
  (let ((space (herdr-layout-space-state--space state space-key)))
    (and space
         (copy-sequence
          (herdr-layout-space-state-space-tab-order space)))))

;;; Hook suspension

(defun herdr-layout-space-state--layout-hook-function-p (function)
  "Return non-nil when FUNCTION belongs to Layout."
  (and (symbolp function)
       (string-prefix-p "herdr-layout" (symbol-name function))))

(defun herdr-layout-space-state--without-layout-hooks (value)
  "Return hook VALUE without Layout functions."
  (cond
   ((null value) nil)
   ((listp value)
    (cl-remove-if
     #'herdr-layout-space-state--layout-hook-function-p value))
   ((herdr-layout-space-state--layout-hook-function-p value) nil)
   (t value)))

(defun herdr-layout-space-state--pause-layout-hooks ()
  "Remove Layout functions from the global window hooks.
Return the exact saved default values for restoration."
  (let (saved)
    (dolist (hook herdr-layout-space-state--layout-hook-variables)
      (let ((original (default-value hook)))
        (push (cons hook original) saved)
        (set-default
         hook
         (herdr-layout-space-state--without-layout-hooks original))))
    (nreverse saved)))

(defun herdr-layout-space-state--resume-layout-hooks (saved)
  "Restore the exact global hook values in SAVED."
  (dolist (entry saved)
    (set-default (car entry) (cdr entry)))
  t)

(defun herdr-layout-space-state-call-with-layout-hooks-paused (function)
  "Call FUNCTION with Layout window hooks paused.
The exact original global hook values are restored by `unwind-protect',
including when FUNCTION signals."
  (let ((saved (herdr-layout-space-state--pause-layout-hooks)))
    (unwind-protect
        (funcall function)
      (herdr-layout-space-state--resume-layout-hooks saved))))

;;; Window-tree observations

(defun herdr-layout-space-state-window-children (window)
  "Return WINDOW's direct child windows in structural order."
  (let ((child (window-child window))
        children)
    (while child
      (push child children)
      (setq child (window-next-sibling child)))
    (nreverse children)))

(defun herdr-layout-space-state--subtree-leaves (window)
  "Return live leaf WINDOW objects below WINDOW."
  (if (window-live-p window)
      (list window)
    (mapcan #'herdr-layout-space-state--subtree-leaves
            (herdr-layout-space-state-window-children window))))

(defun herdr-layout-space-state--central-leaf-p (window)
  "Return non-nil when WINDOW is a live central leaf."
  (and (window-live-p window)
       (null (window-parameter window 'window-side))))

(defun herdr-layout-space-state--subtree-central-only-p (window)
  "Return non-nil when every leaf below WINDOW is a central leaf."
  (let ((leaves (herdr-layout-space-state--subtree-leaves window)))
    (and leaves
         (cl-every #'herdr-layout-space-state--central-leaf-p leaves))))

(defun herdr-layout-space-state--central-leaf-windows (frame)
  "Return every central leaf on FRAME in `window-list' order."
  (cl-remove-if-not
   #'herdr-layout-space-state--central-leaf-p
   (window-list frame 'no-minibuf)))

(defun herdr-layout-space-state-central-leaves (frame)
  "Return FRAME's central leaves in central-subtree order."
  (herdr-layout-space-state--subtree-leaves
   (herdr-layout-space-state-central-subtree frame)))

(defun herdr-layout-space-state-side-windows (frame)
  "Return every side window on FRAME."
  (cl-remove-if-not
   (lambda (window)
     (window-parameter window 'window-side))
   (window-list frame 'no-minibuf)))

(defun herdr-layout-space-state--selected-central-leaf (frame)
  "Return FRAME's selected central leaf.
When a side window is selected, select a deterministic central fallback.
The fallback reads `window-list' directly so it never re-enters the central
subtree staircase that is currently trying to resolve this leaf."
  (let ((selected (frame-selected-window frame)))
    (if (herdr-layout-space-state--central-leaf-p selected)
        selected
      (let* ((windows (herdr-layout-space-state--central-leaf-windows frame))
             (fallback
              (or (cl-find-if
                   (lambda (window)
                     (buffer-live-p (window-buffer window)))
                   windows)
                  (car windows))))
        (unless (window-live-p fallback)
          (signal 'herdr-layout-space-state-error
                  (list "No central leaf exists on frame" frame)))
        (select-window fallback t)
        fallback))))

(defun herdr-layout-space-state-central-subtree (frame)
  "Return the maximal true central subtree containing the selected leaf.
The result never contains a side window and never captures an internal
`frame-root-window'.  A live central leaf that is itself the root of a
single-window frame is allowed; this represents the leaf, not the complete
frame tree.  Climbing stops at the first parent that contains a side window
and before the frame root."
  (unless (frame-live-p frame)
    (signal 'herdr-layout-space-state-error
            (list "Cannot observe a dead frame" frame)))
  (let* ((root (frame-root-window frame))
         (node (herdr-layout-space-state--selected-central-leaf frame))
         parent)
    (when (and (eq node root)
               (not (window-live-p node)))
      (signal 'herdr-layout-space-state-error
              (list "Central subtree selection reached an internal frame root"
                    :frame frame)))
    (while (and (setq parent (window-parent node))
                (not (eq parent root))
                (herdr-layout-space-state--subtree-central-only-p parent))
      (setq node parent))
    (unless (herdr-layout-space-state--subtree-central-only-p node)
      (signal 'herdr-layout-space-state-error
              (list "Central subtree contains a side window" node)))
    (when (and (eq node root)
               (not (window-live-p node)))
      (signal 'herdr-layout-space-state-error
              (list "Refusing to capture an internal frame root" frame)))
    node))

(defun herdr-layout-space-state--managed-leaf-p (window)
  "Return non-nil when WINDOW is a live Herdr-managed Pane Host leaf."
  (and (window-live-p window)
       (null (window-parameter window 'window-side))
       (eq (window-parameter
            window herdr-layout-space-state-window-role-parameter)
           'pane-host)))

(defun herdr-layout-space-state--subtree-managed-only-p (window)
  "Return non-nil when every live leaf below WINDOW is a Pane Host leaf."
  (let ((leaves (herdr-layout-space-state--subtree-leaves window)))
    (and leaves
         (cl-every #'herdr-layout-space-state--managed-leaf-p leaves))))

(defun herdr-layout-space-state-managed-subtree (&optional frame)
  "Return FRAME's maximal Herdr-managed Pane Host window subtree, or nil.
Ordinary editor windows and side windows are outside the result.  The
walk never captures an internal `frame-root-window'; a live leaf that is
itself the single frame window is returned directly."
  (let* ((frame (or frame (selected-frame)))
         (root (and (frame-live-p frame) (frame-root-window frame)))
         (node
          (and root
               (cl-find-if
                #'herdr-layout-space-state--managed-leaf-p
                (herdr-layout-space-state--central-leaf-windows frame)))))
    (when (window-live-p node)
      (let ((parent (window-parent node)))
        (while (and parent
                    (not (eq parent root))
                    (herdr-layout-space-state--subtree-managed-only-p parent))
          (setq node parent
                parent (window-parent node))))
      node)))

(defun herdr-layout-space-state-managed-leaves (&optional frame)
  "Return FRAME's Herdr-managed Pane Host leaves in structural order."
  (let ((root (herdr-layout-space-state-managed-subtree frame)))
    (and (window-valid-p root)
         (herdr-layout-space-state--subtree-leaves root))))

(defun herdr-layout-space-state--tree-node (window)
  "Return a comparable direction/buffer tree for WINDOW."
  (if (window-live-p window)
      (list :leaf (window-buffer window))
    (let ((direction
           (cond
            ((window-combination-p window) :vertical)
            ((window-combination-p window t) :horizontal)
            (t :unknown))))
      (cons direction
            (mapcar #'herdr-layout-space-state--tree-node
                    (herdr-layout-space-state-window-children window))))))

(defun herdr-layout-space-state-window-tree (frame)
  "Return FRAME's central direction/buffer tree, excluding every side window."
  (herdr-layout-space-state--tree-node
   (herdr-layout-space-state-central-subtree frame)))

(defun herdr-layout-space-state-tree-buffers (tree)
  "Return ordered buffer objects from comparable window TREE."
  (if (eq (car-safe tree) :leaf)
      (list (cadr tree))
    (mapcan #'herdr-layout-space-state-tree-buffers (cdr tree))))

(defun herdr-layout-space-state--window-pane-key (window)
  "Return WINDOW's Layout Pane key, or nil."
  (let ((key (window-parameter
              window herdr-layout-space-state-pane-key-parameter)))
    (and key (copy-tree key t))))

(defun herdr-layout-space-state--pane-window-map (frame)
  "Return an ordered Pane key to window map for FRAME's managed leaves."
  (let (map)
    (dolist (window (herdr-layout-space-state-managed-leaves frame))
      (let ((key (herdr-layout-space-state--window-pane-key window)))
        (when key
          (push (cons key window) map))))
    (nreverse map)))

(defun herdr-layout-space-state-pane-window-map (frame)
  "Return FRAME's ordered central Pane key to window map.
This is pure Layout data read from window parameters."
  (herdr-layout-space-state--pane-window-map frame))

(defun herdr-layout-space-state--window-position (window)
  "Return WINDOW's observable buffer, point, start and flags."
  (let ((buffer (window-buffer window))
        (live (buffer-live-p (window-buffer window))))
    (list :buffer buffer
          :point (and live (ignore-errors (window-point window)))
          :start (and live (ignore-errors (window-start window)))
          :dedicated (window-dedicated-p window)
          :preserve (ignore-errors (copy-sequence
                                    (window-preserve-size window)))
          :pane-key (herdr-layout-space-state--window-pane-key window))))

(defun herdr-layout-space-state--snapshot-subtree (frame root)
  "Return a backend-neutral observation of FRAME's central subtree ROOT."
  (let* ((leaves (herdr-layout-space-state--subtree-leaves root))
         (selected (frame-selected-window frame)))
    (list :tree (herdr-layout-space-state--tree-node root)
          :positions (mapcar #'herdr-layout-space-state--window-position
                             leaves)
          :selected-buffer (and (memq selected leaves)
                                (window-buffer selected))
          :selected-index (and (memq selected leaves)
                               (cl-position selected leaves :test #'eq))
          :selected-pane-key
          (and (memq selected leaves)
               (herdr-layout-space-state--window-pane-key selected))
          :pane-order
          (cl-loop for window in leaves
                   for key =
                   (herdr-layout-space-state--window-pane-key window)
                   when key collect key))))

(defun herdr-layout-space-state-snapshot (frame)
  "Return a backend-neutral observation of FRAME's managed window subtree.
Return nil when FRAME has no Herdr-managed Pane Host subtree."
  (let ((root (herdr-layout-space-state-managed-subtree frame)))
    (and (window-valid-p root)
         (herdr-layout-space-state--snapshot-subtree frame root))))

;;; Foreign side-window invariants

(defun herdr-layout-space-state-foreign-side-snapshot (frame)
  "Return identity and property observations for FRAME's side windows.
The engine treats every side window as foreign chrome."
  (mapcar
   (lambda (window)
     (list :window window
           :buffer (window-buffer window)
           :side (window-parameter window 'window-side)
           :slot (window-parameter window 'window-slot)
           :width (window-total-width window)
           :height (window-total-height window)
           :preserve (ignore-errors
                       (copy-sequence (window-preserve-size window)))
           :dedicated (window-dedicated-p window)
           :parameters
           (copy-tree (window-parameters window) t)))
   (herdr-layout-space-state-side-windows frame)))

(defun herdr-layout-space-state-verify-foreign-side-windows
    (frame before)
  "Signal unless FRAME's side windows still match BEFORE."
  (let ((after
         (herdr-layout-space-state-foreign-side-snapshot frame)))
    (unless (equal before after)
      (signal 'herdr-layout-space-state-error
              (list "Foreign side-window invariant changed"
                    :before before
                    :after after))))
  t)

;;; Capture and restore primitives

(defun herdr-layout-space-state--ensure-valid-selected-p (frame)
  "Return non-nil when FRAME's selected window is a live central leaf."
  (let ((selected (frame-selected-window frame)))
    (and (window-live-p selected)
         (eq (window-frame selected) frame)
         (herdr-layout-space-state--central-leaf-p selected)
         (buffer-live-p (window-buffer selected)))))

(defun herdr-layout-space-state--ensure-valid-selected (frame)
  "Select a live central leaf when FRAME's selected window is unusable."
  (unless (herdr-layout-space-state--ensure-valid-selected-p frame)
    (let ((candidate
           (or (cl-find-if
                (lambda (window)
                  (buffer-live-p (window-buffer window)))
                (herdr-layout-space-state--central-leaf-windows frame))
               (car
                (herdr-layout-space-state--central-leaf-windows frame)))))
      (unless (window-live-p candidate)
        (let ((root (frame-root-window frame)))
          (when (and (window-live-p root)
                     (null (window-parameter root 'window-side)))
            (setq candidate root))))
      (unless (window-live-p candidate)
        (signal 'herdr-layout-space-state-error
                (list "No central window can be selected" frame)))
      (unless (buffer-live-p (window-buffer candidate))
        (set-window-buffer candidate (get-buffer-create "*scratch*")))
      (select-window candidate t)))
  (frame-selected-window frame))

(defun herdr-layout-space-state--reset-central-to-buffer (frame buffer)
  "Replace FRAME's central subtree with one window showing BUFFER.
This is a fixture/setup helper; Space/Tab switches only touch the
Herdr-managed Pane Host subtree."
  (unless (buffer-live-p buffer)
    (signal 'herdr-layout-space-state-error
            (list "Cannot display a dead buffer" buffer)))
  (let* ((leaf (herdr-layout-space-state--selected-central-leaf frame))
         (anchor (herdr-layout-space-state-central-subtree frame)))
    (set-window-dedicated-p leaf nil)
    (set-window-parameter
     leaf herdr-layout-space-state-pane-key-parameter nil)
    (set-window-parameter
     leaf herdr-layout-space-state-window-role-parameter nil)
    (set-window-buffer leaf buffer)
    (if (eq leaf anchor)
        (select-window leaf t)
      (let ((single-state (window-state-get leaf nil)))
        (window-state-put single-state anchor 'safe)))
    (let ((window
           (cl-find-if
            (lambda (candidate)
              (eq buffer (window-buffer candidate)))
            (herdr-layout-space-state-central-leaves frame))))
      (when (window-live-p window)
        (select-window window t)))
    (herdr-layout-space-state--ensure-valid-selected frame)))

(defun herdr-layout-space-state-select-pane-window
    (tab pane-window-map &optional windows)
  "Return TAB's fallback window from PANE-WINDOW-MAP and WINDOWS.
The order is: saved selected Pane, first surviving Pane in saved Pane
order, saved selected buffer, saved selected index, first live central
window.  This function uses data only and never signals when a candidate
disappeared."
  (let* ((windows
          (or windows (mapcar #'cdr pane-window-map)))
         (saved
          (herdr-layout-space-state-tab-selected-pane-key tab))
         (saved-window (and saved (cdr (assoc saved pane-window-map)))))
    (or (and (window-live-p saved-window) saved-window)
        (cl-loop
         for key in (herdr-layout-space-state-tab-pane-order tab)
         for pair = (assoc key pane-window-map)
         when (and pair (window-live-p (cdr pair)))
         return (cdr pair))
        (let* ((snapshot
                (herdr-layout-space-state-tab-snapshot tab))
               (buffer (plist-get snapshot :selected-buffer))
               (index (plist-get snapshot :selected-index)))
          (or (and (buffer-live-p buffer)
                   (cl-find-if
                    (lambda (window)
                      (eq buffer (window-buffer window)))
                    windows))
              (and (integerp index)
                   (< -1 index (length windows))
                   (window-live-p (nth index windows))
                   (nth index windows))
              (cl-find-if #'window-live-p windows)
              (car windows))))))

(defun herdr-layout-space-state--apply-pane-selection (frame tab)
  "Restore TAB's Pane selection on FRAME using Layout window data only."
  (let* ((map (herdr-layout-space-state--pane-window-map frame))
         (windows (herdr-layout-space-state-managed-leaves frame))
         (window (and (or windows map)
                      (herdr-layout-space-state-select-pane-window
                       tab map windows))))
    (when (window-live-p window)
      (select-window window t))
    (setf (herdr-layout-space-state-tab-pane-window-map tab)
          (copy-tree map)
          (herdr-layout-space-state-tab-selected-pane-key tab)
          (and (window-live-p window)
               (herdr-layout-space-state--window-pane-key window)))
    window))

(defun herdr-layout-space-state--object-size (object)
  "Return a cycle-safe structural size for OBJECT."
  (let ((seen (make-hash-table :test #'eq)))
    (cl-labels
        ((walk (value)
           (cond
            ((or (markerp value)
                 (bufferp value)
                 (windowp value)
                 (stringp value))
             1)
            ((consp value)
             (if (gethash value seen)
                 0
               (puthash value t seen)
               (+ 1 (walk (car value)) (walk (cdr value)))))
            ((and (vectorp value) (not (bool-vector-p value)))
             (if (gethash value seen)
                 0
               (puthash value t seen)
               (+ 1
                  (cl-loop for item across value
                           sum (walk item)))))
            ((hash-table-p value)
             (if (gethash value seen)
                 0
               (puthash value t seen)
               (+ 1
                  (cl-loop for key being the hash-keys of value
                           using (hash-values item)
                           sum (+ (walk key) (walk item))))))
            (t 1))))
      (walk object))))

(defun herdr-layout-space-state--capture-tab
    (state frame space-key tab-key generation)
  "Capture FRAME's Herdr-managed window subtree into STATE's Tab workspace.
GENERATION is recorded on the Tab workspace.  Ordinary editor windows are
never captured; a frame without a managed subtree records an empty
workspace marker."
  (let* ((space (herdr-layout-space-state--ensure-space state space-key))
         (tab (herdr-layout-space-state--ensure-tab
               state space-key tab-key))
         (root (herdr-layout-space-state-managed-subtree frame))
         (managed-p (window-valid-p root))
         (snapshot
          (and managed-p
               (herdr-layout-space-state--snapshot-subtree frame root)))
         (payload (and managed-p (window-state-get root nil))))
    (setf (herdr-layout-space-state-tab-saved-window-state tab)
          (if managed-p
              (copy-tree payload t)
            herdr-layout-space-state--empty-workspace)
          (herdr-layout-space-state-tab-snapshot tab)
          (and snapshot (copy-tree snapshot t))
          (herdr-layout-space-state-tab-pane-order tab)
          (copy-sequence (plist-get snapshot :pane-order))
          (herdr-layout-space-state-tab-pane-window-map tab)
          (and managed-p
               (herdr-layout-space-state--pane-window-map frame))
          (herdr-layout-space-state-tab-selected-pane-key tab)
          (copy-tree (plist-get snapshot :selected-pane-key) t)
          (herdr-layout-space-state-tab-transaction-generation tab)
          generation
          (herdr-layout-space-state-tab-capture-count tab)
          (1+ (herdr-layout-space-state-tab-capture-count tab))
          (herdr-layout-space-state-tab-size tab)
          (if managed-p
              (herdr-layout-space-state--object-size payload)
            0)
          (herdr-layout-space-state-tab-live-p tab) t
          (herdr-layout-space-state-tab-revision tab)
          (1+ (herdr-layout-space-state-tab-revision tab)))
    (unless (herdr-layout-space-state-active-space state)
      (herdr-layout-space-state-set-active-space state space-key))
    (unless (herdr-layout-space-state-space-active-tab-key space)
      (setf (herdr-layout-space-state-space-active-tab-key space)
            (herdr-layout-space-state--copy-key tab-key)))
    tab))

(defun herdr-layout-space-state-capture-tab
    (state frame space-key tab-key)
  "Capture FRAME's Herdr-managed window subtree for SPACE-KEY and TAB-KEY.
The payload never contains ordinary editor windows or frame chrome.  When
STATE has no active Space or Tab, the captured key becomes active.  Return
the Tab workspace."
  (herdr-layout-space-state--validate-frame state frame)
  (herdr-layout-space-state--validate-space-key space-key)
  (herdr-layout-space-state--validate-tab-key space-key tab-key)
  (herdr-layout-space-state--capture-tab
   state frame space-key tab-key
   (herdr-layout-space-state-generation state)))

(defun herdr-layout-space-state--workspace-creation-anchor (frame)
  "Return a live central window on FRAME to host a new managed subtree."
  (let* ((selected (frame-selected-window frame))
         (central (herdr-layout-space-state--central-leaf-windows frame)))
    (cond
     ((and (window-live-p selected)
           (null (window-parameter selected 'window-side))
           (not (window-minibuffer-p selected)))
      selected)
     ((car central) (car central))
     (t
      (herdr-layout-space-state--ensure-valid-selected frame)))))

(defun herdr-layout-space-state--window-region-size (window)
  "Return WINDOW's total (WIDTH . HEIGHT), or nil when not valid."
  (and (window-valid-p window)
       (cons (window-total-width window)
             (window-total-height window))))

(defun herdr-layout-space-state--restore-window-region-size (window size)
  "Restore WINDOW's total dimensions to SIZE, a (WIDTH . HEIGHT) pair.
This keeps an ordinary sibling Window's geometry unchanged when
`window-state-put' replaces an internal managed subtree with a leaf state."
  (when (and (window-valid-p window) (consp size))
    (let ((width (car size))
          (height (cdr size)))
      (when (and (integerp width)
                 (/= width (window-total-width window)))
        (ignore-errors
          (window-resize-no-error
           window (- width (window-total-width window)) t)))
      (when (and (integerp height)
                 (/= height (window-total-height window)))
        (ignore-errors
          (window-resize-no-error
           window (- height (window-total-height window)) nil)))))
  window)

(defun herdr-layout-space-state--apply-workspace-payload (frame payload)
  "Replace FRAME's Herdr-managed subtree with window-state PAYLOAD.
Ordinary editor windows and side windows are never part of PAYLOAD and
stay untouched.  When FRAME has no managed subtree, a new one is created
beside an ordinary window or adopted in a scratch/placeholder window."
  (let* ((root (herdr-layout-space-state-managed-subtree frame))
         (region (and (window-valid-p root)
                      (herdr-layout-space-state--window-region-size root))))
    (if (window-valid-p root)
        (progn
          (window-state-put (copy-tree payload t) root 'safe)
          (herdr-layout-space-state--restore-window-region-size
           (herdr-layout-space-state-managed-subtree frame)
           region))
      (let* ((anchor
              (herdr-layout-space-state--workspace-creation-anchor frame))
             (reuse
              (with-current-buffer (window-buffer anchor)
                (or (equal (buffer-name) "*scratch*")
                    (eq (buffer-local-value
                         'herdr-layout-pane-host-placeholder-role
                         (current-buffer))
                        'placeholder))))
             (window
              (if reuse
                  anchor
                (set-window-dedicated-p anchor nil)
                (let ((window-min-width window-safe-min-width)
                      (window-min-height window-safe-min-height))
                  (split-window anchor nil 'right)))))
        (set-window-dedicated-p window nil)
        (set-window-parameter
         window herdr-layout-space-state-pane-key-parameter nil)
        (set-window-parameter
         window herdr-layout-space-state-window-role-parameter nil)
        (window-state-put (copy-tree payload t) window 'safe)))))

(defun herdr-layout-space-state--reset-workspace-to-buffer (frame buffer)
  "Collapse FRAME's Herdr-managed subtree to one window showing BUFFER.
Ordinary editor windows and side windows are left untouched.  When FRAME
has no managed subtree, nothing is changed."
  (unless (buffer-live-p buffer)
    (signal 'herdr-layout-space-state-error
            (list "Cannot display a dead buffer" buffer)))
  (let ((root (herdr-layout-space-state-managed-subtree frame)))
    (when (window-valid-p root)
      (let* ((region (herdr-layout-space-state--window-region-size root))
             (leaves (herdr-layout-space-state--subtree-leaves root))
             (selected (frame-selected-window frame))
             (leaf (or (and (memq selected leaves) selected)
                       (car leaves)))
             (ordinary
              (cl-remove-if
               (lambda (window) (memq window leaves))
               (herdr-layout-space-state--central-leaf-windows frame))))
        (set-window-dedicated-p leaf nil)
        (set-window-parameter
         leaf herdr-layout-space-state-pane-key-parameter nil)
        (set-window-parameter
         leaf herdr-layout-space-state-window-role-parameter nil)
        (set-window-buffer leaf buffer)
        (if (eq leaf root)
            (select-window leaf t)
          (let ((single-state (window-state-get leaf nil)))
            (window-state-put single-state root 'safe)))
        (let ((window
               (cl-find-if
                (lambda (candidate)
                  (and (window-live-p candidate)
                       (null (window-parameter candidate 'window-side))
                       (not (memq candidate ordinary))
                       (eq buffer (window-buffer candidate))))
                (window-list frame 'no-minibuf))))
          (when (window-live-p window)
            (herdr-layout-space-state--restore-window-region-size
             window region)
            (set-window-dedicated-p window nil)
            (set-window-parameter
             window herdr-layout-space-state-pane-key-parameter nil)
            (set-window-parameter
             window herdr-layout-space-state-window-role-parameter nil)
            (select-window window t)))))))

(defun herdr-layout-space-state--clear-managed-workspace (frame)
  "Remove FRAME's Herdr-managed subtree while preserving ordinary windows.
When ordinary central windows exist, every managed leaf is deleted and
the ordinary windows stay untouched.  When the managed subtree was the
only central content, one scratch anchor is retained."
  (let* ((root (herdr-layout-space-state-managed-subtree frame))
         (leaves (and (window-valid-p root)
                      (herdr-layout-space-state--subtree-leaves root))))
    (when leaves
      (let ((ordinary
             (cl-remove-if
              (lambda (window) (memq window leaves))
              (herdr-layout-space-state--central-leaf-windows frame))))
        (if ordinary
            (dolist (window leaves)
              (when (window-live-p window)
                (set-window-dedicated-p window nil)
                (set-window-parameter
                 window herdr-layout-space-state-pane-key-parameter nil)
                (set-window-parameter
                 window herdr-layout-space-state-window-role-parameter nil)
                (condition-case nil
                    (delete-window window)
                  (error nil))))
          (herdr-layout-space-state--reset-workspace-to-buffer
           frame (get-buffer-create "*scratch*")))))))

(defun herdr-layout-space-state--restore-tab (_state frame tab generation)
  "Put TAB's saved managed window state on FRAME and record GENERATION."
  (let ((payload
         (herdr-layout-space-state-tab-saved-window-state tab)))
    (cond
     ((eq payload herdr-layout-space-state--empty-workspace)
      (herdr-layout-space-state--clear-managed-workspace frame))
     ((consp payload)
      (herdr-layout-space-state--apply-workspace-payload frame payload))
     (t
      (signal 'herdr-layout-space-state-error
              (list "Tab has no saved managed window state"
                    (herdr-layout-space-state-tab-tab-key tab)))))
    (setf (herdr-layout-space-state-tab-transaction-generation tab)
          generation
          (herdr-layout-space-state-tab-live-p tab) t)
    (herdr-layout-space-state--apply-pane-selection frame tab)
    (herdr-layout-space-state--ensure-valid-selected frame)
    tab))

;;; Transactions

(defun herdr-layout-space-state--validate-transaction
    (state transaction phase)
  "Signal unless TRANSACTION is STATE's pending and current PHASE."
  (herdr-layout-space-state--validate-state state)
  (unless (herdr-layout-space-state-transaction-p transaction)
    (signal 'herdr-layout-space-state-error
            (list "Not a Space-state transaction" transaction)))
  (unless (eq state
              (herdr-layout-space-state-transaction-state transaction))
    (signal 'herdr-layout-space-state-error
            (list "Transaction belongs to another state engine")))
  (unless (eq transaction
              (herdr-layout-space-state-pending state))
    (signal 'herdr-layout-space-state-stale-transaction
            (list "Transaction is no longer pending"
                  :transaction-generation
                  (herdr-layout-space-state-transaction-generation
                   transaction))))
  (unless (eql
           (herdr-layout-space-state-transaction-generation transaction)
           (herdr-layout-space-state-generation state))
    (signal 'herdr-layout-space-state-stale-transaction
            (list "Transaction generation is stale"
                  :transaction-generation
                  (herdr-layout-space-state-transaction-generation
                   transaction)
                  :current-generation
                  (herdr-layout-space-state-generation state))))
  (unless (eq phase
              (herdr-layout-space-state-transaction-phase transaction))
    (signal 'herdr-layout-space-state-stale-transaction
            (list "Transaction phase is stale"
                  :expected phase
                  :actual
                  (herdr-layout-space-state-transaction-phase
                   transaction))))
  transaction)

(defun herdr-layout-space-state-prepare-switch
    (state frame target-space target-tab)
  "Prepare a switch from STATE's active Tab to TARGET-SPACE/TARGET-TAB.
Capture the old Tab, pause Layout hooks, freeze a new generation and return
a pending transaction.  Preparing while another transaction is pending is
rejected as stale."
  (herdr-layout-space-state--validate-frame state frame)
  (herdr-layout-space-state--validate-space-key target-space)
  (herdr-layout-space-state--validate-tab-key target-space target-tab)
  (when (herdr-layout-space-state-pending state)
    (signal 'herdr-layout-space-state-stale-transaction
            (list "Another switch transaction is already pending"
                  :generation
                  (herdr-layout-space-state-generation state))))
  (let* ((hooks (herdr-layout-space-state--pause-layout-hooks))
         (generation (1+ (herdr-layout-space-state-generation state)))
         (from-space (herdr-layout-space-state-active-space state))
         (from-space-record
          (and from-space
               (herdr-layout-space-state--space state from-space)))
         (from-tab (and from-space-record
                        (herdr-layout-space-state-space-active-tab-key
                         from-space-record))))
    (setf (herdr-layout-space-state-generation state) generation)
    (condition-case error
        (let* ((previous
                (and from-space from-tab
                     (herdr-layout-space-state--capture-tab
                      state frame from-space from-tab generation)))
               (foreign
                (herdr-layout-space-state-foreign-side-snapshot frame))
               (transaction
                (herdr-layout-space-state--transaction-make
                 :state state
                 :frame frame
                 :generation generation
                 :from-space
                 (and from-space
                      (herdr-layout-space-state--copy-key from-space))
                 :from-tab
                 (and from-tab
                      (herdr-layout-space-state--copy-key from-tab))
                 :target-space
                 (herdr-layout-space-state--copy-key target-space)
                 :target-tab
                 (herdr-layout-space-state--copy-key target-tab)
                 :previous-tab-workspace previous
                 :previous-foreign foreign
                 :hooks hooks
                 :phase 'prepared
                 :window-mutated nil)))
          (setf (herdr-layout-space-state-pending state) transaction)
          transaction)
      (error
       (herdr-layout-space-state--resume-layout-hooks hooks)
       (setf (herdr-layout-space-state-pending state) nil)
       (signal (car error) (cdr error))))))

(defun herdr-layout-space-state--rollback-apply (state transaction)
  "Restore TRANSACTION's previous active keys and managed window state."
  (let* ((frame (herdr-layout-space-state-transaction-frame transaction))
         (previous
          (herdr-layout-space-state-transaction-previous-tab-workspace
           transaction)))
    (if previous
        (progn
          (herdr-layout-space-state--restore-tab
           state frame previous
           (herdr-layout-space-state-transaction-generation transaction))
          (let* ((space-key
                  (herdr-layout-space-state-tab-space-key previous))
                 (tab-key
                  (herdr-layout-space-state-tab-tab-key previous))
                 (space
                  (herdr-layout-space-state--ensure-space
                   state space-key)))
            (setf (herdr-layout-space-state-space-active-tab-key space)
                  (herdr-layout-space-state--copy-key tab-key)
                  (herdr-layout-space-state-active-space state)
                  (herdr-layout-space-state--copy-key space-key))))
      (when (herdr-layout-space-state-transaction-window-mutated
             transaction)
        (herdr-layout-space-state--reset-workspace-to-buffer
         frame (get-buffer-create "*scratch*"))
        (setf (herdr-layout-space-state-active-space state) nil)))
    previous))

(defun herdr-layout-space-state-commit-switch (state transaction)
  "Commit TRANSACTION on STATE and return the target Tab workspace.
The target Tab state is restored, or a fresh empty central workspace is
created when the Tab was never captured.  Any failure restores the previous
active keys and central state, resumes hooks and re-signals the error."
  (herdr-layout-space-state--validate-transaction
   state transaction 'prepared)
  (setf (herdr-layout-space-state-transaction-phase transaction)
        'committing)
  (condition-case error
      (let* ((frame
              (herdr-layout-space-state-transaction-frame transaction))
             (generation
              (herdr-layout-space-state-transaction-generation
               transaction))
             (target-space-key
              (herdr-layout-space-state-transaction-target-space
               transaction))
             (target-tab-key
              (herdr-layout-space-state-transaction-target-tab
               transaction))
             (target-space
              (herdr-layout-space-state--ensure-space
               state target-space-key))
             (target-tab
              (gethash target-tab-key
                       (herdr-layout-space-state-space-tabs
                        target-space))))
        (when (or (null target-tab)
                  (null
                   (herdr-layout-space-state-tab-saved-window-state
                    target-tab)))
          (setq target-tab
                (herdr-layout-space-state--ensure-tab
                 state target-space-key target-tab-key))
          (setf (herdr-layout-space-state-transaction-window-mutated
                 transaction)
                t)
          (herdr-layout-space-state--reset-workspace-to-buffer
           frame (get-buffer-create "*scratch*"))
          (setf (herdr-layout-space-state-tab-transaction-generation
                 target-tab)
                generation)
          (herdr-layout-space-state--apply-pane-selection
           frame target-tab))
        (when (herdr-layout-space-state-tab-saved-window-state
               target-tab)
          (unless (herdr-layout-space-state-transaction-window-mutated
                   transaction)
            (setf (herdr-layout-space-state-transaction-window-mutated
                   transaction)
                  t))
          (herdr-layout-space-state--restore-tab
           state frame target-tab generation))
        ;; The active keys change before the foreign-window check so a
        ;; failure exercises the full rollback path.
        (setf (herdr-layout-space-state-space-active-tab-key
               target-space)
              (herdr-layout-space-state--copy-key target-tab-key)
              (herdr-layout-space-state-active-space state)
              (herdr-layout-space-state--copy-key target-space-key)
              (herdr-layout-space-state-space-live-p target-space)
              t)
        (herdr-layout-space-state-verify-foreign-side-windows
         frame
         (herdr-layout-space-state-transaction-previous-foreign
          transaction))
        (herdr-layout-space-state--resume-layout-hooks
         (herdr-layout-space-state-transaction-hooks transaction))
        (setf (herdr-layout-space-state-pending state) nil
              (herdr-layout-space-state-transaction-phase transaction)
              'committed
              (herdr-layout-space-state-switch-count state)
              (1+ (herdr-layout-space-state-switch-count state))
              (herdr-layout-space-state-last-switch state)
              (list :from
                    (herdr-layout-space-state-transaction-from-space
                     transaction)
                    :from-tab
                    (herdr-layout-space-state-transaction-from-tab
                     transaction)
                    :to
                    (herdr-layout-space-state--copy-key target-space-key)
                    :to-tab
                    (herdr-layout-space-state--copy-key target-tab-key)
                    :generation generation))
        target-tab)
    (error
     (ignore-errors
       (herdr-layout-space-state--rollback-apply state transaction))
     (herdr-layout-space-state--resume-layout-hooks
      (herdr-layout-space-state-transaction-hooks transaction))
     (setf (herdr-layout-space-state-pending state) nil
           (herdr-layout-space-state-transaction-phase transaction)
           'rolled-back)
     (signal (car error) (cdr error)))))

(defun herdr-layout-space-state-rollback-switch (state transaction)
  "Roll back a prepared TRANSACTION without changing the active Tab.
The previous central state is restored and Layout hooks resume.  Return t."
  (herdr-layout-space-state--validate-transaction
   state transaction 'prepared)
  (setf (herdr-layout-space-state-transaction-phase transaction)
        'rolling-back)
  (condition-case error
      (progn
        (herdr-layout-space-state--rollback-apply state transaction)
        (herdr-layout-space-state--resume-layout-hooks
         (herdr-layout-space-state-transaction-hooks transaction))
        (setf (herdr-layout-space-state-pending state) nil
              (herdr-layout-space-state-transaction-phase transaction)
              'rolled-back)
        t)
    (error
     (herdr-layout-space-state--resume-layout-hooks
      (herdr-layout-space-state-transaction-hooks transaction))
     (setf (herdr-layout-space-state-pending state) nil
           (herdr-layout-space-state-transaction-phase transaction)
           'rolled-back)
     (signal (car error) (cdr error)))))

(defun herdr-layout-space-state-switch
    (state frame target-space target-tab)
  "Capture the current Tab and switch STATE to TARGET-SPACE/TARGET-TAB.
The full switch is one prepared transaction; a failed commit rolls back.
Return the target Tab workspace."
  (let ((transaction
         (herdr-layout-space-state-prepare-switch
          state frame target-space target-tab)))
    (herdr-layout-space-state-commit-switch state transaction)))

;;; Cleanup

(defun herdr-layout-space-state-cleanup (state)
  "Drop STATE's workspaces without closing windows or user buffers.
Any pending transaction resumes hooks first.  Fixture buffers, ordinary
windows, foreign side windows and tab-bar tabs are untouched.  Return t."
  (herdr-layout-space-state--validate-state state)
  (when-let* ((pending (herdr-layout-space-state-pending state)))
    (herdr-layout-space-state--resume-layout-hooks
     (herdr-layout-space-state-transaction-hooks pending))
    (setf (herdr-layout-space-state-transaction-phase pending) 'cancelled
          (herdr-layout-space-state-pending state) nil))
  (clrhash (herdr-layout-space-state-spaces state))
  (setf (herdr-layout-space-state-space-order state) nil
        (herdr-layout-space-state-active-space state) nil
        (herdr-layout-space-state-generation state) 0
        (herdr-layout-space-state-switch-count state) 0
        (herdr-layout-space-state-last-switch state) nil)
  (let ((frame (herdr-layout-space-state-frame state)))
    (when (frame-live-p frame)
      (ignore-errors
        (herdr-layout-space-state--ensure-valid-selected frame))))
  t)

(provide 'herdr-layout-space-state)

;;; herdr-layout-space-state.el ends here
