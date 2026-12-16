;;; herdr-layout-window-commands.el --- Conditional native window commands -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; M3-C1 conditional command-level interception for the four native Emacs
;; window commands used by Herdr:
;;
;;   `split-window-below'      -> Herdr Pane split down intent
;;   `split-window-right'      -> Herdr Pane split right intent
;;   `delete-window'           -> Herdr Pane close intent
;;   `delete-other-windows'    -> pure Layout View operation
;;
;; Interception is installed as `:around' advice on the native command
;; functions, never as a key binding.  A user key binding that still calls
;; one of those native commands keeps working; a wholly new command is
;; outside this contract.
;;
;; Interception happens only when the frame is an active Herdr Layout frame
;; and the current or explicit target Window is a Pane Host leaf.  Every
;; other case calls the original command unchanged.
;;
;; The split/close commands call the injectable
;; `herdr-layout-window-commands-dispatch-function' seam.  This slice does
;; not call `terminal.run' and does not write a Core document; the
;; composition root owns that conversion.
;;
;; `delete-other-windows' is a pure Layout View operation: it preserves the
;; highest Pane Host subtree root and its internal splits, deletes ordinary
;; windows outside it, keeps every buffer and Terminal alive, and records
;; the removed Layout-owned Side Window/File Tree as a View change so a
;; passive reconcile cannot immediately restore them.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'herdr-layout-pane-host)

(defvar herdr-layout-buffer-role)

(declare-function herdr-layout-frame-mode-active-p
                  "herdr-layout" (&optional frame))
(declare-function herdr-layout-current-pane-root
                  "herdr-layout" (layout &optional frame))
(declare-function herdr-layout-note-view-windows-removed
                  "herdr-layout"
                  (layout frame side-removed tree-removed &optional side-width))
(declare-function herdr-layout--refresh-frame-event
                  "herdr-layout" (layout frame))

(defconst herdr-layout-window-commands-commands
  '(split-window-below split-window-right delete-window delete-other-windows)
  "Native commands conditionally intercepted by this module.")

(defvar herdr-layout-window-commands-dispatch-function nil
  "Function receiving a validated Herdr Window command action plist.
The plist contains `:source', `:command', `:action', `:frame', `:layout',
`:window', `:pane-key', `:terminal-key' and, for splits, `:size'.  A
non-nil return means the action was accepted.  Set this before using
interception on a Pane Host Window.")

(defvar herdr-layout-window-commands--in-handler nil
  "Non-nil while this module runs its own `delete-other-windows' handler.
The advice calls the original commands in that state so partial window
deletion cannot re-enter interception.")

(defconst herdr-layout-window-commands--advice-table
  '((split-window-below . herdr-layout-window-commands--advice-split-window-below)
    (split-window-right . herdr-layout-window-commands--advice-split-window-right)
    (delete-window . herdr-layout-window-commands--advice-delete-window)
    (delete-other-windows . herdr-layout-window-commands--advice-delete-other-windows))
  "Native command to around-advice function table.")

;;;; Installation

(defun herdr-layout-window-commands-installed-p ()
  "Return non-nil when every intercepted command carries Herdr advice."
  (cl-every
   (lambda (entry)
     (advice-member-p (cdr entry) (car entry)))
   herdr-layout-window-commands--advice-table))

;;;###autoload
(defun herdr-layout-window-commands-install ()
  "Install conditional interception on the native window commands once.
Installing repeatedly is idempotent.  Key bindings are never changed."
  (dolist (entry herdr-layout-window-commands--advice-table)
    (unless (advice-member-p (cdr entry) (car entry))
      (advice-add (car entry) :around (cdr entry))))
  (herdr-layout-window-commands--install-structure-advice)
  t)

(defun herdr-layout-window-commands-uninstall ()
  "Remove every command-level interception installed by this module.
Uninstalling repeatedly is idempotent."
  (dolist (entry herdr-layout-window-commands--advice-table)
    (when (advice-member-p (cdr entry) (car entry))
      (advice-remove (car entry) (cdr entry))))
  (advice-remove 'window-swap-states
                 #'herdr-layout-window-commands--note-window-swap)
  t)

;;;; Native structure changes

(defun herdr-layout-window-commands--note-window-swap (&rest _arguments)
  "Coalesce a Pane layout write after a native window state swap.
`window-swap-states' moves Pane keys between Window positions without
changing the Window tree, so only the measured geometry has to be written
back.  The write seam re-reads the document itself."
  (let ((window (selected-window)))
    (when (window-live-p window)
      (herdr-layout-window-commands--layout-watch
       (window-frame window)))))

(defun herdr-layout-window-commands--install-structure-advice ()
  "Advise the native swap command that only changes Window contents."
  (when (fboundp 'window-swap-states)
    (unless (advice-member-p
             #'herdr-layout-window-commands--note-window-swap
             'window-swap-states)
      (advice-add 'window-swap-states :after
                  #'herdr-layout-window-commands--note-window-swap))))

;;;; Pure width units and width calculation

(defun herdr-layout-window-commands--displayable-children (node)
  "Return NODE's children that take part in the Layout Pane projection."
  (cl-remove-if
   (lambda (child)
     (eq (plist-get child :display-p) nil))
   (plist-get node :children)))

(defun herdr-layout-window-commands-width-units (node)
  "Return NODE's Pane Host width units.
A block is 1.  A column is the maximum child width.  A row is the sum of
child widths.  A stack contributes only its active child.  Hidden and
floating children are ignored."
  (let* ((type (and (listp node) (plist-get node :type)))
         (children
          (and (listp node)
               (herdr-layout-window-commands--displayable-children node))))
    (cond
     ((or (null node) (eq type 'block)) 1)
     ((eq type 'row)
      (if children
          (max 1 (apply #'+ (mapcar
                            #'herdr-layout-window-commands-width-units
                            children)))
        1))
     ((eq type 'column)
      (if children
          (max 1 (apply #'max (mapcar
                              #'herdr-layout-window-commands-width-units
                              children)))
        1))
     ((eq type 'stack)
      (let* ((active
              (or (cl-find-if (lambda (child)
                                (plist-get child :active))
                              children)
                  (car children))))
        (if active
            (max 1 (herdr-layout-window-commands-width-units active))
          1)))
     (children
      (max 1 (apply #'max (mapcar
                          #'herdr-layout-window-commands-width-units
                          children))))
     (t 1))))

(defun herdr-layout-window-commands-editor-width (total-width units)
  "Return the editor width for TOTAL-WIDTH and Pane Host UNITS.
Editor Window : Pane Host is 1 : UNITS, so the editor receives
TOTAL-WIDTH / (UNITS + 1) columns within Emacs Window minimums."
  (let* ((units (max 1 (or units 1)))
         (target (round (/ (float total-width) (1+ units))))
         (minimum (max 1 window-min-width))
         (maximum (max minimum (- total-width minimum))))
    (max minimum (min target maximum))))

;;;; Conditional target selection and dispatch

(defun herdr-layout-window-commands--active-layout-frame-p (frame)
  "Return non-nil when FRAME is a live, active Herdr Layout frame."
  (and (frame-live-p frame)
       (herdr-layout-frame-mode-active-p frame)
       (frame-parameter frame 'herdr-layout)))

(defun herdr-layout-window-commands--command-invocation-p (command)
  "Return non-nil when COMMAND is the currently invoked command.
Internal Lisp callers such as `window-state-put' call the same function
symbols while restoring Layout workspaces; those calls must keep the
native behavior and never route into the Pane dispatch seam."
  (or (eq this-command command)
      (eq real-this-command command)))

(defun herdr-layout-window-commands--pane-host-target-p (window)
  "Return non-nil when WINDOW is a Pane Host leaf on an active Layout frame."
  (and (herdr-layout-pane-host-window-p window)
       (herdr-layout-window-commands--active-layout-frame-p
        (window-frame window))))

(defun herdr-layout-window-commands--action (command window &optional size)
  "Return the dispatch action plist for COMMAND on WINDOW and SIZE."
  (let ((frame (window-frame window)))
    (list :source 'emacs-window-command
          :command command
          :action
          (pcase command
            ('split-window-below 'split-down)
            ('split-window-right 'split-right)
            ('delete-window 'delete-pane)
            (_ 'unknown))
          :frame frame
          :layout (frame-parameter frame 'herdr-layout)
          :window window
          :pane-key
          (copy-tree (herdr-layout-pane-host-window-pane-key window) t)
          :terminal-key
          (copy-tree (herdr-layout-pane-host-window-terminal-key window) t)
          :size size)))

(defun herdr-layout-window-commands--dispatch (command window &optional size)
  "Dispatch COMMAND for WINDOW with SIZE through the injected seam."
  (let ((function herdr-layout-window-commands-dispatch-function))
    (unless (functionp function)
      (user-error
       "Herdr Pane window command is not connected to the application"))
    (funcall function
             (herdr-layout-window-commands--action command window size))))

;;;; Advice entry points

(defun herdr-layout-window-commands--advice-split-window-below
    (original &optional size window-to-split)
  "Intercept `split-window-below' only on a Pane Host target."
  (let ((window (or window-to-split (selected-window))))
    (if (and (not herdr-layout-window-commands--in-handler)
             (herdr-layout-window-commands--command-invocation-p
              'split-window-below)
             (herdr-layout-window-commands--pane-host-target-p window))
        (herdr-layout-window-commands--dispatch
         'split-window-below window size)
      (funcall original size window-to-split))))

(defun herdr-layout-window-commands--advice-split-window-right
    (original &optional size window-to-split)
  "Intercept `split-window-right' only on a Pane Host target."
  (let ((window (or window-to-split (selected-window))))
    (if (and (not herdr-layout-window-commands--in-handler)
             (herdr-layout-window-commands--command-invocation-p
              'split-window-right)
             (herdr-layout-window-commands--pane-host-target-p window))
        (herdr-layout-window-commands--dispatch
         'split-window-right window size)
      (funcall original size window-to-split))))

(defun herdr-layout-window-commands--advice-delete-window
    (original &optional window)
  "Intercept `delete-window' only on a Pane Host target."
  (let ((window (or window (selected-window))))
    (if (and (not herdr-layout-window-commands--in-handler)
             (herdr-layout-window-commands--command-invocation-p
              'delete-window)
             (herdr-layout-window-commands--pane-host-target-p window))
        (herdr-layout-window-commands--dispatch 'delete-window window)
      (funcall original window))))

(defun herdr-layout-window-commands--advice-delete-other-windows
    (original &optional window interactive)
  "Intercept `delete-other-windows' only on a Pane Host target."
  (let ((window (or window (selected-window))))
    (if (and (not herdr-layout-window-commands--in-handler)
             (herdr-layout-window-commands--command-invocation-p
              'delete-other-windows)
             (herdr-layout-window-commands--pane-host-target-p window))
        (herdr-layout-window-commands--delete-other-windows window)
      (funcall original window interactive))))

;;;; `delete-other-windows' as a pure Layout View operation

(defun herdr-layout-window-commands--subtree-windows (root)
  "Return an `eq' hash table of ROOT and every tree descendant."
  (let ((windows (make-hash-table :test #'eq)))
    (cl-labels ((walk (window)
                  (puthash window t windows)
                  (let ((child (window-child window)))
                    (while child
                      (walk child)
                      (setq child (window-next-sibling child))))))
      (walk root))
    windows))

(defun herdr-layout-window-commands--layout-owned-side-window-p (window)
  "Return non-nil when WINDOW is a Layout-owned Side Window or File Tree."
  (and (window-live-p window)
       (window-parameter window 'window-side)
       (let ((buffer (window-buffer window)))
         (or (eq (buffer-local-value 'herdr-layout-buffer-role buffer)
                 'side-window)
             (eq (buffer-local-value 'herdr-layout-buffer-role buffer)
                 'tree)
             (window-parameter window 'herdr-layout-side-window)))))

(defun herdr-layout-window-commands--delete-other-windows (window)
  "Preserve WINDOW's highest Pane Host subtree and delete other windows.
Only Layout-owned Side Window/File Tree windows are removed among side
windows; foreign side windows are untouched.  Buffers, Core documents and
Terminals are never killed or mutated."
  (let* ((frame (window-frame window))
         (layout (frame-parameter frame 'herdr-layout))
         (root (herdr-layout-pane-host-subtree-root window)))
    (when (and layout root)
      (let ((kept (herdr-layout-window-commands--subtree-windows root))
            (side-removed nil)
            (tree-removed nil)
            (side-width nil))
        (herdr-layout-pane-host--without-focus-feedback
          (select-window window t)
          (dolist (candidate (window-list frame 'no-minibuf))
            (unless (gethash candidate kept)
              (if (window-parameter candidate 'window-side)
                  (when (herdr-layout-window-commands--layout-owned-side-window-p
                         candidate)
                    (let ((role
                           (buffer-local-value
                            'herdr-layout-buffer-role
                            (window-buffer candidate))))
                      (pcase role
                        ('side-window
                         (setq side-removed t
                               side-width (window-total-width candidate)))
                        ('tree
                         (setq tree-removed t))))
                    (ignore-errors (delete-window candidate)))
                (ignore-errors (delete-window candidate))))))
        (when (or side-removed tree-removed)
          (herdr-layout-note-view-windows-removed
           layout frame side-removed tree-removed side-width))
        (when (window-live-p window)
          (select-window window t)))
      (herdr-layout--refresh-frame-event layout frame)
      t)))

;;;; File Tree editor window

(defun herdr-layout-window-commands--ordinary-editor-window-p (window)
  "Return non-nil when WINDOW is an ordinary file editor window."
  (and (window-live-p window)
       (not (window-minibuffer-p window))
       (not (window-parameter window 'window-side))
       (not (herdr-layout-pane-host-window-p window))
       (let ((buffer (window-buffer window)))
         (not (memq (buffer-local-value 'herdr-layout-buffer-role buffer)
                    '(tree side-window terminal))))))

(defun herdr-layout-window-commands--ordinary-editor-window (frame)
  "Return FRAME's selected or first ordinary editor window, or nil."
  (or (let ((selected (frame-selected-window frame)))
        (and (herdr-layout-window-commands--ordinary-editor-window-p
              selected)
             selected))
      (cl-find-if
       #'herdr-layout-window-commands--ordinary-editor-window-p
       (window-list frame 'no-minibuffer))))

(defun herdr-layout-window-commands--pane-host-root (frame)
  "Return FRAME's highest Pane Host subtree root, or nil."
  (let ((leaf (car (herdr-layout-pane-host-windows frame))))
    (and leaf (herdr-layout-pane-host-subtree-root leaf))))

(defun herdr-layout-window-commands--window-children (window)
  "Return WINDOW's direct child windows in structural order."
  (let ((child (window-child window))
        children)
    (while child
      (push child children)
      (setq child (window-next-sibling child)))
    (nreverse children)))

(defun herdr-layout-window-commands--window-width-units (window)
  "Return WINDOW's width units from the real Pane Host split tree."
  (if (herdr-layout-pane-host-window-p window)
      1
    (let ((children
           (herdr-layout-window-commands--window-children window)))
      (cond
       ((null children) 1)
       ((null (cdr children))
        (herdr-layout-window-commands--window-width-units
         (car children)))
       ((window-combined-p (car children) t)
        (max 1 (apply #'+ (mapcar
                          #'herdr-layout-window-commands--window-width-units
                          children))))
       (t
        (max 1 (apply #'max (mapcar
                            #'herdr-layout-window-commands--window-width-units
                            children))))))))

(defun herdr-layout-window-commands--create-editor-window (frame)
  "Create an editor immediately left of FRAME's Pane Host root."
  (let* ((layout (frame-parameter frame 'herdr-layout))
         (root (herdr-layout-window-commands--pane-host-root frame))
         (node (and layout
                    (herdr-layout-current-pane-root layout frame)))
         (units (if node
                    (herdr-layout-window-commands-width-units node)
                  (herdr-layout-window-commands--window-width-units root)))
         (total (and root (window-total-width root))))
    (when (and (windowp root)
               (integerp total)
               (> total window-min-width))
      (let* ((width
              (herdr-layout-window-commands-editor-width total units))
             ;; A negative SIZE means the new Window gets WIDTH columns;
             ;; this also works when the Pane Host root is an internal
             ;; window with several Pane leaves.
             (editor (split-window root (- width) 'left)))
        (when (window-live-p editor)
          (set-window-dedicated-p editor nil)
          (set-window-buffer editor (get-buffer-create "*scratch*"))
          (set-window-parameter editor 'herdr-layout-window-role nil)
          editor)))))

(defun herdr-layout-window-commands-editor-window (frame)
  "Return FRAME's ordinary editor window on an active Layout frame.
Reuse an existing ordinary editor window.  When none exists and a Pane
Host root is present, create one immediately left of that root so the
File Tree can open a file beside the Pane Host instead of duplicating a
Terminal Window.  Return nil outside active Layout frames."
  (when (and (frame-live-p frame)
             (herdr-layout-frame-mode-active-p frame))
    (or (herdr-layout-window-commands--ordinary-editor-window frame)
        (herdr-layout-window-commands--create-editor-window frame))))

;;;; Coalesced Pane layout write-back

(defconst herdr-layout-window-commands-layout-write-delay 0.35
  "Seconds used to coalesce Pane Host layout changes into one document write.
Dragging a Window divider produces many Emacs window state changes; only the
settled geometry is handed to the write-back seam.")

(defconst herdr-layout-window-commands--layout-write-hooks
  '(window-state-change-functions window-size-change-functions)
  "Window hooks that report Pane Host size and structure changes.")

(defvar herdr-layout-window-commands-layout-write-function nil
  "Function receiving a live FRAME after Pane Host geometry settles.
The composition root installs it to write measured Pane sizes and structure
back to the document.  It must never resize or select a Window.")

(defvar herdr-layout-window-commands--layout-timer nil
  "Pending coalescing timer for Pane layout write-back.")

(defvar herdr-layout-window-commands--layout-frame nil
  "Frame waiting for its coalesced Pane layout write.")

(defun herdr-layout-window-commands--layout-hook-frame
    (frame-or-window)
  "Return a live frame for FRAME-OR-WINDOW.
Window hooks pass a frame or a window; configuration hooks pass nothing."
  (cond
   ((and (framep frame-or-window)
         (frame-live-p frame-or-window))
    frame-or-window)
   ((and (windowp frame-or-window)
         (window-live-p frame-or-window))
    (window-frame frame-or-window))
   (t (selected-frame))))

(defun herdr-layout-window-commands--layout-watch
    (&optional frame-or-window)
  "Coalesce one Pane Host layout write after an Emacs window change.
The hook only observes; the write-back seam owns document semantics.
Geometry that Pane Host itself applied from document `size.weight' shares
is skipped, so document → Window → document cannot loop."
  (when (and herdr-layout-window-commands-layout-write-function
             (not herdr-layout-pane-host--in-mutation))
    (let ((frame
           (herdr-layout-window-commands--layout-hook-frame
            frame-or-window)))
      (when (and (frame-live-p frame)
                 (herdr-layout-frame-mode-active-p frame)
                 (herdr-layout-pane-host-windows frame)
                 (not (herdr-layout-pane-host-applied-geometry-p frame)))
        (herdr-layout-window-commands-schedule-layout-write frame)))))

(defun herdr-layout-window-commands-schedule-layout-write (frame)
  "Schedule one coalesced Pane layout write for FRAME.
Repeated changes inside the delay share one write."
  (when (frame-live-p frame)
    (setq herdr-layout-window-commands--layout-frame frame)
    (unless herdr-layout-window-commands--layout-timer
      (setq herdr-layout-window-commands--layout-timer
            (run-at-time
             herdr-layout-window-commands-layout-write-delay nil
             #'herdr-layout-window-commands-flush-layout-write)))))

(defun herdr-layout-window-commands-flush-layout-write ()
  "Cancel the coalescing timer and run the write-back seam once."
  (let ((timer herdr-layout-window-commands--layout-timer)
        (frame herdr-layout-window-commands--layout-frame)
        (function
         herdr-layout-window-commands-layout-write-function))
    (setq herdr-layout-window-commands--layout-timer nil
          herdr-layout-window-commands--layout-frame nil)
    (when (timerp timer)
      (cancel-timer timer))
    (when (and (functionp function)
               (frame-live-p frame))
      (funcall function frame))))

(defun herdr-layout-window-commands-install-layout-watch ()
  "Install the Window hooks that coalesce Pane layout write-back."
  (dolist (hook herdr-layout-window-commands--layout-write-hooks)
    (unless (memq #'herdr-layout-window-commands--layout-watch
                  (symbol-value hook))
      (add-hook hook #'herdr-layout-window-commands--layout-watch))))

(defun herdr-layout-window-commands-uninstall-layout-watch ()
  "Remove Pane layout hooks and cancel the pending coalesced write."
  (dolist (hook herdr-layout-window-commands--layout-write-hooks)
    (remove-hook hook #'herdr-layout-window-commands--layout-watch))
  (when (timerp herdr-layout-window-commands--layout-timer)
    (cancel-timer herdr-layout-window-commands--layout-timer))
  (setq herdr-layout-window-commands--layout-timer nil
        herdr-layout-window-commands--layout-frame nil))

(provide 'herdr-layout-window-commands)

;;; herdr-layout-window-commands.el ends here
