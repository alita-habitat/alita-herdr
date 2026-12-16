;;; herdr-layout-file-tree.el --- Adapter for Alita File Tree -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Slice B adapter between Herdr Layout and the standalone Alita File Tree
;; plugin.  It reuses the `*File Tree*' buffer and `alita-file-tree-mode' and
;; never creates or renders the retired `*Herdr files*' tree.
;;
;; Layout remains the canonical owner of the tree root, follow/pinned
;; policy, visibility and focus intent.  This file supplies only the UI
;; bridge:
;;
;;   `herdr-layout-file-tree-root'          root provider entry point
;;   `herdr-layout-file-tree-open'          show and focus the tree
;;   `herdr-layout-file-tree-hide'          hide and restore prior focus
;;   `herdr-layout-file-tree-toggle'        explicit M-k M-b intent
;;   `herdr-layout-file-tree-set-root'      Layout root injection
;;   `herdr-layout-file-tree-refresh-root'  re-read Layout's root
;;
;; Automatic editor following is disabled only in frames where
;; `herdr-layout-frame-mode-active-p' is true.  Ordinary Emacs frames keep
;; the package's original follow behavior.  No process, socket watcher or
;; polling loop is started here.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'herdr-layout)
(require 'herdr-layout-window-commands)

(declare-function alita-file-tree "alita-file-tree" (&optional directory in-main-window))
(declare-function alita-file-tree-mode "alita-file-tree")
(declare-function alita-file-tree-show-directory "alita-file-tree" (directory))
(declare-function alita-file-tree-show-sidebar "alita-file-tree" (buffer &optional focus width))
(declare-function alita-file-tree-sync-watches "alita-file-tree")
(declare-function alita-file-tree-toggle "alita-file-tree")
(declare-function alita-file-tree-browse-root "alita-file-tree" (directory))
(declare-function alita-file-tree-schedule-follow "alita-file-tree" (frame &optional force))
(declare-function alita-file-tree-follow-editor "alita-file-tree" (sidebar force))

(defconst herdr-layout-file-tree-buffer-name "*File Tree*"
  "Name of the Alita File Tree buffer reused by this adapter.")

(eval-when-compile
  (defvar alita-file-tree-editor-window-function))

(defvar herdr-layout-file-tree--return-focus
  (make-hash-table :test #'eq)
  "Pre-tree focus per Layout frame.
Each value is a plist with :window and :buffer captured immediately
before the tree became visible.")

(defun herdr-layout-file-tree-ensure-package ()
  "Load the Alita File Tree UI and its widget library."
  (unless (or (featurep 'alita-file-tree) (locate-library "alita-file-tree"))
    (user-error "Alita File Tree is unavailable. Install alita-file-tree and activate it with package.el"))
  (require 'alita-file-tree)
  (require 'tree-widget))

(defun herdr-layout-file-tree--normalize-root (root)
  "Return ROOT as an existing directory name, or nil.
This never resolves symlinks and never reads ROOT's contents."
  (when (and (stringp root) (not (string-empty-p root)))
    (let ((expanded (expand-file-name root)))
      (when (file-directory-p expanded)
        (file-name-as-directory expanded)))))

(defun herdr-layout-file-tree--fallback-root ()
  "Return the project root for the current directory, or that directory."
  (herdr-layout-file-tree-ensure-package)
  (alita-file-tree-browse-root default-directory))

(defun herdr-layout-file-tree--layout (&optional frame)
  "Return the Layout instance associated with FRAME, or nil."
  (let ((frame (or frame (selected-frame))))
    (and (frame-live-p frame)
         (frame-parameter frame 'herdr-layout))))

(defun herdr-layout-file-tree-buffer ()
  "Return the existing `*File Tree*' buffer in `alita-file-tree-mode'.
Create the buffer only when it does not exist yet.  This adapter never
creates an alternate tree buffer."
  (herdr-layout-file-tree-ensure-package)
  (let ((buffer (get-buffer herdr-layout-file-tree-buffer-name)))
    (unless (buffer-live-p buffer)
      (setq buffer (get-buffer-create herdr-layout-file-tree-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'alita-file-tree-mode)
        (alita-file-tree-mode))
      (setq-local herdr-layout-buffer-role 'tree))
    buffer))

(defun herdr-layout-file-tree-visible-p (&optional frame)
  "Return the `*File Tree*' window on FRAME, or nil."
  (let ((buffer (get-buffer herdr-layout-file-tree-buffer-name)))
    (and (buffer-live-p buffer)
         (get-buffer-window buffer (or frame (selected-frame))))))

(defun herdr-layout-file-tree-root (layout &optional fallback)
  "Return LAYOUT's canonical tree root, FALLBACK, or a current-directory root.
Layout owns the tree root.  FALLBACK is used only when Layout has not
published a usable root yet; the final fallback is the current file's
project root, then `default-directory'."
  (or (and layout
           (herdr-layout-file-tree--normalize-root
            (herdr-layout-tree-root layout)))
      (herdr-layout-file-tree--normalize-root fallback)
      (herdr-layout-file-tree--fallback-root)))

(defun herdr-layout-file-tree--live-focus (frame tree-window)
  "Return a live pre-tree window on FRAME, excluding TREE-WINDOW."
  (let* ((entry (gethash frame herdr-layout-file-tree--return-focus))
         (window (plist-get entry :window))
         (buffer (plist-get entry :buffer))
         (buffer-window (and (buffer-live-p buffer)
                             (get-buffer-window buffer frame))))
    (or (and (window-live-p window)
             (eq (window-frame window) frame)
             (not (eq window tree-window))
             window)
        (and (window-live-p buffer-window)
             (not (eq buffer-window tree-window))
             buffer-window)
        (seq-find (lambda (candidate)
                    (and (not (eq candidate tree-window))
                         (not (window-parameter candidate 'window-side))))
                  (window-list frame 'no-minibuffer))
        (seq-find (lambda (candidate)
                    (not (eq candidate tree-window)))
                  (window-list frame 'no-minibuffer)))))

(defun herdr-layout-file-tree--restore-focus (frame tree-window)
  "Restore FRAME's live pre-tree focus, excluding TREE-WINDOW."
  (when-let* ((target (herdr-layout-file-tree--live-focus
                       frame tree-window)))
    (select-window target)))

(defun herdr-layout-file-tree-open (layout &optional frame root)
  "Show the existing `*File Tree*' for LAYOUT on FRAME and focus it.
ROOT overrides LAYOUT's canonical root when non-nil.  Opening records the
current live focus so `herdr-layout-file-tree-hide' can return to it.
This is an explicit selection intent, so it may select the tree window."
  (let* ((frame (or frame (selected-frame)))
         (layout (or layout (herdr-layout-file-tree--layout frame)))
         (root (or (herdr-layout-file-tree--normalize-root root)
                   (herdr-layout-file-tree-root layout)))
         (buffer (herdr-layout-file-tree-buffer))
         (tree-window (get-buffer-window buffer frame)))
    (unless root
      (user-error "No usable file-tree root"))
    (when (and (not (and (window-live-p tree-window)
                         (eq (selected-window) tree-window)))
               (or (not (window-live-p tree-window))
                   (null (gethash frame
                                  herdr-layout-file-tree--return-focus))))
      (puthash frame
               (list :window (selected-window)
                     :buffer (window-buffer (selected-window)))
               herdr-layout-file-tree--return-focus))
    (with-current-buffer buffer
      ;; Re-render only when the root changed or no tree widget exists.
      ;; This keeps expansion state on a plain reveal.
      (unless (and (buffer-local-value 'alita-file-tree-root-widget (current-buffer))
                   (equal (herdr-layout-file-tree--normalize-root
                           default-directory)
                          root))
        (alita-file-tree-show-directory root)))
    (let ((window (alita-file-tree-show-sidebar buffer nil)))
      (unless (window-live-p window)
        (user-error "Cannot display %s" herdr-layout-file-tree-buffer-name))
      (select-window window)
      ;; Watches are created only for a visible tree, so synchronize after
      ;; the side window exists.
      (with-current-buffer buffer
        (alita-file-tree-sync-watches))
      window)))

(defun herdr-layout-file-tree-hide (layout &optional frame)
  "Hide LAYOUT's `*File Tree*' on FRAME.
When the tree currently owns focus, restore the live pre-tree focus when
possible.  The tree buffer is kept for reuse."
  (let* ((frame (or frame (selected-frame)))
         (_layout (or layout (herdr-layout-file-tree--layout frame)))
         (buffer (get-buffer herdr-layout-file-tree-buffer-name))
         (tree-window (and (buffer-live-p buffer)
                           (get-buffer-window buffer frame))))
    (when (window-live-p tree-window)
      ;; Hiding is an explicit end of the tree interaction: return to the
      ;; live focus captured when the tree opened, even after a file was
      ;; selected from it.  Opened file buffers stay alive.
      (herdr-layout-file-tree--restore-focus frame tree-window)
      (when (and (window-live-p tree-window)
                 (> (length (window-list frame 'no-minibuffer)) 1))
        (delete-window tree-window)))
    (remhash frame herdr-layout-file-tree--return-focus)
    nil))

(defun herdr-layout-file-tree-set-root (layout root &optional _frame)
  "Inject ROOT into LAYOUT's visible `*File Tree*' without moving focus.
LAYOUT stays the canonical root owner; this is the UI update point it calls
after its own tree root changes.  The single reused tree buffer is
frame-independent, so FRAME is accepted only for integration symmetry.
ROOT may be nil, in which case LAYOUT's current root is used."
  (let* ((root (or (herdr-layout-file-tree--normalize-root root)
                   (and layout
                        (herdr-layout-file-tree--normalize-root
                         (herdr-layout-tree-root layout)))))
         (buffer (get-buffer herdr-layout-file-tree-buffer-name)))
    (when (and root (buffer-live-p buffer))
      (with-current-buffer buffer
        ;; Never select a window here: root refresh is a passive update.
        (unless (and (buffer-local-value 'alita-file-tree-root-widget (current-buffer))
                     (equal (herdr-layout-file-tree--normalize-root
                             default-directory)
                            root))
          (alita-file-tree-show-directory root)
          ;; `alita-file-tree' may schedule a follow callback on
          ;; window-state changes.  Layout owns the root, so keep the
          ;; injected value final.
          (setq default-directory root))))
    root))

(defun herdr-layout-file-tree-refresh-root (layout &optional frame)
  "Align the visible tree to LAYOUT's canonical root without moving focus."
  (herdr-layout-file-tree-set-root
   layout
   (and layout (herdr-layout-tree-root layout))
   frame))

(defun herdr-layout-file-tree-toggle (&optional layout frame root)
  "Toggle LAYOUT's existing file tree on FRAME, focusing it on open.
ROOT overrides the Layout root when supplied.  Without LAYOUT, fall back to
the ordinary `alita-file-tree-toggle' behavior for a plain Emacs frame."
  (let* ((frame (or frame (selected-frame)))
         (layout (or layout (herdr-layout-file-tree--layout frame))))
    (if (null layout)
        (progn
          (herdr-layout-file-tree-ensure-package)
          (alita-file-tree-toggle))
      (if (herdr-layout-file-tree-visible-p frame)
          (herdr-layout-file-tree-hide layout frame)
        (herdr-layout-file-tree-open layout frame root)))))

;;; Layout-frame follow-editor override

(defun herdr-layout-file-tree--follow-editor-enabled-p (frame)
  "Return non-nil when file-tree may follow the editor on FRAME.
Herdr Layout frames always receive their root from Layout and must not let
the package replace it from the selected editor window."
  (not (and (frame-live-p frame)
            (herdr-layout-frame-mode-active-p frame))))

(defun herdr-layout-file-tree--schedule-follow-advice (original frame &optional force)
  "Suppress ORIGINAL follow scheduling on Herdr Layout FRAME."
  (when (herdr-layout-file-tree--follow-editor-enabled-p frame)
    (funcall original frame force)))

(defun herdr-layout-file-tree--follow-editor-advice (original sidebar force)
  "Suppress ORIGINAL editor following for a Herdr Layout SIDEBAR."
  (when (and (window-live-p sidebar)
             (herdr-layout-file-tree--follow-editor-enabled-p
              (window-frame sidebar)))
    (funcall original sidebar force)))

(defun herdr-layout-file-tree--editor-window (frame)
  "Return FRAME's File Tree editor window under Herdr Layout.
Reuse an ordinary editor, or create one left of the Pane Host root.
Ordinary frames return nil so the package keeps its original behavior."
  (and (herdr-layout-frame-mode-active-p frame)
       (herdr-layout-window-commands-editor-window frame)))

(defun herdr-layout-file-tree--install-follow-override ()
  "Install the per-frame file-tree follow override once."
  (unless (advice-member-p
           #'herdr-layout-file-tree--schedule-follow-advice
           #'alita-file-tree-schedule-follow)
    (advice-add 'alita-file-tree-schedule-follow :around
                #'herdr-layout-file-tree--schedule-follow-advice))
  (unless (advice-member-p
           #'herdr-layout-file-tree--follow-editor-advice
           #'alita-file-tree-follow-editor)
    (advice-add 'alita-file-tree-follow-editor :around
                #'herdr-layout-file-tree--follow-editor-advice))
  (unless (eq alita-file-tree-editor-window-function
              #'herdr-layout-file-tree--editor-window)
    (setq alita-file-tree-editor-window-function
          #'herdr-layout-file-tree--editor-window)))

(if (featurep 'alita-file-tree)
    (herdr-layout-file-tree--install-follow-override)
  (with-eval-after-load 'alita-file-tree
    (herdr-layout-file-tree--install-follow-override)))

(provide 'herdr-layout-file-tree)

;;; herdr-layout-file-tree.el ends here
