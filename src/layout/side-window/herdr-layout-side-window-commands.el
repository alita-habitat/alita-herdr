;;; herdr-layout-side-window-commands.el --- Side Window interaction -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Major modes, keyboard and mouse commands for the Herdr Side Window.
;;
;; Collapsing and selecting are deliberately separate: RET selects an
;; entity through Layout, while TAB/fold buttons only change local UI state.
;; Remote actions reuse the existing Commands layer instead of inventing a
;; second path to Core or to the shared document.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'herdr-layout-side-window-model)
(require 'herdr-layout-side-window-render)

(declare-function herdr-commands-submit "herdr-commands"
                  (command &optional arguments correlation-id context))
(declare-function alita-herdr-tab-new "herdr-commands-public"
                  (&optional space-key))
(declare-function herdr-internal-side-window-context-menu
                  "herdr-commands-internal" (event))
(declare-function herdr-internal-side-window-refresh-current
                  "herdr-commands-internal" ())
(declare-function herdr-internal-side-window-next-row
                  "herdr-commands-internal" (&optional count))
(declare-function herdr-internal-side-window-previous-row
                  "herdr-commands-internal" (&optional count))
(declare-function herdr-internal-side-window-back-to-editor
                  "herdr-commands-internal" ())
(declare-function herdr-internal-side-window-help
                  "herdr-commands-internal" ())
(declare-function herdr-internal-side-window-toggle-fold-at-point
                  "herdr-commands-internal" ())
(declare-function herdr-internal-side-window-divider-drag
                  "herdr-commands-internal" (event))
(declare-function herdr-internal-side-window-spaces-ret
                  "herdr-commands-internal" ())
(declare-function herdr-internal-side-window-spaces-mouse-select
                  "herdr-commands-internal" (event))
(declare-function herdr-internal-side-window-agents-ret
                  "herdr-commands-internal" ())
(declare-function herdr-internal-side-window-agents-mouse-select
                  "herdr-commands-internal" (event))
(declare-function herdr-internal-side-window-settings-ret
                  "herdr-commands-internal" ())
(declare-function herdr-internal-side-window-settings-mouse-select
                  "herdr-commands-internal" (event))
(defvar herdr-layout-buffer-role nil)

;;;; Side window buffer discovery

(defvar herdr-layout-side-window-read-string-function #'read-string
  "Function used to prompt for Side Window names.
Tests and integrations may replace it without advising a subr.")

(defun herdr-layout-side-window--side-buffers ()
  "Return all live Side Window buffers."
  (cl-remove-if-not
   (lambda (buffer)
     (and (buffer-live-p buffer)
          (eq (buffer-local-value 'herdr-layout-buffer-role buffer)
              'side-window)))
   (buffer-list)))

(defun herdr-layout-side-window--refresh-side-buffers ()
  "Redraw every live Side Window buffer from its stored model."
  (let ((buffers (herdr-layout-side-window--side-buffers))
        (current (current-buffer)))
    (unless (memq current buffers)
      (push current buffers))
    (dolist (buffer buffers)
      (when (buffer-live-p buffer)
        (condition-case nil
            (herdr-layout-side-window-redraw buffer)
          (error nil))))))

(defun herdr-layout-side-window-buffers ()
  "Return every live Side Window buffer and is safe for integration."
  (herdr-layout-side-window--side-buffers))

;;;; Dispatch

(defun herdr-layout-side-window-dispatch-hit (hit)
  "Submit the validated entity HIT through the buffer-local dispatcher.
Return the canonical hit plist, or nil when HIT is stale/malformed.
Signal `user-error' when a valid entity hit has no installed dispatcher."
  (when-let* ((canonical
               (herdr-layout-side-window--canonical-hit
                hit herdr-layout-side-window--model)))
    (if (memq (plist-get canonical :kind) '(space tab pane agent))
        (let ((function herdr-layout-side-window-dispatch-function))
          (unless (functionp function)
            (user-error
             "No Herdr Side Window action dispatcher is installed"))
          (funcall function (copy-tree canonical t))
          canonical)
      canonical)))

;;;; Local UI actions

(defun herdr-layout-side-window-toggle-compact ()
  "Toggle compact Side Window rows."
  (setq herdr-layout-side-window--compact
        (not herdr-layout-side-window--compact))
  (herdr-layout-side-window--refresh-side-buffers))

(defun herdr-layout-side-window-toggle-guides ()
  "Toggle tree guide lines."
  (setq herdr-layout-side-window--guides
        (not herdr-layout-side-window--guides))
  (herdr-layout-side-window--refresh-side-buffers))

(defun herdr-layout-side-window-open-settings ()
  "Open the Side Window settings chooser."
  (let ((done nil))
    (while (not done)
      (let ((choice
             (completing-read
              "Sidebar settings: "
              (list (format "Compact rows: %s"
                            (if herdr-layout-side-window--compact
                                "on" "off"))
                    (format "Tree guides: %s"
                            (if herdr-layout-side-window--guides
                                "on" "off"))
                    "Done")
              nil t)))
        (pcase choice
          ((pred (string-prefix-p "Compact rows"))
           (herdr-layout-side-window-toggle-compact))
          ((pred (string-prefix-p "Tree guides"))
           (herdr-layout-side-window-toggle-guides))
          (_ (setq done t)))))))

;;;; Remote command actions

(defun herdr-layout-side-window--require-commands ()
  "Signal a clear error when the Commands layer is not loaded."
  (unless (fboundp 'herdr-commands-submit)
    (user-error "Herdr commands are not available in this session")))

(defun herdr-layout-side-window--new-space ()
  "Prompt for and submit a new Space through the Commands layer."
  (herdr-layout-side-window--require-commands)
  (let* ((default-name
          (file-name-nondirectory
           (directory-file-name default-directory)))
         (name (string-trim
                (read-string "New Space name: " default-name))))
    (when (string-empty-p name)
      (user-error "A Space name is required"))
    (herdr-commands-submit
     'herdr-space-new
     (list :name name :folder default-directory))))

(defun herdr-layout-side-window--new-tab (hit)
  "Create a Tab in the Space named by HIT using `alita-herdr-tab-new'.
The public command owns the name prompt, so the mouse path and M-x
share exactly the same interaction."
  (herdr-layout-side-window--require-commands)
  (if-let* ((space-key (plist-get hit :space-key)))
      (alita-herdr-tab-new (copy-tree space-key t))
    (user-error "No Space is associated with this Side Window action")))

(defun herdr-layout-side-window--rename-space (hit)
  "Prompt for and submit a rename of the Space named by HIT."
  (herdr-layout-side-window--require-commands)
  (let* ((key (plist-get hit :space-key))
         (space (herdr-layout-side-window--find-space
                 herdr-layout-side-window--model key))
         (current (and space (plist-get space :name)))
         (name (string-trim
                (funcall herdr-layout-side-window-read-string-function
                         (format "Rename Space%s (empty for automatic): "
                                 (if current (format " %s" current) ""))
                         (or current "")))))
    (herdr-commands-submit
     'herdr-space-rename
     (list :space-key (copy-tree key t) :name name))))

(defun herdr-layout-side-window--rename-tab (hit)
  "Prompt for and submit a rename of the Tab named by HIT."
  (herdr-layout-side-window--require-commands)
  (let* ((key (plist-get hit :tab-key))
         (tab (herdr-layout-side-window--find-tab
               herdr-layout-side-window--model key))
         (current (and tab (plist-get tab :name)))
         (name (string-trim
                (funcall herdr-layout-side-window-read-string-function
                         (format "Rename Tab%s (empty for automatic): "
                                 (if current (format " %s" current) ""))
                         (or current "")))))
    (herdr-commands-submit
     'herdr-tab-rename
     (list :tab-key (copy-tree key t) :name name))))

;;;; Activating a hit

(defun herdr-layout-side-window-activate-hit (hit)
  "Activate the canonical HIT in the current Side Window buffer."
  (when-let* ((canonical
               (herdr-layout-side-window--canonical-hit
                hit herdr-layout-side-window--model)))
    (pcase (plist-get canonical :action)
      ((or 'space-toggle 'tab-toggle)
       (herdr-layout-side-window-toggle-fold canonical))
      ('settings
       (herdr-layout-side-window-open-settings))
      ('compact-toggle
       (herdr-layout-side-window-toggle-compact))
      ('guides-toggle
       (herdr-layout-side-window-toggle-guides))
      ('space-new
       (herdr-layout-side-window--new-space))
      ('tab-new
       (herdr-layout-side-window--new-tab canonical))
      ('agent-focus
       (herdr-layout-side-window--mark-agent-seen
        (plist-get canonical :key))
       (herdr-layout-side-window-dispatch-hit canonical))
      (_
       (herdr-layout-side-window-dispatch-hit canonical)))
    canonical))

(defun herdr-layout-side-window--selection-hit (hit)
  "Return HIT converted from a fold action to its row selection action."
  (if (memq (plist-get hit :action) '(space-toggle tab-toggle))
      (plist-put (copy-tree hit t) :action
                 (if (eq (plist-get hit :action) 'space-toggle)
                     'space-select
                   'tab-select))
    hit))

(defun herdr-layout-side-window-activate-at-point (&optional position)
  "Activate the Side Window entity at POSITION or point.
RET always selects the row; fold actions stay on TAB and the fold glyph."
  (let ((hit (herdr-layout-side-window-hit-at-pos
              (or position (point)))))
    (unless hit
      (user-error "No Herdr Side Window entity at point"))
    (herdr-layout-side-window-activate-hit
     (herdr-layout-side-window--selection-hit hit))))

;;;; Row movement

(defun herdr-layout-side-window--row-at-line-p ()
  "Return non-nil when the current line starts a navigable row."
  (get-text-property (line-beginning-position)
                     herdr-layout-side-window-row-property))

(defun herdr-layout-side-window-next-row (&optional count)
  "Move COUNT navigable rows forward."
  (dotimes (_ (max 1 (abs (or count 1))))
    (let ((origin (line-beginning-position))
          (step (if (and count (< count 0)) -1 1))
          (found nil))
      (unless (herdr-layout-side-window--row-at-line-p)
        (forward-line step))
      (while (and (not found)
                  (zerop (forward-line step)))
        (when (herdr-layout-side-window--row-at-line-p)
          (setq found t)))
      (if found
          (back-to-indentation)
        (goto-char origin)
        (message "No more Side Window rows")))))

(defun herdr-layout-side-window-previous-row (&optional count)
  "Move COUNT navigable rows backward."
  (herdr-layout-side-window-next-row (- (or count 1))))

(defun herdr-layout-side-window-toggle-fold-at-point ()
  "Toggle the Space or Tab fold at point without selecting it."
  (let* ((hit (herdr-layout-side-window-hit-at-pos (point)))
         (entity
          (and hit
               (herdr-layout-side-window--space-or-tab
                (plist-get hit :key)))))
    (unless entity
      (user-error "No foldable Herdr Side Window entity at point"))
    (herdr-layout-side-window-toggle-fold
     (pcase (plist-get entity :kind)
       ('space (herdr-layout-side-window--space-hit
                entity 'space-toggle))
       ('tab (herdr-layout-side-window--tab-hit
              entity 'tab-toggle))))))

(defun herdr-layout-side-window-refresh-current ()
  "Refresh the current Side Window from Layout."
  (let ((function herdr-layout-side-window-refresh-function))
    (if (functionp function)
        (funcall function)
      (herdr-layout-side-window-redraw (current-buffer)))))

(defun herdr-layout-side-window-back-to-editor ()
  "Move focus out of the Side Window without hiding it."
  (let ((target
         (cl-find-if
          (lambda (window)
            (not (eq (window-parameter window 'window-side) 'right)))
          (window-list nil 'no-minibuf))))
    (if (window-live-p target)
        (select-window target)
      (other-window 1))))

(defun herdr-layout-side-window-help ()
  "Describe Side Window keyboard commands."
  (message
   "Herdr Side Window: RET select, TAB fold, n/p move, g refresh, q back, ? help"))

;;; Focus commands

(defun herdr-layout-side-window--window-for-buffer-name (name)
  "Return a live window displaying buffer NAME, or nil."
  (let ((buffer (get-buffer name)))
    (and buffer (get-buffer-window buffer t))))

(defun herdr-layout-side-window-focus-spaces ()
  "Select the Spaces zone of the Side Window."
  (let ((window
         (herdr-layout-side-window--window-for-buffer-name
          herdr-layout-side-window-buffer-name)))
    (unless (window-live-p window)
      (user-error "The Herdr Side Window is not visible"))
    (select-window window)))

(defun herdr-layout-side-window-focus-agents ()
  "Select the Agents zone of the Side Window."
  (let ((window
         (herdr-layout-side-window--window-for-buffer-name
          herdr-layout-side-window-agents-buffer-name)))
    (unless (window-live-p window)
      (user-error "The Herdr Side Agents zone is not visible"))
    (select-window window)))

;;;; Divider

(defvar herdr-layout-side-window--divider-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line down-mouse-1]
                #'herdr-internal-side-window-divider-drag)
    map)
  "Keymap for the draggable Side Window divider.
Only the press event starts a drag.  Binding the release event as well
would enter a second drag loop after the first one returns.")

(defun herdr-layout-side-window--divider-string ()
  "Return the divider string for the current Spaces window."
  (let* ((window (get-buffer-window (current-buffer) t))
         (width (if (window-live-p window)
                    (window-body-width window)
                  herdr-layout-side-window-width)))
    (propertize
     (make-string (max 1 width) ?─)
     'face 'herdr-layout-side-window-divider-face
     'mouse-face 'herdr-layout-side-window-hover-face
     'local-map herdr-layout-side-window--divider-keymap
     'keymap herdr-layout-side-window--divider-keymap
     'help-echo "Drag to resize the Spaces and Agents zones")))

(defun herdr-layout-side-window--divider-resize (window below delta)
  "Resize WINDOW and BELOW by DELTA lines and remember the top height."
  (when (and (/= delta 0)
             (window-live-p window)
             (window-live-p below))
    (condition-case nil
        (window-resize window delta nil t)
      (error nil))
    (with-current-buffer (window-buffer window)
      (setq-local herdr-layout-side-window--preferred-top-height
                  (window-total-height window)))))

(defun herdr-layout-side-window-divider-drag (event)
  "Drag the divider in EVENT to resize the two scrollable zones."
  (let* ((start (event-start event))
         (window (posn-window start))
         (frame (and (window-live-p window) (window-frame window)))
         (below (and (window-live-p window)
                     (window-in-direction 'below window)))
         (start-y (and (window-live-p window)
                       (cdr (posn-x-y start)))))
    (when (and frame below start-y)
      (track-mouse
        (let ((event nil)
              (last-y start-y))
          (while (progn
                   (setq event (read-event))
                   (mouse-movement-p event))
            (let* ((pos (event-start event))
                   (position (and pos (posn-x-y pos)))
                   (y (and position (cdr position))))
              (when (numberp y)
                (let ((delta (- y last-y)))
                  (when (/= delta 0)
                    (herdr-layout-side-window--divider-resize
                     window below delta)
                    (setq last-y y)))))))))
    nil))

;;;; Mouse and RET commands

(defun herdr-layout-side-window--mouse-activate (event)
  "Activate the Side Window hit under mouse EVENT without selecting it."
  (let* ((start (event-start event))
         (window (posn-window start))
         (position (posn-point start)))
    (when (and (window-live-p window)
               (or (integerp position)
                   (markerp position)))
      (with-current-buffer (window-buffer window)
        (when-let* ((hit
                     (herdr-layout-side-window-hit-at-pos position)))
          (herdr-layout-side-window-activate-hit hit))))))

(defun herdr-layout-side-window-spaces-ret ()
  "Submit the Side Window entity hit at point."
  (herdr-layout-side-window-activate-at-point))

(defun herdr-layout-side-window-spaces-mouse-select (event)
  "Activate the Side Window entity under mouse EVENT."
  (herdr-layout-side-window--mouse-activate event))

(defun herdr-layout-side-window-agents-ret ()
  "Activate the Agent or control at point."
  (herdr-layout-side-window-activate-at-point))

(defun herdr-layout-side-window-agents-mouse-select (event)
  "Activate the Agents-zone hit under mouse EVENT."
  (herdr-layout-side-window--mouse-activate event))

(defun herdr-layout-side-window-settings-ret ()
  "Open the Side Window settings chooser."
  (herdr-layout-side-window-open-settings))

(defun herdr-layout-side-window-settings-mouse-select (event)
  "Open settings for the Settings hit under mouse EVENT."
  (herdr-layout-side-window--mouse-activate event))

;;;; Mode and regions

(defun herdr-layout-side-window--apply-region ()
  "Apply region-specific presentation to the current Side Window buffer.
The region is read from `herdr-layout-side-window-region' (or inferred
from the dedicated buffer name) so Spaces, Agents, Settings and the
legacy single-region view share `alita-herdr-sidebar-mode'."
  (let ((region (herdr-layout-side-window-current-region
                 (current-buffer))))
    (setq-local herdr-layout-side-window-region region)
    (setq-local hl-line-face 'herdr-layout-side-window-line-face)
    (pcase region
      ('spaces
       (setq-local mode-line-format
                   '(:eval (herdr-layout-side-window--divider-string)))
       (when (fboundp 'hl-line-mode)
         (hl-line-mode 1)))
      ('agents
       (setq-local mode-line-format nil)
       (when (fboundp 'hl-line-mode)
         (hl-line-mode 1)))
      ('settings
       (setq-local mode-line-format nil)
       (when (fboundp 'hl-line-mode)
         (hl-line-mode -1))))
    region))

(define-derived-mode alita-herdr-sidebar-mode special-mode "Herdr-Sidebar"
  "Major mode for every region of the Herdr Side Window.
Spaces, Agents, Settings and the legacy single-region view keep their own
buffers, distinguished by the buffer-local
`herdr-layout-side-window-region' property.  Mode initialization reads
that property to configure the divider mode line, hl-line and region
presentation while the keymap and read-only behavior stay shared."
  :group 'herdr
  (setq-local buffer-read-only t)
  (setq-local truncate-lines t)
  (herdr-layout-side-window--apply-region))

(let ((map alita-herdr-sidebar-mode-map))
  (keymap-set map "RET"
              #'herdr-internal-side-window-spaces-ret)
  (keymap-set map "<return>"
              #'herdr-internal-side-window-spaces-ret)
  ;; Rows act on a complete click only.  Binding down-mouse-1 as well
  ;; would run the same command once on press and once on release.
  (keymap-set map "<mouse-1>"
              #'herdr-internal-side-window-spaces-mouse-select)
  (keymap-set map "<mouse-3>"
              #'herdr-internal-side-window-context-menu)
  (keymap-set map "g"
              #'herdr-internal-side-window-refresh-current)
  (keymap-set map "n"
              #'herdr-internal-side-window-next-row)
  (keymap-set map "p"
              #'herdr-internal-side-window-previous-row)
  (keymap-set map "<down>"
              #'herdr-internal-side-window-next-row)
  (keymap-set map "<up>"
              #'herdr-internal-side-window-previous-row)
  (keymap-set map "q"
              #'herdr-internal-side-window-back-to-editor)
  (keymap-set map "?"
              #'herdr-internal-side-window-help)
  (keymap-set map "TAB"
              #'herdr-internal-side-window-toggle-fold-at-point))

(provide 'herdr-layout-side-window-commands)
;;; herdr-layout-side-window-commands.el ends here
