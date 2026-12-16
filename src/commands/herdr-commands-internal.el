;;; herdr-commands-internal.el --- Hidden internal Herdr interactive entries -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Hand-written Herdr interactive entries that are not part of the public
;; M-x whitelist.  Business modules keep their implementation functions and
;; key/mouse maps, while bindings target these `herdr-internal-' wrappers.
;; The visibility filter hides every package-owned command not on the public
;; whitelist, so adding a wrapper here requires no separate blacklist entry.

;;; Code:

(require 'herdr-commands)
(require 'herdr-commands-visibility)
(herdr-commands-visibility-install)

(declare-function herdr-layout-file-tree-open
                  "herdr-layout-file-tree" (layout &optional frame root))
(declare-function herdr-layout-file-tree-hide
                  "herdr-layout-file-tree" (layout &optional frame))
(declare-function herdr-layout-file-tree-toggle
                  "herdr-layout-file-tree" (&optional layout frame root))
(declare-function herdr-layout-side-window-toggle-compact
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window-toggle-guides
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window-open-settings
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window-next-row
                  "herdr-layout-side-window-commands" (&optional count))
(declare-function herdr-layout-side-window-previous-row
                  "herdr-layout-side-window-commands" (&optional count))
(declare-function herdr-layout-side-window-toggle-fold-at-point
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window-refresh-current
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window-back-to-editor
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window-help
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window-divider-drag
                  "herdr-layout-side-window-commands" (event))
(declare-function herdr-layout-side-window-spaces-ret
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window-spaces-mouse-select
                  "herdr-layout-side-window-commands" (event))
(declare-function herdr-layout-side-window-agents-ret
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window-agents-mouse-select
                  "herdr-layout-side-window-commands" (event))
(declare-function herdr-layout-side-window-settings-ret
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window-settings-mouse-select
                  "herdr-layout-side-window-commands" (event))
(declare-function herdr-layout-side-window-hit-at-pos
                  "herdr-layout-side-window-model" (position))
(declare-function herdr-layout-side-window--rename-space
                  "herdr-layout-side-window-commands" (hit))
(declare-function herdr-layout-side-window--rename-tab
                  "herdr-layout-side-window-commands" (hit))
(declare-function herdr-ghostel-compat-send-super-return
                  "herdr-ghostel-compat" ())
(declare-function herdr-ghostel-compat-copy-or-send
                  "herdr-ghostel-compat" ())

;;;; Layout mode switches (registry entries with no public whitelist)

(defun herdr-internal-layout-mode-enable ()
  "Submit the hidden command to enable Layout mode for the selected frame."
  (interactive)
  (herdr-commands-submit 'herdr-enable-layout-mode))

(defun herdr-internal-layout-mode-disable ()
  "Submit the hidden command to disable Layout mode for the selected frame."
  (interactive)
  (herdr-commands-submit 'herdr-disable-layout-mode))

;;;; File-tree UI wrappers

(defun herdr-internal-file-tree-open (&optional layout frame root)
  "Show and focus LAYOUT's file tree on FRAME using ROOT when supplied."
  (interactive)
  (herdr-layout-file-tree-open layout frame root))

(defun herdr-internal-file-tree-hide (&optional layout frame)
  "Hide LAYOUT's file tree on FRAME and restore prior focus."
  (interactive)
  (herdr-layout-file-tree-hide layout frame))

(defun herdr-internal-file-tree-toggle (&optional layout frame root)
  "Toggle LAYOUT's file tree on FRAME using ROOT when supplied."
  (interactive)
  (herdr-layout-file-tree-toggle layout frame root))

;;;; Side Window local UI and mouse/keyboard commands

(defun herdr-internal-side-window-toggle-compact ()
  "Toggle compact Side Window rows."
  (interactive)
  (herdr-layout-side-window-toggle-compact))

(defun herdr-internal-side-window-toggle-guides ()
  "Toggle Side Window tree guide lines."
  (interactive)
  (herdr-layout-side-window-toggle-guides))

(defun herdr-internal-side-window-open-settings ()
  "Open the Side Window settings chooser."
  (interactive)
  (herdr-layout-side-window-open-settings))

(defun herdr-internal-side-window--object-menu (title action)
  "Return a one-item popup menu with TITLE calling ACTION."
  (let ((map (make-sparse-keymap "Herdr")))
    (define-key map [rename]
                (list 'menu-item title action))
    map))

(defun herdr-internal-side-window-context-menu (event)
  "Open the Space/Tab rename menu for the row under mouse EVENT."
  (interactive "e")
  (let* ((start (event-start event))
         (window (posn-window start))
         (position (posn-point start)))
    (when (and (window-live-p window)
               (or (integerp position) (markerp position)))
      (with-current-buffer (window-buffer window)
        (when-let* ((hit
                     (herdr-layout-side-window-hit-at-pos position)))
          (pcase (plist-get hit :kind)
            ('space
             (popup-menu
              (herdr-internal-side-window--object-menu
               "Rename Space"
               (lambda ()
                 (interactive)
                 (herdr-layout-side-window--rename-space hit)))
              event))
            ('tab
             (popup-menu
              (herdr-internal-side-window--object-menu
               "Rename Tab"
               (lambda ()
                 (interactive)
                 (herdr-layout-side-window--rename-tab hit)))
              event))))))))

(defun herdr-internal-side-window-next-row (&optional count)
  "Move COUNT navigable Side Window rows forward."
  (interactive "p")
  (herdr-layout-side-window-next-row count))

(defun herdr-internal-side-window-previous-row (&optional count)
  "Move COUNT navigable Side Window rows backward."
  (interactive "p")
  (herdr-layout-side-window-previous-row count))

(defun herdr-internal-side-window-toggle-fold-at-point ()
  "Toggle the Space or Tab fold at point without selecting it."
  (interactive)
  (herdr-layout-side-window-toggle-fold-at-point))

(defun herdr-internal-side-window-refresh-current ()
  "Refresh the current Side Window from Layout."
  (interactive)
  (herdr-layout-side-window-refresh-current))

(defun herdr-internal-side-window-back-to-editor ()
  "Move focus out of the Side Window without hiding it."
  (interactive)
  (herdr-layout-side-window-back-to-editor))

(defun herdr-internal-side-window-help ()
  "Describe Side Window keyboard commands."
  (interactive)
  (herdr-layout-side-window-help))

(defun herdr-internal-side-window-divider-drag (event)
  "Drag the divider in EVENT to resize the two scrollable zones."
  (interactive "e")
  (herdr-layout-side-window-divider-drag event))

(defun herdr-internal-side-window-spaces-ret ()
  "Submit the Side Window entity hit at point."
  (interactive)
  (herdr-layout-side-window-spaces-ret))

(defun herdr-internal-side-window-spaces-mouse-select (event)
  "Activate the Side Window entity under mouse EVENT."
  (interactive "e")
  (herdr-layout-side-window-spaces-mouse-select event))

(defun herdr-internal-side-window-agents-ret ()
  "Activate the Agent or control at point."
  (interactive)
  (herdr-layout-side-window-agents-ret))

(defun herdr-internal-side-window-agents-mouse-select (event)
  "Activate the Agents-zone hit under mouse EVENT."
  (interactive "e")
  (herdr-layout-side-window-agents-mouse-select event))

(defun herdr-internal-side-window-settings-ret ()
  "Open the Side Window settings chooser."
  (interactive)
  (herdr-layout-side-window-settings-ret))

(defun herdr-internal-side-window-settings-mouse-select (event)
  "Open settings for the Settings hit under mouse EVENT."
  (interactive "e")
  (herdr-layout-side-window-settings-mouse-select event))

;;;; Ghostel terminal key bindings

(defun herdr-internal-ghostel-send-super-return ()
  "Send Command+Return to the terminal through Ghostel's key encoder."
  (interactive)
  (herdr-ghostel-compat-send-super-return))

(defun herdr-internal-ghostel-copy-or-send ()
  "Copy the Emacs region, or forward Command+C to the terminal."
  (interactive)
  (herdr-ghostel-compat-copy-or-send))

(provide 'herdr-commands-internal)
;;; herdr-commands-internal.el ends here
