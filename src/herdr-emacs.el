;;; herdr-emacs.el --- Herdr Emacs package entry -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Herdr Emacs contributors
;; Maintainer: Herdr Emacs contributors
;; Package-Requires: ((emacs "31.1"))
;; Version: 0.1.0
;; Keywords: terminals processes

;;; Commentary:

;; Unique package entry for the Herdr Emacs frontend.  It registers nested
;; source directories, loads the command layer and the composition root, and
;; exposes the non-interactive package lifecycle used by the public commands.

;;; Code:

;; package-vc activates autoloads before compiling the checkout. Register
;; nested libraries at activation time without loading the frontend.
;;;###autoload
(progn
  (defun herdr-emacs--setup-load-path ()
    "Add all Herdr source directories to `load-path' idempotently.

The directory is derived from the file currently being loaded, never from
`default-directory'."
    (let* ((current-file (or (and load-in-progress load-file-name)
                             buffer-file-name))
           (root (and current-file
                      (file-name-directory (expand-file-name current-file))))
           (directories
            '("runtime" "commands" "layout" "layout/side-window"
              "terminal-engine" "terminal-bridge" "session"
              "transport")))
      (unless root
        (error "Cannot determine the herdr-emacs source directory"))
      (dolist (directory directories)
        (let ((path (expand-file-name directory root)))
          (unless (member path load-path)
            (push path load-path))))
      load-path))

  (herdr-emacs--setup-load-path))
(require 'herdr-commands-public)
(require 'herdr-commands-internal)
(require 'herdr-commands-visibility)
(herdr-commands-visibility-install)
(require 'herdr-app)

;;;###autoload
(unless (fboundp 'alita-herdr-start)
  (autoload 'alita-herdr-start "herdr-emacs" "Start Herdr Emacs with optional SESSION-ID and LAYOUT-ID." t))

;;;###autoload
(unless (fboundp 'alita-herdr-stop)
  (autoload 'alita-herdr-stop "herdr-emacs" "Stop Herdr Emacs and release its runtime lifecycle." t))

;;;###autoload
(unless (fboundp 'alita-herdr-space-new)
  (autoload 'alita-herdr-space-new "herdr-emacs" "Prompt and submit a new Herdr Space tab through the document." t))

;;;###autoload
(unless (fboundp 'alita-herdr-space-close)
  (autoload 'alita-herdr-space-close "herdr-emacs" "Confirm and close the current Herdr Space tab through the document." t))

;;;###autoload
(unless (fboundp 'alita-herdr-space-rename)
  (autoload 'alita-herdr-space-rename "herdr-emacs" "Rename a Herdr Space through the shared document." t))

;;;###autoload
(unless (fboundp 'alita-herdr-space-select)
  (autoload 'alita-herdr-space-select "herdr-emacs" "Select and switch to a Herdr Space." t))

;;;###autoload
(unless (fboundp 'alita-herdr-space-next)
  (autoload 'alita-herdr-space-next "herdr-emacs" "Switch to the next Herdr Space." t))

;;;###autoload
(unless (fboundp 'alita-herdr-space-prev)
  (autoload 'alita-herdr-space-prev "herdr-emacs" "Switch to the previous Herdr Space." t))

;;;###autoload
(unless (fboundp 'alita-herdr-tab-new)
  (autoload 'alita-herdr-tab-new "herdr-emacs" "Create a new Tab with a real Terminal in SPACE-KEY or the current Space." t))

;;;###autoload
(unless (fboundp 'alita-herdr-tab-rename)
  (autoload 'alita-herdr-tab-rename "herdr-emacs" "Rename a Herdr Tab in the current Space through the shared document." t))

;;;###autoload
(unless (fboundp 'alita-herdr-tab-select)
  (autoload 'alita-herdr-tab-select "herdr-emacs" "Select and switch to a Herdr Tab in the current Space." t))

;;;###autoload
(unless (fboundp 'alita-herdr-pane-split)
  (autoload 'alita-herdr-pane-split "herdr-emacs" "Submit a split of the focused Herdr Terminal Pane." t))

;;;###autoload
(unless (fboundp 'alita-herdr-pane-close)
  (autoload 'alita-herdr-pane-close "herdr-emacs" "Submit a close of the focused Herdr Terminal Pane." t))

;;;###autoload
(unless (fboundp 'alita-herdr-select-terminal)
  (autoload 'alita-herdr-select-terminal "herdr-emacs" "Select a terminal through a registered read-only candidate source." t))

;;;###autoload
(unless (fboundp 'alita-herdr-focus-agent)
  (autoload 'alita-herdr-focus-agent "herdr-emacs" "Locate an Agent in the current Space." t))

;;;###autoload
(unless (fboundp 'alita-herdr-file-tree-toggle)
  (autoload 'alita-herdr-file-tree-toggle "herdr-emacs" "Submit the command to toggle the current frame's file tree." t))

;;;###autoload
(unless (fboundp 'alita-herdr-file-tree-follow)
  (autoload 'alita-herdr-file-tree-follow "herdr-emacs" "Submit the command to resume following the focused terminal." t))

;;;###autoload
(unless (fboundp 'alita-herdr-file-tree-pin)
  (autoload 'alita-herdr-file-tree-pin "herdr-emacs" "Submit the command to pin the file tree at its current root." t))

;;;###autoload
(unless (fboundp 'alita-herdr-open-file-at-point)
  (autoload 'alita-herdr-open-file-at-point "herdr-emacs" "Submit the tree entry, local path or Markdown wikilink at point." t))

;;;###autoload
(unless (fboundp 'alita-herdr-sidebar-toggle)
  (autoload 'alita-herdr-sidebar-toggle "herdr-emacs" "Submit the command to toggle the current Space's Side Window." t))

;;;###autoload
(unless (fboundp 'alita-herdr-sidebar-focus-spaces)
  (autoload 'alita-herdr-sidebar-focus-spaces "herdr-emacs" "Focus the Spaces zone of the Herdr Side Window." t))

;;;###autoload
(unless (fboundp 'alita-herdr-sidebar-focus-agents)
  (autoload 'alita-herdr-sidebar-focus-agents "herdr-emacs" "Focus the Agents zone of the Herdr Side Window." t))

;;;###autoload
(unless (fboundp 'alita-herdr-commands)
  (autoload 'alita-herdr-commands "herdr-emacs" "Show the public Herdr Emacs commands and current command configuration." t))

(defun herdr-emacs-start (&optional session-id layout-id)
  "Start Herdr Emacs with optional SESSION-ID and LAYOUT-ID.
This public package lifecycle checks Ghostel, manages M-k compatibility,
starts the frontend, enables Layout and connects to Herdr Core."
  (herdr-app-lifecycle-start session-id layout-id))

(defun herdr-emacs-stop ()
  "Stop Herdr Emacs and release its runtime and Ghostel compatibility state."
  (herdr-app-lifecycle-stop))

(defun herdr-emacs-unload-function ()
  "Remove the M-x visibility filter when this feature is unloaded."
  (when (fboundp 'herdr-commands-visibility-uninstall)
    (herdr-commands-visibility-uninstall))
  nil)

(provide 'herdr-emacs)

;;; herdr-emacs.el ends here
