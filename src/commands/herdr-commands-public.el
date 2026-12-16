;;; herdr-commands-public.el --- Public Herdr command entry points -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; The only M-x visible Herdr commands.  Public interactive names use the
;; `alita-herdr-' prefix, while their business command IDs remain the
;; existing registry symbols.  This file only validates user input and
;; submits command intent; it owns no Session, Layout or Runtime state.

;;; Code:

(require 'herdr-commands)
(require 'herdr-commands-visibility)
(herdr-commands-visibility-install)

(declare-function herdr-emacs-start "herdr-emacs"
                  (&optional session-id layout-id))
(declare-function herdr-emacs-stop "herdr-emacs" ())
(declare-function herdr-layout-side-window-focus-spaces
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window-focus-agents
                  "herdr-layout-side-window-commands" ())

;;; Start and stop

(defun alita-herdr-start (&optional session-id layout-id)
  "Start Herdr Emacs with optional SESSION-ID and LAYOUT-ID."
  (interactive)
  (require 'herdr-emacs)
  (herdr-emacs-start session-id layout-id))

(defun alita-herdr-stop ()
  "Stop Herdr Emacs and release its runtime lifecycle."
  (interactive)
  (if (featurep 'herdr-emacs)
      (herdr-emacs-stop)
    (message "Herdr Emacs is not running")))

;;; Space and Tab

(defun alita-herdr-space-new ()
  "Prompt and submit a new Herdr Space tab through the document."
  (interactive)
  (herdr-commands-submit
   'herdr-space-new
   (list :name
         (read-string
          "Space name: "
          (file-name-nondirectory
           (directory-file-name default-directory))))))

(defun alita-herdr-space-close ()
  "Confirm and close the current Herdr Space tab through the document."
  (interactive)
  (herdr-commands-submit 'herdr-space-close))

(defun alita-herdr-space-rename ()
  "Rename a Herdr Space through the shared document."
  (interactive)
  (let ((space-key
         (herdr-commands--select-key-candidate
          herdr-commands-space-candidates-function
          "Herdr Space: ")))
    (herdr-commands-submit
     'herdr-space-rename
     (list :space-key (copy-tree space-key t)
           :name (string-trim
                  (read-string "Space name (empty for automatic): "))))))

(defun alita-herdr-space-select ()
  "Select and switch to a Herdr Space."
  (interactive)
  (herdr-commands-submit
   'herdr-space-select
   (list
    :space-key
    (herdr-commands--select-key-candidate
     herdr-commands-space-candidates-function
     "Herdr Space: "))))

(defun alita-herdr-space-next ()
  "Switch to the next Herdr Space."
  (interactive)
  (herdr-commands-submit 'herdr-space-next))

(defun alita-herdr-space-prev ()
  "Switch to the previous Herdr Space."
  (interactive)
  (herdr-commands-submit 'herdr-space-prev))

(defun alita-herdr-tab-new (&optional space-key)
  "Create a new Tab with a real Terminal in SPACE-KEY or the current Space."
  (interactive)
  (let ((name (string-trim
               (funcall herdr-commands-read-string-function
                        "Tab name (empty for automatic): "))))
    (herdr-commands-submit
     'herdr-tab-new
     (append
      (and space-key (list :space-key (copy-tree space-key t)))
      (unless (string-empty-p name)
        (list :name name))))))

(defun alita-herdr-tab-rename ()
  "Rename a Herdr Tab in the current Space through the shared document."
  (interactive)
  (let ((tab-key
         (herdr-commands--select-key-candidate
          herdr-commands-tab-candidates-function
          "Herdr Tab: ")))
    (herdr-commands-submit
     'herdr-tab-rename
     (list :tab-key (copy-tree tab-key t)
           :name (string-trim
                  (read-string "Tab name (empty for automatic): "))))))

(defun alita-herdr-tab-select ()
  "Select and switch to a Herdr Tab in the current Space."
  (interactive)
  (herdr-commands-submit
   'herdr-tab-select
   (list
    :tab-key
    (herdr-commands--select-key-candidate
     herdr-commands-tab-candidates-function
     "Herdr Tab: "))))

;;; Pane

(defun alita-herdr-pane-split ()
  "Submit a split of the focused Herdr Terminal Pane."
  (interactive)
  (herdr-commands-submit
   'herdr-pane-split
   (list
    :direction
    (funcall
     herdr-commands-completing-read-function
     "Split pane: " '("right" "down") nil t nil nil "right"))))

(defun alita-herdr-pane-close ()
  "Submit a close of the focused Herdr Terminal Pane."
  (interactive)
  (herdr-commands-submit 'herdr-pane-close))

;;; Terminal and Agent

(defun alita-herdr-select-terminal ()
  "Select a terminal through a registered read-only candidate source."
  (interactive)
  (herdr-commands-submit
   'herdr-select-terminal
   (list :terminal-id (herdr-commands--select-terminal-id))))

(defun alita-herdr-focus-agent ()
  "Locate an Agent in the current Space."
  (interactive)
  (herdr-commands-submit
   'herdr-focus-agent
   (list
    :terminal-key
    (herdr-commands--select-key-candidate
     herdr-commands-agent-candidates-function
     "Herdr Agent: "))))

;;; File tree

(defun alita-herdr-file-tree-toggle ()
  "Submit the command to toggle the current frame's file tree."
  (interactive)
  (herdr-commands-submit 'herdr-toggle-file-tree))

(defun alita-herdr-file-tree-follow ()
  "Submit the command to resume following the focused terminal."
  (interactive)
  (herdr-commands-submit 'herdr-follow))

(defun alita-herdr-file-tree-pin ()
  "Submit the command to pin the file tree at its current root."
  (interactive)
  (herdr-commands-submit 'herdr-pin))

(defun alita-herdr-open-file-at-point ()
  "Submit the tree entry, local path or Markdown wikilink at point."
  (interactive)
  (let* ((file (herdr-commands--file-at-point))
         (path (plist-get file :path))
         (kind (plist-get file :kind))
         (source (plist-get file :source))
         (origin (plist-get file :origin)))
    (herdr-commands-submit
     'herdr-open-file-at-point
     (list :path path :kind kind)
     nil
     (list :source source :origin origin))))

;;; Sidebar

(defun alita-herdr-sidebar-toggle ()
  "Show or hide the Side Window for the current Herdr workspace."
  (interactive)
  (herdr-commands-submit 'herdr-side-window-toggle))

(defun alita-herdr-sidebar-focus-spaces ()
  "Focus the Spaces zone of the Herdr Side Window."
  (interactive)
  (if (fboundp 'herdr-layout-side-window-focus-spaces)
      (herdr-layout-side-window-focus-spaces)
    (user-error "Herdr Side Window is not available")))

(defun alita-herdr-sidebar-focus-agents ()
  "Focus the Agents zone of the Herdr Side Window."
  (interactive)
  (if (fboundp 'herdr-layout-side-window-focus-agents)
      (herdr-layout-side-window-focus-agents)
    (user-error "Herdr Side Window is not available")))

;;; Help

(defun alita-herdr-commands ()
  "Show the public Herdr Emacs commands and current command configuration."
  (interactive)
  (message "%s" (herdr-commands-help-string)))

(provide 'herdr-commands-public)
;;; herdr-commands-public.el ends here
