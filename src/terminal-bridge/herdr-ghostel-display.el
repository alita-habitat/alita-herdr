;;; herdr-ghostel-display.el --- Herdr-owned Ghostel display policy -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; This module owns only the buffer-local state that Ghostel requires a client
;; to set up.  Fonts remain owned by the user's normal Emacs default face and
;; fontset; Herdr does not select, duplicate or test concrete font families.
;;
;; Font selection belongs in `font-config.el'.  A Herdr-owned terminal must
;; follow the same `default' face and script-specific fontset mappings as every
;; other Emacs buffer.  This module therefore pins `line-spacing' to zero for
;; the terminal grid and restores the prior buffer-local state on close.
;;
;; Ghostel leaves Emacs input-method integration (`ghostel-ime-mode') opt-in.
;; A client that commits composition by inserting into the renderer-owned
;; buffer must have that commit forwarded to the terminal exactly once, so this
;; module also enables the integration buffer-locally and restores the prior
;; value on close.  It never binds keys and never touches selection state.

;;; Code:

(declare-function ghostel-ime-mode "ghostel-ime" (&optional arg))

(define-error 'herdr-ghostel-display-error
  "Herdr Ghostel display error")

(defgroup herdr-ghostel-display nil
  "Buffer-local display policy for Herdr-owned Ghostel terminals."
  :prefix "herdr-ghostel-display-"
  :group 'tools)

(defcustom herdr-ghostel-display-buffer-name-regexp
  "\\` \\*[Hh]erdr [Tt]erminal "
  "Regexp matching buffer names of Herdr-owned terminal buffers.
Herdr names its terminal buffers \" *Herdr Terminal ID*\" and the
terminal-engine default is \" *Herdr terminal ID*\".  The major-mode
check in `herdr-ghostel-display-herdr-buffer-p' keeps this prefix from
matching a non-terminal buffer."
  :type 'regexp
  :group 'herdr-ghostel-display)

(defvar-local herdr-ghostel-display--configured nil
  "Non-nil when this buffer carries this module's line-spacing policy.")

(defvar-local herdr-ghostel-display--original-line-spacing nil
  "Buffer's `line-spacing' before `herdr-ghostel-display-configure-buffer'.")

(defvar-local herdr-ghostel-display--line-spacing-was-local nil
  "Non-nil when `line-spacing' was buffer-local before configuration.")

(defvar-local herdr-ghostel-display--ime-configured nil
  "Non-nil when this module owns the buffer's input-method integration.")

(defvar-local herdr-ghostel-display--ime-was-on nil
  "Non-nil when `ghostel-ime-mode' was on before configuration.")

(defun herdr-ghostel-display--resolve-buffer (buffer-or-name)
  "Return the live buffer named by BUFFER-OR-NAME.
Nil means the current buffer.  Signal `herdr-ghostel-display-error' when
the value does not name a live buffer."
  (let ((buffer (cond ((null buffer-or-name) (current-buffer))
                      ((bufferp buffer-or-name) buffer-or-name)
                      ((stringp buffer-or-name) (get-buffer buffer-or-name))
                      (t nil))))
    (unless (buffer-live-p buffer)
      (signal 'herdr-ghostel-display-error
              (list "Not a live buffer" buffer-or-name)))
    buffer))

(defun herdr-ghostel-display-herdr-buffer-p (&optional buffer-or-name)
  "Return non-nil when BUFFER-OR-NAME is a Herdr-owned Ghostel buffer.
BUFFER-OR-NAME defaults to the current buffer.  The buffer must be in
`ghostel-mode' and carry Herdr's terminal buffer-name prefix.  A dead or
invalid buffer simply returns nil."
  (let ((buffer (condition-case nil
                    (herdr-ghostel-display--resolve-buffer buffer-or-name)
                  (herdr-ghostel-display-error nil))))
    (and buffer
         (with-current-buffer buffer
           (and (derived-mode-p 'ghostel-mode)
                (string-match-p herdr-ghostel-display-buffer-name-regexp
                                (buffer-name buffer))
                t)))))

(defun herdr-ghostel-display--ime-command ()
  "Return Ghostel's input-method integration command, or nil.
Load `ghostel-ime' on demand; a missing or broken library simply leaves the
integration unavailable instead of failing terminal creation."
  (unless (fboundp 'ghostel-ime-mode)
    (condition-case nil
        (require 'ghostel-ime nil t)
      (error nil)))
  (and (fboundp 'ghostel-ime-mode) 'ghostel-ime-mode))

(defun herdr-ghostel-display-ime-mode-p (&optional buffer-or-name)
  "Return non-nil when BUFFER-OR-NAME forwards input-method commits.
BUFFER-OR-NAME defaults to the current buffer.  A buffer without the
Ghostel integration simply returns nil."
  (let ((buffer (herdr-ghostel-display--resolve-buffer buffer-or-name)))
    (with-current-buffer buffer
      (and (boundp 'ghostel-ime-mode)
           (symbol-value 'ghostel-ime-mode)
           t))))

(defun herdr-ghostel-display--configure-ime ()
  "Enable buffer-local input-method forwarding in the current buffer.
Committed composition text reaches the terminal as one outbound string
instead of being inserted into the renderer-owned buffer.  Record whether
the integration was already on so cleanup restores the prior value.
Return non-nil when the integration is active."
  (when (herdr-ghostel-display--ime-command)
    (unless herdr-ghostel-display--ime-configured
      (setq herdr-ghostel-display--ime-was-on
            (herdr-ghostel-display-ime-mode-p)))
    (condition-case nil
        (progn
          (ghostel-ime-mode 1)
          (setq herdr-ghostel-display--ime-configured t))
      (error nil))
    herdr-ghostel-display--ime-configured))

(defun herdr-ghostel-display--unconfigure-ime ()
  "Undo `herdr-ghostel-display--configure-ime' in the current buffer.
Only a mode this module switched on is switched back off."
  (when herdr-ghostel-display--ime-configured
    (when (and (not herdr-ghostel-display--ime-was-on)
               (herdr-ghostel-display--ime-command)
               (herdr-ghostel-display-ime-mode-p))
      (condition-case nil
          (ghostel-ime-mode -1)
        (error nil)))
    (setq herdr-ghostel-display--ime-configured nil
          herdr-ghostel-display--ime-was-on nil)))

(defun herdr-ghostel-display-configure-buffer (&optional buffer-or-name)
  "Configure terminal grid spacing and input forwarding in BUFFER-OR-NAME.
Set buffer-local `line-spacing' to 0 and enable Ghostel's buffer-local
input-method integration, preserving the prior values for cleanup.  Fonts and
script-specific fallback remain inherited from Emacs' normal `default' face
and fontset.  No key binding and no selection state is touched.  The
operation is idempotent.

Return non-nil when BUFFER-OR-NAME is a Herdr-owned Ghostel buffer and the
policy is active.  Return nil and leave other buffers untouched."
  (let ((buffer (herdr-ghostel-display--resolve-buffer buffer-or-name)))
    (when (herdr-ghostel-display-herdr-buffer-p buffer)
      (with-current-buffer buffer
        (unless herdr-ghostel-display--configured
          (setq herdr-ghostel-display--line-spacing-was-local
                (local-variable-p 'line-spacing)
                herdr-ghostel-display--original-line-spacing
                (if (local-variable-p 'line-spacing)
                    line-spacing
                  (default-value 'line-spacing))))
        (setq herdr-ghostel-display--configured t)
        (setq-local line-spacing 0)
        (herdr-ghostel-display--configure-ime)
        t))))

(defun herdr-ghostel-display-unconfigure-buffer (&optional buffer-or-name)
  "Remove this module's spacing policy from BUFFER-OR-NAME.
Restore the pre-configuration `line-spacing' only when the module still owns
the current zero value.  Face and fontset state are never touched.  The
operation is idempotent."
  (let ((buffer (herdr-ghostel-display--resolve-buffer buffer-or-name)))
    (with-current-buffer buffer
      (let ((changed herdr-ghostel-display--configured))
        (when herdr-ghostel-display--configured
          (when (and (numberp line-spacing) (zerop line-spacing))
            (if herdr-ghostel-display--line-spacing-was-local
                (setq-local line-spacing
                            herdr-ghostel-display--original-line-spacing)
              (kill-local-variable 'line-spacing))))
        (herdr-ghostel-display--unconfigure-ime)
        (setq herdr-ghostel-display--configured nil
              herdr-ghostel-display--original-line-spacing nil
              herdr-ghostel-display--line-spacing-was-local nil)
        changed))))

(defun herdr-ghostel-display-configured-p (&optional buffer-or-name)
  "Return non-nil when BUFFER-OR-NAME carries this module's spacing policy."
  (let ((buffer (herdr-ghostel-display--resolve-buffer buffer-or-name)))
    (with-current-buffer buffer
      herdr-ghostel-display--configured)))

(defun herdr-ghostel-display-buffer-line-spacing (&optional buffer-or-name)
  "Return BUFFER-OR-NAME's buffer-local `line-spacing' value.
BUFFER-OR-NAME defaults to the current buffer."
  (let ((buffer (herdr-ghostel-display--resolve-buffer buffer-or-name)))
    (with-current-buffer buffer
      line-spacing)))

(defun herdr-ghostel-display-buffer-state (&optional buffer-or-name)
  "Return a plist describing BUFFER-OR-NAME's Herdr display state.
The keys are `:buffer', `:herdr-buffer', `:configured', `:line-spacing'
and `:ime-mode'.  Fonts are intentionally absent because they follow the
normal Emacs default face and fontset."
  (let* ((buffer (herdr-ghostel-display--resolve-buffer buffer-or-name))
         (configured (herdr-ghostel-display-configured-p buffer)))
    (list :buffer buffer
          :herdr-buffer (herdr-ghostel-display-herdr-buffer-p buffer)
          :configured configured
          :line-spacing (herdr-ghostel-display-buffer-line-spacing buffer)
          :ime-mode (herdr-ghostel-display-ime-mode-p buffer))))

(provide 'herdr-ghostel-display)

;;; herdr-ghostel-display.el ends here
