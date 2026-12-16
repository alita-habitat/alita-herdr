;;; herdr-ghostel-compat.el --- Fixed Ghostel compatibility adapter -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; This namespace is the only allowed home for Ghostel private-function
;; compatibility.  The adapter installs idempotent local advice and
;; lifecycle-scoped key bindings when enabled; it does not load, configure
;; or attach Ghostel by itself.
;;
;; Copy boundary: `Command+C' copies exactly the Emacs region, keeps the
;; Emacs kill-ring semantics of `M-w' and additionally writes the system
;; CLIPBOARD selection, so a copied terminal selection reaches other
;; applications.  Paste is left to Ghostel's own bracketed-paste commands
;; (no copy-on-select, no extra binding, no kill-ring replacement).

;;; Code:

(require 'cl-lib)
(require 'herdr-terminal-engine)
(require 'herdr-terminal-bridge)

(declare-function ghostel-send-key "ghostel" (key-name &optional mods))
(declare-function ghostel--rebuild-semi-char-keymap "ghostel" ())
(declare-function herdr-internal-ghostel-send-super-return
                  "herdr-commands-internal" ())
(declare-function herdr-internal-ghostel-copy-or-send
                  "herdr-commands-internal" ())

(define-error 'herdr-ghostel-compat-error
  "Herdr Ghostel compatibility error")

(defconst herdr-ghostel-compat-advised-functions
  '(ghostel--apply-palette ghostel--focus-change)
  "Ghostel private functions wrapped by the compatibility adapter.")

(defconst herdr-ghostel-compat-keymap 'ghostel-semi-char-mode-map
  "Ghostel keymap that receives the Herdr terminal key bindings.")

(defconst herdr-ghostel-compat-key-bindings
  '((herdr-internal-ghostel-send-super-return
     "s-<return>" "s-RET")
    (herdr-internal-ghostel-copy-or-send
     "s-c" "M-w"))
  "Terminal bindings installed by the compatibility adapter.
Each entry is (COMMAND . KEY-STRINGS).")

(defconst herdr-ghostel-compat-command-prefix "M-k"
  "Ghostel key exception reserved for Herdr's file-tree command.")

(defvar herdr-ghostel-compat--command-prefix-added nil
  "Non-nil when this adapter added the M-k Ghostel exception.")

(defvar herdr-ghostel-compat--enabled nil
  "Non-nil after this adapter has installed its local advice and bindings.")

(defvar herdr-ghostel-compat--binding-records nil
  "Keymap bindings currently installed by this adapter.
Each record is a plist with :keymap, :key, :command and :previous.
The records preserve the exact pre-install binding, including nil.")

(defun herdr-ghostel-compat-enable-command-prefix ()
  "Reserve `ghostel-keymap-exceptions' entry for Herdr's M-k prefix.
Return non-nil when this call added the exception, nil when it was
already present or the keymap exception list is unavailable."
  (require 'ghostel)
  (let ((exceptions
         (and (boundp 'ghostel-keymap-exceptions)
              (symbol-value 'ghostel-keymap-exceptions))))
    (when (listp exceptions)
      (unless (member herdr-ghostel-compat-command-prefix exceptions)
        (set (intern "ghostel-keymap-exceptions")
             (cons herdr-ghostel-compat-command-prefix exceptions))
        (setq herdr-ghostel-compat--command-prefix-added t)
        (when (fboundp 'ghostel--rebuild-semi-char-keymap)
          (ghostel--rebuild-semi-char-keymap))
        t))))

(defun herdr-ghostel-compat-disable-command-prefix ()
  "Remove only the M-k exception added by Herdr.
Return non-nil when an exception was removed."
  (when herdr-ghostel-compat--command-prefix-added
    (setq herdr-ghostel-compat--command-prefix-added nil)
    (when (boundp 'ghostel-keymap-exceptions)
      (set (intern "ghostel-keymap-exceptions")
           (delete herdr-ghostel-compat-command-prefix
                   (symbol-value 'ghostel-keymap-exceptions)))
      (when (fboundp 'ghostel--rebuild-semi-char-keymap)
        (ghostel--rebuild-semi-char-keymap))
      t)))

(defun herdr-ghostel-compat--automatic-around (function &rest arguments)
  "Call FUNCTION with ARGUMENTS in the automatic outbound context."
  (let ((herdr-terminal-bridge-outbound-source 'automatic)
        (herdr-terminal-engine-outbound-source 'automatic))
    (apply function arguments)))

(defun herdr-ghostel-compat--keymap ()
  "Return the pinned Ghostel keymap, or signal a compatibility error."
  (let ((keymap (and (boundp herdr-ghostel-compat-keymap)
                     (symbol-value herdr-ghostel-compat-keymap))))
    (unless (keymapp keymap)
      (signal 'herdr-ghostel-compat-error
              (list "Pinned Ghostel compatibility target is unavailable"
                    (list herdr-ghostel-compat-keymap))))
    keymap))

(defun herdr-ghostel-compat-missing-targets ()
  "Return pinned Ghostel functions or keymaps that are currently absent."
  (append
   (cl-remove-if #'fboundp herdr-ghostel-compat-advised-functions)
   (let ((keymap (and (boundp herdr-ghostel-compat-keymap)
                      (symbol-value herdr-ghostel-compat-keymap))))
     (unless (keymapp keymap)
       (list herdr-ghostel-compat-keymap)))))

(defun herdr-ghostel-compat--send-super (key-name)
  "Send KEY-NAME with the Super modifier through Ghostel's key encoder.
The outbound source stays `user' so Herdr Core records real keyboard
input, never automatic terminal-generated input."
  (let ((herdr-terminal-engine-outbound-source 'user)
        (herdr-terminal-bridge-outbound-source 'user))
    (ghostel-send-key key-name "super")))

(defun herdr-ghostel-compat-send-super-return ()
  "Send Command+Return to the terminal through Ghostel's key encoder."
  (herdr-ghostel-compat--send-super "return"))

(defun herdr-ghostel-compat--region-text (begin end)
  "Return BEGIN..END as the plain text `kill-ring-save' would keep.
`filter-buffer-substring' applies the user's filter, but the delete
argument stays nil: a `kill' flag would remove the selection before
`kill-ring-save' could save it."
  (substring-no-properties
   (filter-buffer-substring begin end)))

(defun herdr-ghostel-compat--set-clipboard (text)
  "Put TEXT on the system CLIPBOARD selection.
Return non-nil when the selection was written.  This never signals: a
terminal frame without clipboard support keeps the kill-ring copy and
`Command+C' still succeeds.  Empty TEXT is never written, so a program
cannot observe a spurious clipboard update."
  (and (stringp text)
       (> (length text) 0)
       (fboundp 'gui-set-selection)
       (condition-case nil
           (progn (gui-set-selection 'CLIPBOARD text) t)
         (error nil))))

(defun herdr-ghostel-compat-copy-or-send ()
  "Copy the Emacs region, or forward Command+C to the terminal.
With an active region, save it exactly as \\`M-w' does with
`kill-ring-save' and also put the same text on the system CLIPBOARD
selection, so `Command+C' reaches other applications.  Without a region
send super+c through Ghostel's key encoder so the terminal program can
copy its own selection instead.  Return the copied text, or the result
of forwarding the key."
  (if (use-region-p)
      (let ((begin (region-beginning))
            (end (region-end)))
        ;; Capture the text first so the clipboard write and the kill-ring
        ;; content are both derived from the same region, even if a filter
        ;; or an interprogram hook changes state during the save.
        (let ((text (herdr-ghostel-compat--region-text begin end)))
          (kill-ring-save begin end)
          (herdr-ghostel-compat--set-clipboard text)
          text))
    ;; Some legacy encoders drop Super and emit a literal c.  Guard only
    ;; this keystroke on bridged terminals, preserving encoded Super+C.
    (let ((send (bound-and-true-p ghostel--pty-out-function)))
      (cl-progv (and send '(ghostel--pty-out-function))
          (and send (list (lambda (bytes)
                            (unless (equal bytes "c") (funcall send bytes)))))
        (herdr-ghostel-compat--send-super "c")))))

(defun herdr-ghostel-compat--binding-plan ()
  "Return the keymap bindings installed by the compatibility adapter."
  (let ((keymap (herdr-ghostel-compat--keymap))
        (plan nil))
    (dolist (entry herdr-ghostel-compat-key-bindings)
      (dolist (key (cdr entry))
        (push (list keymap (kbd key) (car entry)) plan)))
    (nreverse plan)))

(defun herdr-ghostel-compat--restore-bindings ()
  "Restore every keymap binding recorded by the adapter."
  (dolist (record herdr-ghostel-compat--binding-records)
    (let ((keymap (plist-get record :keymap))
          (key (plist-get record :key))
          (command (plist-get record :command)))
      (when (and (keymapp keymap)
                 (eq (lookup-key keymap key) command))
        (define-key keymap key (plist-get record :previous)))))
  (setq herdr-ghostel-compat--binding-records nil))

(defun herdr-ghostel-compat--install-bindings (plan)
  "Install PLAN, recording each keymap's exact previous binding."
  (herdr-ghostel-compat--restore-bindings)
  (let (records)
    (dolist (binding plan)
      (pcase-let ((`(,keymap ,key ,command) binding))
        (push (list :keymap keymap
                    :key key
                    :command command
                    :previous (lookup-key keymap key))
              records)
        (define-key keymap key command)))
    (setq herdr-ghostel-compat--binding-records (nreverse records))))

(defun herdr-ghostel-compat-enabled-p ()
  "Return non-nil when all compatibility advice and bindings are installed."
  (and herdr-ghostel-compat--enabled
       (cl-every
        (lambda (target)
          (advice-member-p #'herdr-ghostel-compat--automatic-around target))
        herdr-ghostel-compat-advised-functions)
       herdr-ghostel-compat--binding-records
       (cl-every
        (lambda (record)
          (let ((keymap (plist-get record :keymap)))
            (and (keymapp keymap)
                 (eq (lookup-key keymap (plist-get record :key))
                     (plist-get record :command)))))
        herdr-ghostel-compat--binding-records)))

(defun herdr-ghostel-compat-enable ()
  "Install idempotent automatic-source advice and terminal key bindings.

Signal `herdr-ghostel-compat-error' when an advised function or the
semi-char keymap is missing.  Returning nil means the adapter was already
enabled."
  (if (herdr-ghostel-compat-enabled-p)
      nil
    (let ((missing (herdr-ghostel-compat-missing-targets)))
      (when missing
        (signal 'herdr-ghostel-compat-error
                (list "Pinned Ghostel compatibility target is unavailable"
                      missing))))
    (dolist (target herdr-ghostel-compat-advised-functions)
      (unless (advice-member-p
               #'herdr-ghostel-compat--automatic-around target)
        (advice-add target :around
                    #'herdr-ghostel-compat--automatic-around)))
    (herdr-ghostel-compat--install-bindings
     (herdr-ghostel-compat--binding-plan))
    (setq herdr-ghostel-compat--enabled t)
    t))

(defun herdr-ghostel-compat-disable ()
  "Remove only advice and bindings owned by this compatibility adapter."
  (herdr-ghostel-compat--restore-bindings)
  (dolist (target herdr-ghostel-compat-advised-functions)
    (when (advice-member-p
           #'herdr-ghostel-compat--automatic-around target)
      (advice-remove target
                     #'herdr-ghostel-compat--automatic-around)))
  (setq herdr-ghostel-compat--enabled nil)
  nil)

(provide 'herdr-ghostel-compat)

;;; herdr-ghostel-compat.el ends here
