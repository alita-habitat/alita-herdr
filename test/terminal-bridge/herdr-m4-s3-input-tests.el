;;; herdr-m4-s3-input-tests.el --- M4-S3 input, paste and IME tests -*- lexical-binding: t; -*-

;;; Commentary:

;; M4-7 evidence for terminal keyboard input, paste and input methods.
;;
;; Each test drives a real pinned Ghostel terminal through the real Herdr
;; engine and bridge, so the recorded send port shows exactly what would
;; reach Herdr Core:
;;
;; - a multi-line paste is one outbound send, never one send per line, and
;;   the bracketed-paste markers Ghostel's native encoder produces survive
;;   the engine/bridge data plane unchanged;
;; - an Emacs input-method commit becomes one outbound send with no lost or
;;   duplicated characters, and composition state is never forwarded;
;; - the display policy that enables the input-method integration binds no
;;   keys, so Ghostel exception keys, the layout `M-k M-b' intent and the
;;   Emacs `C-x' prefix keep their existing routing.
;;
;; Evidence boundary: these are batch tests.  They prove the byte-level
;; contract between Ghostel, the engine and the bridge.  They cannot prove
;; what a concrete OS input method (macOS pinyin, Hangul, kIME) hands to
;; Emacs, nor what a real shell does with the bracketed paste.  Those stay
;; GUI/real-terminal checks and are not claimed here.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-terminal-engine)
(require 'herdr-terminal-bridge)
(require 'herdr-ghostel-compat)
(require 'herdr-ghostel-display)
(require 'herdr-commands)
(require 'herdr-ghostel-test-env)

(defvar ghostel-ime-mode)
(defvar ghostel-ime--composition-buffer)
(defvar ghostel-inhibit-redraw-functions)
(defvar ghostel-inhibit-input-forwarding-functions)
(defvar ghostel-mode-map)
(defvar ghostel-semi-char-mode-map)

(declare-function ghostel-make-terminal
                  "ghostel" (buffer-or-name &rest arguments))
(declare-function ghostel-paste-string "ghostel" (string))
(declare-function ghostel-yank "ghostel" ())
(declare-function ghostel-xterm-paste "ghostel" (event))
(declare-function ghostel-write-output "ghostel" (bytes &optional no-reply))
(declare-function ghostel-ime--wrap-input-method "ghostel-ime" (key))
(declare-function ghostel-ime--reassert "ghostel-ime" ())
(declare-function ghostel-ime-lisp-composing-p
                  "ghostel-ime" (&optional buffer))
(declare-function ghostel--send-event "ghostel" ())

(defun herdr-test-m4-s3--ghostel ()
  "Prepare the pinned Ghostel checkout and its native module.
The project test directory is removed from `load-path' while Ghostel
loads so its own `compile' support is not shadowed."
  (let ((load-path
         (cl-remove-if
          (lambda (path)
            (equal (file-name-as-directory (expand-file-name path))
                   herdr-ghostel-test-test-directory))
          load-path)))
    (herdr-ghostel-test-prepare-environment)
    (require 'ghostel-ime nil t)))

(defun herdr-test-m4-s3--stack ()
  "Return (BRIDGE ENGINE BUFFER SENDS) for one real terminal.
SENDS is a one-element list holding the send port's recorded
(SOURCE . BYTES) entries in reverse order.  Outbound bytes travel the
production route: engine adapter, then bridge `from-engine' port."
  (herdr-test-m4-s3--ghostel)
  (let* ((sends (list nil))
         (bridge (herdr-terminal-bridge-create
                  'm4-s3-terminal
                  :session-id 'm4-s3-session
                  :send-port
                  (lambda (_bridge bytes source)
                    (setcar sends (cons (cons source bytes) (car sends)))))))
    (let ((engine
           (herdr-terminal-engine-create
            :id 'm4-s3-engine
            :columns 40
            :rows 10
            :input-callback
            (lambda (bytes source)
              (herdr-terminal-bridge-from-engine bridge bytes source)))))
      (herdr-terminal-bridge-attach bridge engine)
      (herdr-terminal-bridge-attached bridge)
      (list bridge engine
            (herdr-terminal-engine-owned-buffer engine)
            sends))))

(defun herdr-test-m4-s3--teardown (stack)
  "End the terminal and bridge held by STACK."
  (pcase-let ((`(,bridge ,_engine ,buffer ,_sends) stack))
    (when (buffer-live-p buffer)
      (ignore-errors
        (with-current-buffer buffer
          (herdr-ghostel-display-unconfigure-buffer))))
    (ignore-errors (herdr-terminal-bridge-ended bridge))))

(defmacro herdr-test-m4-s3--with-stack (binding &rest body)
  "Run BODY with BINDING bound to a fresh terminal stack."
  (declare (indent 1) (debug t))
  `(let ((,binding (herdr-test-m4-s3--stack)))
     (unwind-protect (progn ,@body)
       (herdr-test-m4-s3--teardown ,binding))))

(defun herdr-test-m4-s3--sends (sends)
  "Return SENDS' recorded entries oldest first."
  (reverse (car sends)))

(defun herdr-test-m4-s3--count-lines (string)
  "Return the number of line breaks in STRING."
  (let ((count 0)
        (index 0))
    (while (string-match "[\r\n]" string index)
      (setq count (1+ count)
            index (match-end 0)))
    count))

(defun herdr-test-m4-s3--keymap-bindings (keymap)
  "Return KEYMAP's direct bindings as a sorted (KEY . DEFINITION) list."
  (let (bindings)
    (map-keymap (lambda (key definition)
                  (push (cons key definition) bindings))
                keymap)
    (sort bindings
          (lambda (left right)
            (string-lessp (prin1-to-string (car left))
                          (prin1-to-string (car right)))))))

(ert-deftest herdr-test-m4-s3-paste-multiline-uses-bracketed-paste-once ()
  "A multi-line paste is one bracketed send, never one send per line."
  (herdr-test-m4-s3--with-stack stack
    (pcase-let ((`(,bridge ,_engine ,buffer ,sends) stack))
      ;; Program output enables bracketed paste mode 2004.
      (herdr-terminal-bridge-feed bridge "\e[?2004h")
      (with-current-buffer buffer
        (ghostel-paste-string "第一行\n第二行\n第三行"))
      (let ((recorded (herdr-test-m4-s3--sends sends)))
        (should (= 1 (length recorded)))
        (should (eq 'user (caar recorded)))
        (let ((payload (cdar recorded))
              (text (decode-coding-string (cdar recorded) 'utf-8)))
          ;; Ghostel's native encoder wraps the whole payload once.
          (should (string-prefix-p "\e[200~" payload))
          (should (string-suffix-p "\e[201~" payload))
          ;; Every line survives inside the single bracketed payload.
          (should (string-match-p "第一行" text))
          (should (string-match-p "第二行" text))
          (should (string-match-p "第三行" text))
          (should (= 2 (herdr-test-m4-s3--count-lines text)))
          ;; The bridge forwarded the payload verbatim and counted it once.
          (should (= (length payload)
                     (herdr-terminal-bridge-sent-bytes bridge))))))))

(ert-deftest herdr-test-m4-s3-paste-without-bracket-mode-stays-one-send ()
  "A paste in a terminal without mode 2004 is still one outbound send."
  (herdr-test-m4-s3--with-stack stack
    (pcase-let ((`(,_bridge ,_engine ,buffer ,sends) stack))
      (with-current-buffer buffer
        (ghostel-paste-string "alpha\nbeta"))
      (let* ((recorded (herdr-test-m4-s3--sends sends))
             (payload (cdar recorded)))
        (should (= 1 (length recorded)))
        (should (eq 'user (caar recorded)))
        (should-not (string-match-p "\e\\[200~" payload))
        (should (string-match-p "alpha" payload))
        (should (string-match-p "beta" payload))
        (should (= 1 (herdr-test-m4-s3--count-lines payload)))))))

(ert-deftest herdr-test-m4-s3-paste-never-becomes-key-sequences ()
  "Paste bytes are not re-encoded as typed keys on the way to Core."
  (herdr-test-m4-s3--with-stack stack
    (pcase-let ((`(,bridge ,_engine ,buffer ,sends) stack))
      (herdr-terminal-bridge-feed bridge "\e[?2004h")
      (with-current-buffer buffer
        (ghostel-paste-string "ls -la\ngit status"))
      (let ((payload (cdar (herdr-test-m4-s3--sends sends))))
        ;; A command-name paste must not arrive as printable key events,
        ;; so no per-character CSI-u key encoding is present.
        (should-not (string-match-p "\e\\[[0-9]+;[0-9]+u" payload))
        (should-not (string-match-p "\e\\[[0-9]+u" payload))
        (should (string-match-p "ls -la" payload))
        (should (string-match-p "git status" payload))))))

(ert-deftest herdr-test-m4-s3-ime-commit-is-one-exact-send ()
  "An Emacs input-method commit reaches Core once, with no loss or repeat."
  (herdr-test-m4-s3--with-stack stack
    (pcase-let ((`(,bridge ,_engine ,buffer ,sends) stack))
      (with-current-buffer buffer
        (should (herdr-ghostel-display-configure-buffer))
        (should (herdr-ghostel-display-ime-mode-p))
        (let ((committed "日本語")
              (sent nil))
          (setq-local input-method-function
                      (lambda (_key) (insert committed) nil))
          (setq-local current-input-method "herdr-m4-s3-ime")
          (run-hooks 'input-method-activate-hook)
          ;; The integration, not the insert-forwarding repair path, owns
          ;; the commit inside a terminal-input mode.
          (should (eq input-method-function
                      #'ghostel-ime--wrap-input-method))
          (let ((point-before (point)))
            (funcall input-method-function ?a)
            (should (= point-before (point)))
            (should (equal "" (buffer-string))))
          (setq sent (herdr-test-m4-s3--sends sends))
          (should (= 1 (length sent)))
          (should (eq 'user (caar sent)))
          (should (equal (encode-coding-string committed 'utf-8)
                         (cdar sent)))
          ;; The committed text is not duplicated into the renderer buffer
          ;; and not re-sent on the next command.
          (run-hooks 'post-command-hook)
          (should (= 1 (length (herdr-test-m4-s3--sends sends))))
          (should (= (length (cdar sent))
                     (herdr-terminal-bridge-sent-bytes bridge))))))))

(ert-deftest herdr-test-m4-s3-ime-repeated-commits-stay-separate ()
  "Two input-method commits produce two exact sends, never one merged send."
  (herdr-test-m4-s3--with-stack stack
    (pcase-let ((`(,_bridge ,_engine ,buffer ,sends) stack))
      (with-current-buffer buffer
        (should (herdr-ghostel-display-configure-buffer))
        (dolist (text '("中" "文字"))
          (let ((committed text))
            (setq-local input-method-function
                        (lambda (_key) (insert committed) nil))
            (setq-local current-input-method "herdr-m4-s3-ime")
            (run-hooks 'input-method-activate-hook)
            (funcall input-method-function ?a)))
        (should (equal (mapcar
                        (lambda (entry)
                          (encode-coding-string (cdr entry) 'utf-8))
                        (herdr-test-m4-s3--sends sends))
                       (list (encode-coding-string "中" 'utf-8)
                             (encode-coding-string "文字" 'utf-8))))
        (should (equal "" (buffer-string)))))))

(ert-deftest herdr-test-m4-s3-ime-installs-composition-inhibitors ()
  "The configured terminal inhibits redraw and forwarding while composing."
  (herdr-test-m4-s3--with-stack stack
    (pcase-let ((`(,_bridge ,_engine ,buffer ,_sends) stack))
      (with-current-buffer buffer
        (should (herdr-ghostel-display-configure-buffer))
        (should (memq 'ghostel-ime--reassert post-command-hook))
        (should (memq 'ghostel-ime-lisp-composing-p
                      ghostel-inhibit-redraw-functions))
        (should (memq 'ghostel-ime-lisp-composing-p
                      ghostel-inhibit-input-forwarding-functions))
        ;; Inside a composition the forwarder must stay off.
        (let ((ghostel-ime--composition-buffer (current-buffer)))
          (should (run-hook-with-args-until-success
                   'ghostel-inhibit-input-forwarding-functions)))
        (should (herdr-ghostel-display-unconfigure-buffer))
        (should-not (memq 'ghostel-ime--reassert post-command-hook))
        (should-not (memq 'ghostel-ime-lisp-composing-p
                          ghostel-inhibit-input-forwarding-functions))))))

(defun herdr-test-m4-s3--keymap-snapshot (keymaps)
  "Return KEYMAPS' direct bindings as a comparable list."
  (mapcar (lambda (keymap)
            (cons keymap (herdr-test-m4-s3--keymap-bindings keymap)))
          keymaps))

(ert-deftest herdr-test-m4-s3-display-policy-binds-no-keys ()
  "Configuring the terminal leaves every key route exactly as Ghostel set it."
  (herdr-test-m4-s3--with-stack stack
    (let ((buffer (nth 2 stack)))
      (herdr-ghostel-compat-disable)
      (unwind-protect
          (progn
            (should (herdr-ghostel-compat-enable))
            (with-current-buffer buffer
              (let* ((keymaps (list ghostel-semi-char-mode-map
                                    ghostel-mode-map
                                    global-map))
                     (before (herdr-test-m4-s3--keymap-snapshot keymaps))
                     (read-only-before buffer-read-only)
                     (mark-before mark-active))
                (should (herdr-ghostel-display-configure-buffer))
                (should (equal before
                               (herdr-test-m4-s3--keymap-snapshot keymaps)))
                (should (eq read-only-before buffer-read-only))
                (should (eq mark-before mark-active))
                ;; Ghostel's own paste and exception keys are untouched.
                (should (eq (lookup-key ghostel-semi-char-mode-map
                                        (kbd "<xterm-paste>"))
                            #'ghostel-xterm-paste))
                (should (eq (lookup-key ghostel-semi-char-mode-map (kbd "C-y"))
                            #'ghostel-yank))
                (should (eq (lookup-key ghostel-semi-char-mode-map
                                        (kbd "s-<return>"))
                            #'herdr-internal-ghostel-send-super-return))
                (should (eq (lookup-key ghostel-semi-char-mode-map (kbd "M-w"))
                            #'herdr-internal-ghostel-copy-or-send))
                ;; `C-x' and `M-k' keep Ghostel's own routing; the Herdr
                ;; layer takes neither of them over.
                (should (eq (lookup-key ghostel-semi-char-mode-map (kbd "C-x"))
                            #'ghostel--send-event))
                (should (eq (lookup-key ghostel-semi-char-mode-map (kbd "M-k"))
                            #'ghostel--send-event))
                ;; The layout intent command still exists for `M-k M-b'.
                (should (commandp 'alita-herdr-file-tree-toggle)))))
        (herdr-ghostel-compat-disable)))))

(provide 'herdr-m4-s3-input-tests)
;;; herdr-m4-s3-input-tests.el ends here
