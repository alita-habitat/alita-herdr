;;; herdr-ghostel-keyboard-copy-tests.el --- Ghostel keyboard copy tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Verify the Herdr Ghostel compatibility adapter installs its terminal
;; key bindings only inside the enable/disable lifecycle, routes Super
;; keys through Ghostel's key encoder, restores exact prior bindings and
;; leaves Ghostel's native read-only copy commands untouched.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-ghostel-compat)
(require 'herdr-test-helper)
(require 'herdr-ghostel-test-env)

(declare-function ghostel--send-event "ghostel" ())
(declare-function ghostel-readonly-copy "ghostel" ())
(declare-function ghostel-send-key "ghostel" (key-name &optional mods))

(defvar ghostel-semi-char-mode-map)
(defvar ghostel-readonly-mode-map)

(defconst herdr-test-keyboard--bindings
  '((ghostel-semi-char-mode-map "s-<return>")
    (ghostel-semi-char-mode-map "s-RET")
    (ghostel-semi-char-mode-map "s-c")
    (ghostel-semi-char-mode-map "M-w"))
  "Keymap bindings owned by the compatibility adapter.")

(defun herdr-test-keyboard--lookup (map-symbol key)
  "Return KEY's binding in MAP-SYMBOL."
  (lookup-key (symbol-value map-symbol) (kbd key)))

(defun herdr-test-keyboard--available-p ()
  "Return non-nil when the pinned Ghostel keymaps are available."
  (condition-case nil
      (progn
        (unless (featurep 'ghostel)
          (herdr-ghostel-test-prepare-environment))
        (and (keymapp ghostel-semi-char-mode-map)
             (keymapp ghostel-readonly-mode-map)
             (fboundp 'ghostel-send-key)
             (fboundp 'ghostel-readonly-copy)))
    (error nil)))

(defmacro herdr-test-keyboard--with-enabled (&rest body)
  "Run BODY with a fresh enabled compatibility adapter."
  (declare (indent 0) (debug t))
  `(unwind-protect
       (progn
         (herdr-ghostel-compat-disable)
         (should (herdr-ghostel-compat-enable))
         ,@body)
     (herdr-ghostel-compat-disable)))

(ert-deftest herdr-test-ghostel-keyboard-super-return-uses-encoder ()
  "Command+Return and s-RET send (\"return\" . \"super\") as user input."
  (skip-unless (herdr-test-keyboard--available-p))
  (let (sent)
    (cl-letf (((symbol-function 'ghostel-send-key)
               (lambda (key-name &optional mods)
                 (push (list key-name mods
                             herdr-terminal-engine-outbound-source
                             herdr-terminal-bridge-outbound-source)
                       sent))))
      (herdr-test-keyboard--with-enabled
        (dolist (key '("s-<return>" "s-RET"))
          (call-interactively
           (herdr-test-keyboard--lookup 'ghostel-semi-char-mode-map key)))))
    (should (equal (nreverse sent)
                   '(("return" "super" user user)
                     ("return" "super" user user))))))

(ert-deftest herdr-test-ghostel-keyboard-region-copies-through-kill-ring ()
  "An active Emacs region is copied without sending a terminal key."
  (skip-unless (herdr-test-keyboard--available-p))
  (let ((sent nil)
        (kill-ring nil))
    (cl-letf (((symbol-function 'ghostel-send-key)
               (lambda (&rest arguments) (push arguments sent))))
      (herdr-test-keyboard--with-enabled
        (with-temp-buffer
          (insert "copy me")
          (goto-char (point-min))
          (set-mark (point-max))
          (activate-mark)
          (should (use-region-p))
          (herdr-ghostel-compat-copy-or-send))))
    (should-not sent)
    (should (equal kill-ring '("copy me")))))

(ert-deftest herdr-test-ghostel-keyboard-no-region-forwards-super-c ()
  "Without a region, the copy dispatcher sends (\"c\" . \"super\")."
  (skip-unless (herdr-test-keyboard--available-p))
  (let ((sent nil)
        (kill-ring (list "keep")))
    (cl-letf (((symbol-function 'ghostel-send-key)
               (lambda (key-name &optional mods)
                 (push (list key-name mods
                             herdr-terminal-engine-outbound-source
                             herdr-terminal-bridge-outbound-source)
                       sent))))
      (herdr-test-keyboard--with-enabled
        (with-temp-buffer
          (insert "no region")
          (goto-char (point-min))
          (deactivate-mark)
          (should-not (use-region-p))
          (herdr-ghostel-compat-copy-or-send))))
    (should (equal (nreverse sent)
                   '(("c" "super" user user))))
    (should (equal kill-ring '("keep")))))

(ert-deftest herdr-test-ghostel-keyboard-semi-char-keeps-readonly-copy ()
  "Semi-char gets the dispatcher while read-only keeps Ghostel's copy."
  (skip-unless (herdr-test-keyboard--available-p))
  (herdr-test-keyboard--with-enabled
    (dolist (key '("s-<return>" "s-RET"))
      (should (eq (herdr-test-keyboard--lookup
                   'ghostel-semi-char-mode-map key)
                  #'herdr-internal-ghostel-send-super-return)))
    (dolist (key '("s-c" "M-w"))
      (should (eq (herdr-test-keyboard--lookup
                   'ghostel-semi-char-mode-map key)
                  #'herdr-internal-ghostel-copy-or-send)))
    (should (eq (herdr-test-keyboard--lookup
                 'ghostel-readonly-mode-map "M-w")
                #'ghostel-readonly-copy))
    (should (eq (herdr-test-keyboard--lookup
                 'ghostel-readonly-mode-map "C-w")
                #'ghostel-readonly-copy))))

(ert-deftest herdr-test-ghostel-keyboard-enable-disable-is-idempotent ()
  "Enabling twice is a no-op and disabling twice restores exact bindings."
  (skip-unless (herdr-test-keyboard--available-p))
  (herdr-ghostel-compat-disable)
  (let ((originals
         (mapcar (lambda (entry)
                   (cons entry
                         (herdr-test-keyboard--lookup
                          (car entry) (cadr entry))))
                 herdr-test-keyboard--bindings)))
    (unwind-protect
        (progn
          (should (herdr-ghostel-compat-enable))
          (should-not (herdr-ghostel-compat-enable))
          (should (herdr-ghostel-compat-enabled-p))
          (should-not (herdr-ghostel-compat-disable))
          (should-not (herdr-ghostel-compat-enabled-p))
          (should-not (herdr-ghostel-compat-disable))
          (dolist (entry originals)
            (should
             (equal (herdr-test-keyboard--lookup
                     (car (car entry)) (cadr (car entry)))
                    (cdr entry)))))
      (herdr-ghostel-compat-disable))))

(ert-deftest herdr-test-ghostel-keyboard-disable-without-enable-is-noop ()
  "Disabling an inactive adapter leaves ordinary Ghostel bindings alone."
  (skip-unless (herdr-test-keyboard--available-p))
  (herdr-ghostel-compat-disable)
  (let ((before
         (mapcar (lambda (entry)
                   (cons entry
                         (herdr-test-keyboard--lookup
                          (car entry) (cadr entry))))
                 herdr-test-keyboard--bindings)))
    (should-not (herdr-ghostel-compat-disable))
    (should-not (herdr-ghostel-compat-disable))
    (dolist (entry before)
      (should
       (equal (herdr-test-keyboard--lookup
               (car (car entry)) (cadr (car entry)))
              (cdr entry))))
    (should-not (herdr-test-keyboard--lookup
                 'ghostel-semi-char-mode-map "s-c"))
    (should (eq (herdr-test-keyboard--lookup
                 'ghostel-semi-char-mode-map "M-w")
                #'ghostel--send-event))))

;;; herdr-ghostel-keyboard-copy-tests.el ends here
