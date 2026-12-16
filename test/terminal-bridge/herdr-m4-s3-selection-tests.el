;;; herdr-m4-s3-selection-tests.el --- M4-S3 mouse and selection tests -*- lexical-binding: t; -*-

;;; Commentary:

;; M4-10 evidence for terminal mouse routing and the selection/copy boundary.
;;
;; Click positioning, wheel scrolling and drag selection themselves are
;; implemented by Ghostel and dispatched from real input events.  These tests
;; therefore lock the two things the Herdr layer is responsible for:
;;
;; - ownership: the Herdr display policy and compatibility adapter change no
;;   mouse, wheel or selection key, so click/wheel/drag routing stays Ghostel's,
;;   and a terminal without mouse tracking leaves wheel events to ordinary
;;   Emacs scrolling instead of swallowing them;
;; - boundary: `Command+C'/`M-w' copy exactly the Emacs region when there is
;;   one, send at most one program-side `super+c' when there is not, never
;;   inject text the user did not select, and never disturb the read-only or
;;   semi-char state of the terminal.
;;
;; Evidence boundary: batch Emacs has no window showing the terminal, so
;; Ghostel never renders glyphs into the buffer and no real mouse or wheel
;; event can be dispatched.  Positioning a click, hit-testing a wheel notch,
;; the visual drag selection and the resulting kill-ring content on renderer
;; text are therefore NOT verified here; they remain GUI checks.  What is
;; verified is the routing metadata and the byte-level copy boundary.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-terminal-engine)
(require 'herdr-terminal-bridge)
(require 'herdr-ghostel-compat)
(require 'herdr-ghostel-display)
(require 'herdr-ghostel-test-env)

(defvar ghostel--input-mode)
(defvar ghostel--scroll-intercept-map)
(defvar ghostel--term)
(defvar ghostel--pty-out-function)
(defvar ghostel-mode-map)
(defvar ghostel-semi-char-mode-map)

(declare-function ghostel-copy-mode "ghostel" ())
(declare-function ghostel-semi-char-mode "ghostel" ())
(declare-function ghostel-send-key "ghostel" (key-name &optional mods))
(declare-function ghostel-write-output "ghostel" (bytes &optional no-reply))
(declare-function ghostel--forward-scroll-event "ghostel" (event button))
(declare-function ghostel--mouse-tracking-p "ghostel" (term))

(defun herdr-test-m4-s3-selection--ghostel ()
  "Prepare the pinned Ghostel checkout and its native module."
  (let ((load-path
         (cl-remove-if
          (lambda (path)
            (equal (file-name-as-directory (expand-file-name path))
                   herdr-ghostel-test-test-directory))
          load-path)))
    (herdr-ghostel-test-prepare-environment)))

(defun herdr-test-m4-s3-selection--stack ()
  "Return (BRIDGE ENGINE BUFFER SENDS) for one real terminal."
  (herdr-test-m4-s3-selection--ghostel)
  (let* ((sends (list nil))
         (bridge (herdr-terminal-bridge-create
                  'm4-s3-selection-terminal
                  :session-id 'm4-s3-session
                  :send-port
                  (lambda (_bridge bytes source)
                    (setcar sends (cons (cons source bytes) (car sends)))))))
    (let ((engine
           (herdr-terminal-engine-create
            :id 'm4-s3-selection-engine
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

(defun herdr-test-m4-s3-selection--teardown (stack)
  "End the terminal and bridge held by STACK."
  (pcase-let ((`(,bridge ,_engine ,buffer ,_sends) stack))
    (when (buffer-live-p buffer)
      (ignore-errors
        (with-current-buffer buffer
          (herdr-ghostel-display-unconfigure-buffer))))
    (ignore-errors (herdr-terminal-bridge-ended bridge))))

(defmacro herdr-test-m4-s3-selection--with-stack (binding &rest body)
  "Run BODY with BINDING bound to a fresh terminal stack."
  (declare (indent 1) (debug t))
  `(let ((,binding (herdr-test-m4-s3-selection--stack)))
     (unwind-protect (progn ,@body)
       (herdr-test-m4-s3-selection--teardown ,binding))))

(defun herdr-test-m4-s3-selection--sends (sends)
  "Return SENDS' recorded entries oldest first."
  (reverse (car sends)))

(defun herdr-test-m4-s3-selection--keymap-bindings (keymap)
  "Return KEYMAP's direct bindings as a sorted (KEY . DEFINITION) list."
  (let (bindings)
    (map-keymap (lambda (key definition)
                  (push (cons key definition) bindings))
                keymap)
    (sort bindings
          (lambda (left right)
            (string-lessp (prin1-to-string (car left))
                          (prin1-to-string (car right)))))))

(ert-deftest herdr-test-m4-s3-selection-mouse-routing-stays-with-ghostel ()
  "Click, wheel and selection keys keep Ghostel's own commands."
  (herdr-test-m4-s3-selection--with-stack stack
    (let ((buffer (nth 2 stack)))
      (herdr-ghostel-compat-disable)
      (unwind-protect
          (progn
            (should (herdr-ghostel-compat-enable))
            (with-current-buffer buffer
              (let* ((keymaps (list ghostel-semi-char-mode-map
                                    ghostel-mode-map
                                    ghostel--scroll-intercept-map))
                     (before
                      (mapcar
                       (lambda (keymap)
                         (cons keymap
                               (herdr-test-m4-s3-selection--keymap-bindings
                                keymap)))
                       keymaps)))
                (should (herdr-ghostel-display-configure-buffer))
                (should
                 (equal before
                        (mapcar
                         (lambda (keymap)
                           (cons keymap
                                 (herdr-test-m4-s3-selection--keymap-bindings
                                  keymap)))
                         keymaps))))
              ;; Ghostel still owns every pointer gesture on the terminal.
              (dolist (entry
                       (list
                        (cons "<down-mouse-1>" 'ghostel-mouse-press-or-copy-mode)
                        (cons "<mouse-1>" 'ghostel-mouse-release-or-set-point)
                        (cons "<drag-mouse-1>" 'ghostel-mouse-drag-or-set-region)
                        (cons "<mouse-2>" 'ghostel-mouse-paste-primary-or-release)
                        (cons "<down-mouse-3>" 'ghostel--mouse-press)
                        (cons "<drag-mouse-3>" 'ghostel--mouse-drag)))
                (should (eq (lookup-key ghostel-mode-map (kbd (car entry)))
                            (cdr entry))))
              ;; Wheel events keep Ghostel's tracking-aware intercept.
              (should (eq (lookup-key ghostel--scroll-intercept-map
                                      (kbd "<wheel-up>"))
                          'ghostel--scroll-intercept-up))
              (should (eq (lookup-key ghostel--scroll-intercept-map
                                      (kbd "<mouse-4>"))
                          'ghostel--scroll-intercept-up))
              (should (memq 'ghostel--emulation-alist
                            emulation-mode-map-alists))
              ;; The terminal keeps its own yank binding for pasted input.
              (should (eq (lookup-key ghostel-semi-char-mode-map (kbd "C-y"))
                          'ghostel-yank))))
        (herdr-ghostel-compat-disable)))))

(ert-deftest herdr-test-m4-s3-selection-wheel-falls-through-without-tracking ()
  "A terminal without mouse tracking never consumes wheel or click events."
  (herdr-test-m4-s3-selection--with-stack stack
    (pcase-let ((`(,bridge ,_engine ,buffer ,sends) stack))
      (with-current-buffer buffer
        (should-not (ghostel--mouse-tracking-p ghostel--term))
        ;; Wheel events stay available to the user's scroll package.
        (should-not (ghostel--forward-scroll-event nil 4))
        (should-not (ghostel--forward-scroll-event nil 5)))
      ;; A program that enables mouse tracking takes the pointer over.
      (herdr-terminal-bridge-feed bridge "\e[?1000h")
      (with-current-buffer buffer
        (should (ghostel--mouse-tracking-p ghostel--term)))
      ;; Taking the pointer over sends nothing on its own.
      (should-not (herdr-test-m4-s3-selection--sends sends)))))

(ert-deftest herdr-test-m4-s3-selection-copy-sends-super-c-only ()
  "Without a selection, the copy dispatcher sends at most one `super+c'."
  (herdr-test-m4-s3-selection--with-stack stack
    (pcase-let ((`(,bridge ,_engine ,buffer ,sends) stack))
      (herdr-ghostel-compat-disable)
      (unwind-protect
          (progn
            (should (herdr-ghostel-compat-enable))
            ;; A program with the kitty keyboard protocol gets CSI-u super+c.
            (herdr-terminal-bridge-feed bridge "\e[>1u")
            (let ((kill-ring (list "keep")))
              (with-current-buffer buffer
                (goto-char (point-min))
                (set-mark (point-min))
                (activate-mark)
                ;; A zero-width mark is not a selection: nothing to copy.
                (should-not (use-region-p))
                (herdr-ghostel-compat-copy-or-send))
              (should (equal kill-ring '("keep"))))
            (let ((recorded (herdr-test-m4-s3-selection--sends sends)))
              (should (= 1 (length recorded)))
              (should (eq 'user (caar recorded)))
              (should (equal "\e[99;9u" (cdar recorded))))
            (should (= (length "\e[99;9u")
                       (herdr-terminal-bridge-sent-bytes bridge))))
        (herdr-ghostel-compat-disable)))))

(ert-deftest herdr-test-m4-s3-selection-copy-injects-no-text ()
  "A copy with no program-side encoding injects no character into Core."
  (herdr-test-m4-s3-selection--with-stack stack
    (pcase-let ((`(,bridge ,_engine ,buffer ,sends) stack))
      (herdr-ghostel-compat-disable)
      (unwind-protect
          (progn
            (should (herdr-ghostel-compat-enable))
            (let ((kill-ring (list "keep")))
              (with-current-buffer buffer
                (goto-char (point-min))
                (deactivate-mark)
                (herdr-ghostel-compat-copy-or-send))
              (should (equal kill-ring '("keep"))))
            ;; Legacy encoding has no super modifier: no bytes, no guessing.
            (should-not (herdr-test-m4-s3-selection--sends sends))
            (should (= 0 (herdr-terminal-bridge-sent-bytes bridge))))
        (herdr-ghostel-compat-disable)))))

(ert-deftest herdr-test-selection-legacy-copy-suppresses-only-bare-c ()
  "Simulate a legacy encoder even when the host handles Super correctly."
  (with-temp-buffer
    (let* ((received nil)
           (ghostel--pty-out-function (lambda (bytes) (push bytes received))))
      (cl-letf (((symbol-function 'ghostel-send-key)
                 (lambda (key mods)
                   (should (equal (list key mods) '("c" "super")))
                   (funcall ghostel--pty-out-function "c"))))
        (herdr-ghostel-compat-copy-or-send))
      (should-not received)
      (funcall ghostel--pty-out-function "c")
      (should (equal received '("c"))))))

(ert-deftest herdr-test-m4-s3-selection-region-copy-stays-local ()
  "An active region is copied exactly and produces no terminal traffic."
  (herdr-test-m4-s3-selection--with-stack stack
    (pcase-let ((`(,bridge ,_engine ,_buffer ,sends) stack))
      (herdr-ghostel-compat-disable)
      (unwind-protect
          (progn
            (should (herdr-ghostel-compat-enable))
            (let ((kill-ring (list "older")))
              (with-temp-buffer
                (insert "selected text")
                (goto-char (point-min))
                (set-mark (+ (point-min) 8))
                (activate-mark)
                (should (use-region-p))
                (herdr-ghostel-compat-copy-or-send))
              ;; Exactly the region, and nothing replaces it.
              (should (equal (car kill-ring) "selected")))
            (should-not (herdr-test-m4-s3-selection--sends sends))
            (should (= 0 (herdr-terminal-bridge-sent-bytes bridge))))
        (herdr-ghostel-compat-disable)))))

(ert-deftest herdr-test-m4-s3-selection-readonly-state-survives-policy ()
  "Copy mode keeps its read-only state across display configure/unconfigure."
  (herdr-test-m4-s3-selection--with-stack stack
    (let ((buffer (nth 2 stack)))
      (with-current-buffer buffer
        (setq-local line-spacing 7)
        (ghostel-copy-mode)
        (should (eq 'copy ghostel--input-mode))
        (should buffer-read-only)
        (should (herdr-ghostel-display-configure-buffer))
        (should buffer-read-only)
        (should (eq 'copy ghostel--input-mode))
        (should-not (use-region-p))
        (should (herdr-ghostel-display-unconfigure-buffer))
        (should buffer-read-only)
        (should (eq 'copy ghostel--input-mode))
        (should (eql 7 line-spacing))
        (should-not (herdr-ghostel-display-ime-mode-p))
        (ghostel-semi-char-mode)
        (should (eq 'semi-char ghostel--input-mode))
        (should-not buffer-read-only)
        (should (eq 'semi-char ghostel--input-mode))))))

(provide 'herdr-m4-s3-selection-tests)
;;; herdr-m4-s3-selection-tests.el ends here
