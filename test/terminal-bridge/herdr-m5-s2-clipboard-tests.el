;;; herdr-m5-s2-clipboard-tests.el --- M5-S2 terminal clipboard tests -*- lexical-binding: t; -*-

;;; Commentary:

;; M5-10 evidence for the terminal clipboard boundary.
;;
;; The Herdr compatibility adapter owns exactly one side of the clipboard:
;; `Command+C' (`s-c') with an Emacs region.  These tests lock that:
;;
;; - the copied text is written to the system CLIPBOARD selection with the
;;   same text the Emacs kill ring receives, so `M-w' keeps its Emacs
;;   meaning and the two never disagree;
;; - a frame without clipboard support, or an empty selection, never turns
;;   a copy into an error and never invents clipboard traffic;
;; - without a region the key is still forwarded to the terminal program as
;;   one `super+c' user input, and nothing is copied;
;; - a multi-line clipboard round trip reaches the terminal as one
;;   bracketed paste, never as one submission per line, and the paste keys
;;   stay Ghostel's own (`C-y', `S-<insert>', `<remap> <yank>').
;;
;; Evidence boundary: this is a batch Emacs, so the CLIPBOARD selection is
;; stubbed and no real macOS pasteboard is read.  The GUI behaviour of
;; `gui-set-selection' (NSPasteboard ownership, other applications seeing
;; the copy) remains a GUI check and is not claimed here.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-terminal-engine)
(require 'herdr-terminal-bridge)
(require 'herdr-ghostel-compat)
(require 'herdr-ghostel-display)
(require 'herdr-ghostel-test-env)

(defvar ghostel-mode-map)
(defvar ghostel-semi-char-mode-map)

(declare-function ghostel-paste-string "ghostel" (string))
(declare-function ghostel-send-key "ghostel" (key-name &optional mods))
(declare-function ghostel-yank "ghostel" ())

(defun herdr-test-m5-s2-clipboard--ghostel ()
  "Prepare the pinned Ghostel checkout and its native module."
  (let ((load-path
         (cl-remove-if
          (lambda (path)
            (equal (file-name-as-directory (expand-file-name path))
                   herdr-ghostel-test-test-directory))
          load-path)))
    (herdr-ghostel-test-prepare-environment)))

(defun herdr-test-m5-s2-clipboard--stack ()
  "Return (BRIDGE ENGINE BUFFER SENDS) for one real terminal."
  (herdr-test-m5-s2-clipboard--ghostel)
  (let* ((sends (list nil))
         (bridge (herdr-terminal-bridge-create
                  'm5-s2-clipboard-terminal
                  :session-id 'm5-s2-clipboard-session
                  :send-port
                  (lambda (_bridge bytes source)
                    (setcar sends
                            (cons (cons source bytes) (car sends)))))))
    (let ((engine
           (herdr-terminal-engine-create
            :id 'm5-s2-clipboard-engine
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

(defmacro herdr-test-m5-s2-clipboard--with-stack (binding &rest body)
  "Run BODY with BINDING bound to a fresh terminal stack."
  (declare (indent 1) (debug t))
  `(let ((,binding (herdr-test-m5-s2-clipboard--stack)))
     (unwind-protect (progn ,@body)
       (herdr-terminal-bridge-ended (car ,binding)))))

(defun herdr-test-m5-s2-clipboard--sends (sends)
  "Return SENDS' recorded entries oldest first."
  (reverse (car sends)))

(defmacro herdr-test-m5-s2-clipboard--with-clipboard (written &rest body)
  "Run BODY with WRITTEN collecting (TYPE . TEXT) clipboard writes.
`gui-set-selection' is stubbed so the system selection is never touched."
  (declare (indent 1) (debug t))
  `(let ((,written nil))
     (cl-letf (((symbol-function 'gui-set-selection)
                (lambda (type text)
                  (push (cons type text) ,written)
                  text)))
       ,@body)
     (nreverse ,written)))

(defun herdr-test-m5-s2-clipboard--clipboard-values (writes)
  "Return the distinct values written by WRITES, in order.
`kill-ring-save' forwards the text through `interprogram-cut-function'
as well, so the adapter's own write may be the second identical one."
  (cl-remove-duplicates (mapcar #'cdr writes) :test #'equal :from-end t))

(defun herdr-test-m5-s2-clipboard--with-region (text function)
  "Call zero-argument FUNCTION in a temp buffer with TEXT selected."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (set-mark (point-max))
    (activate-mark)
    (should (use-region-p))
    (funcall function)))

(ert-deftest herdr-test-m5-s2-clipboard-copy-writes-system-selection ()
  "Command+C puts exactly the selected text on the CLIPBOARD selection."
  (let ((kill-ring (list "older")))
    (let ((written
           (herdr-test-m5-s2-clipboard--with-clipboard writes
             (herdr-test-m5-s2-clipboard--with-region
              "selected text"
              #'herdr-ghostel-compat-copy-or-send))))
      (should written)
      (should (cl-every (lambda (write) (eq 'CLIPBOARD (car write)))
                        written))
      (should (equal (herdr-test-m5-s2-clipboard--clipboard-values written)
                     '("selected text"))))
    ;; The Emacs copy semantics of `M-w' are unchanged.
    (should (equal kill-ring '("selected text" "older")))))

(ert-deftest herdr-test-m5-s2-clipboard-copy-multiline-selection-intact ()
  "A multi-line selection reaches the clipboard byte-for-byte."
  (let ((kill-ring nil)
        (text "alpha\nbeta\ngamma"))
    (let ((written
           (herdr-test-m5-s2-clipboard--with-clipboard writes
             (herdr-test-m5-s2-clipboard--with-region
              text
              #'herdr-ghostel-compat-copy-or-send))))
      (should (equal (herdr-test-m5-s2-clipboard--clipboard-values written)
                     (list text))))
    (should (equal (car kill-ring) text)))
  ;; The adapter's own clipboard write is plain, so no face or property
  ;; leak crosses over, even when the Emacs kill ring keeps them.
  (let ((written
         (herdr-test-m5-s2-clipboard--with-clipboard writes
           (with-temp-buffer
             (insert (propertize "styled" 'face 'bold))
             (goto-char (point-min))
             (set-mark (point-max))
             (activate-mark)
             (herdr-ghostel-compat-copy-or-send)))))
    (should (equal (herdr-test-m5-s2-clipboard--clipboard-values written)
                   '("styled")))
    (should-not (text-properties-at 0 (cdar (last written))))))

(ert-deftest herdr-test-m5-s2-clipboard-copy-without-region-forwards-key ()
  "Without a region nothing is copied and one `super+c' is forwarded."
  (let ((kill-ring (list "keep"))
        (sent nil))
    (cl-letf (((symbol-function 'ghostel-send-key)
               (lambda (key-name &optional mods)
                 (push (list key-name mods
                             herdr-terminal-engine-outbound-source
                             herdr-terminal-bridge-outbound-source)
                       sent))))
      (let ((written
             (herdr-test-m5-s2-clipboard--with-clipboard writes
               (with-temp-buffer
                 (insert "no region")
                 (goto-char (point-min))
                 (deactivate-mark)
                 (should-not (use-region-p))
                 (herdr-ghostel-compat-copy-or-send)))))
        (should-not written)))
    (should (equal (nreverse sent) '(("c" "super" user user))))
    (should (equal kill-ring '("keep")))))

(ert-deftest herdr-test-m5-s2-clipboard-copy-survives-unsupported-frame ()
  "A frame without clipboard support still copies into the kill ring."
  ;; A daemon or TTY frame has no interprogram integration and no
  ;; CLIPBOARD selection: the kill-ring copy must still happen.
  (let ((kill-ring nil)
        (interprogram-cut-function nil)
        (select-enable-clipboard nil))
    (cl-letf (((symbol-function 'gui-set-selection)
               (lambda (&rest _arguments)
                 (error "Selection type CLIPBOARD not supported"))))
      (herdr-test-m5-s2-clipboard--with-region
       "still copied"
       (lambda ()
         ;; The command never signals and still reports the copied text.
         (should (equal (herdr-ghostel-compat-copy-or-send) "still copied")))))
    (should (equal kill-ring '("still copied")))))

(ert-deftest herdr-test-m5-s2-clipboard-copy-never-writes-empty-text ()
  "An empty selection never produces a clipboard write."
  (let ((kill-ring nil))
    (let ((written
           (herdr-test-m5-s2-clipboard--with-clipboard writes
             (with-temp-buffer
               (insert "")
               (goto-char (point-min))
               (set-mark (point-min))
               (activate-mark)
               ;; A zero-width mark is not a selection; the key is forwarded.
               (should-not (use-region-p))
               (cl-letf (((symbol-function 'ghostel-send-key)
                          (lambda (&rest _arguments) nil)))
                 (herdr-ghostel-compat-copy-or-send))))))
      (should-not written))
    ;; `herdr-ghostel-compat--set-clipboard' refuses empty text directly too.
    (let ((writes nil))
      (cl-letf (((symbol-function 'gui-set-selection)
                 (lambda (type text) (push (cons type text) writes))))
        (should-not (herdr-ghostel-compat--set-clipboard ""))
        (should-not (herdr-ghostel-compat--set-clipboard nil)))
      (should-not writes))))

(ert-deftest herdr-test-m5-s2-clipboard-multiline-paste-is-one-send ()
  "A multi-line clipboard paste is one bracketed send, never text per line."
  (herdr-test-m5-s2-clipboard--with-stack stack
    (pcase-let ((`(,bridge ,_engine ,buffer ,sends) stack))
      (herdr-ghostel-compat-disable)
      (unwind-protect
          (progn
            (should (herdr-ghostel-compat-enable))
            ;; Program output enables bracketed paste mode 2004.
            (herdr-terminal-bridge-feed bridge "\e[?2004h")
            (let ((kill-ring nil)
                  (text "first\nsecond\nthird"))
              ;; Copy exactly like `Command+C' does, then paste the value the
              ;; system clipboard would hand back (GUI Emacs reads it through
              ;; `interprogram-paste-function').
              (let ((written
                     (herdr-test-m5-s2-clipboard--with-clipboard writes
                       (herdr-test-m5-s2-clipboard--with-region
                        text #'herdr-ghostel-compat-copy-or-send))))
                (should (equal (herdr-test-m5-s2-clipboard--clipboard-values
                                written)
                               (list text)))
                (with-current-buffer buffer
                  (let ((interprogram-paste-function (lambda () text)))
                    (call-interactively
                     (or (lookup-key ghostel-semi-char-mode-map (kbd "S-<insert>"))
                         #'ghostel-yank)))))
              (let ((recorded (herdr-test-m5-s2-clipboard--sends sends)))
                (should (= 1 (length recorded)))
                (should (eq 'user (caar recorded)))
                (should (equal (concat "\e[200~" text "\e[201~")
                               (cdar recorded)))
                ;; One submission, not three newline-separated sends.
                (should-not (string-match-p "\r" (cdar recorded))))))
        (herdr-ghostel-compat-disable)))))

(ert-deftest herdr-test-m5-s2-clipboard-paste-keys-stay-ghostel-own ()
  "The adapter adds the copy key only and leaves every paste key alone."
  (herdr-test-m5-s2-clipboard--with-stack stack
    (pcase-let ((`(,_bridge ,_engine ,buffer ,_sends) stack))
      (herdr-ghostel-compat-disable)
      (unwind-protect
          (progn
            (should (herdr-ghostel-compat-enable))
            (with-current-buffer buffer
              ;; `Command+C' and `M-w' dispatch through the adapter.
              (dolist (key '("s-c" "M-w"))
                (should (eq (lookup-key ghostel-semi-char-mode-map (kbd key))
                            #'herdr-internal-ghostel-copy-or-send)))
              ;; Paste keeps Ghostel's own bracketed-paste commands.
              (dolist (entry (list (cons "C-y" #'ghostel-yank)
                                   (cons "S-<insert>" #'ghostel-yank)))
                (should (eq (lookup-key ghostel-semi-char-mode-map
                                       (kbd (car entry)))
                            (cdr entry))))
              (should (eq (lookup-key ghostel-semi-char-mode-map
                                      (kbd "<remap> <yank>"))
                          #'ghostel-yank))
              ;; No copy-on-select and no additional clipboard binding.
              (dolist (key '("s-v" "C-y" "M-y" "s-x" "<xterm-paste>"))
                (should-not
                 (eq (lookup-key ghostel-semi-char-mode-map (kbd key))
                     #'herdr-internal-ghostel-copy-or-send)))))
        (herdr-ghostel-compat-disable)))))

(provide 'herdr-m5-s2-clipboard-tests)

;;; herdr-m5-s2-clipboard-tests.el ends here
