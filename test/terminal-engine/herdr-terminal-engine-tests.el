;;; herdr-terminal-engine-tests.el --- Engine tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise engine lifecycle, source-tagging and the fixed real Ghostel path.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-terminal-engine)
(require 'herdr-ghostel-test-env)

(declare-function ghostel--focus-change "ghostel" (&rest arguments))
(declare-function ghostel-sync-theme "ghostel" ())
(declare-function ghostel-theme-colors "ghostel" ())

(defun herdr-test-engine-adapter (events)
  "Return a fake engine adapter recording operations in EVENTS.
The fake terminal answers a DA1 query to exercise the outbound callback."
  (list
   :create
   (lambda (_engine)
     (push 'create events)
     (list :buffer nil))
   :feed
   (lambda (engine _backend bytes source)
     (push (list :feed bytes source) events)
     (when (equal bytes (unibyte-string #x1b ?\[ ?c))
       (herdr-terminal-engine--emit engine "\e[?62;22c" 'automatic)))
   :send
   (lambda (engine _backend bytes source)
     (push (list :send bytes source) events)
     (herdr-terminal-engine--emit engine bytes source))
   :resize
   (lambda (_engine _backend columns rows)
     (push (list :resize columns rows) events))
   :close
   (lambda (_engine _backend)
     (push 'close events))))

(defvar herdr-test-engine--make-arguments nil
  "Arguments a stubbed `ghostel-make-terminal' received.")
(defvar herdr-test-engine--pasted nil
  "Strings a stubbed `ghostel-paste-string' received.")
(defvar herdr-test-engine--buffer nil
  "Buffer returned by a stubbed `ghostel-make-terminal'.")

(defmacro herdr-test-engine--with-stubbed-ghostel (engine-var &rest body)
  "Bind ENGINE-VAR to an engine whose Ghostel API is stubbed.
The stub records constructor arguments in `herdr-test-engine--make-arguments'
and pastes in `herdr-test-engine--pasted'."
  (declare (indent 1) (debug t))
  `(let* ((herdr-test-engine--make-arguments nil)
          (herdr-test-engine--pasted nil)
          (herdr-test-engine--buffer
           (generate-new-buffer " *herdr-drop-stub*"))
          (,engine-var nil))
     (cl-letf
         (((symbol-function 'herdr-terminal-engine-require-dependencies)
           (lambda (&rest _arguments) nil))
          ((symbol-function 'ghostel-make-terminal)
           (lambda (_buffer-or-name &rest arguments)
             (setq herdr-test-engine--make-arguments arguments)
             herdr-test-engine--buffer))
          ((symbol-function 'ghostel-paste-string)
           (lambda (string)
             (push string herdr-test-engine--pasted)))
          ((symbol-function 'ghostel-end-terminal) #'ignore))
       (unwind-protect
           (progn
             (setq ,engine-var
                   (herdr-terminal-engine-create
                    :id 'drop-staging
                    :input-callback #'ignore))
             ,@body)
         (when (and ,engine-var
                    (eq (herdr-terminal-engine-state ,engine-var) 'alive))
           (herdr-terminal-engine-close ,engine-var))
         (when (buffer-live-p herdr-test-engine--buffer)
           (kill-buffer herdr-test-engine--buffer))))))

(defun herdr-test-engine--write-bytes (file bytes)
  "Write BYTES to FILE without any text conversion."
  (let ((coding-system-for-write 'binary))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert bytes)
      (write-region (point-min) (point-max) file nil 'silent))))

(defun herdr-test-engine--read-bytes (file)
  "Return FILE's bytes without any text conversion."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun herdr-test-engine--staged-files (root)
  "Return every regular file under ROOT in stable order."
  (sort
   (cl-remove-if-not #'file-regular-p
                     (directory-files-recursively root ""))
   #'string<))

(defun herdr-test-engine--drop-directories (root)
  "Return ROOT's one-drop subdirectories in stable order."
  (sort
   (cl-remove-if-not
    (lambda (file)
      (and (file-directory-p file)
           (string-prefix-p
            herdr-terminal-engine-drop-directory-prefix
            (file-name-nondirectory file))))
    (directory-files root t))
   #'string<))

(defun herdr-test-engine--staging-roots ()
  "Return existing staging roots in `temporary-file-directory'."
  (cl-remove-if-not
   (lambda (file)
     (and (file-directory-p file)
          (string-prefix-p herdr-terminal-engine-staging-prefix
                           (file-name-nondirectory file))))
   (directory-files temporary-file-directory t)))

(defun herdr-test-engine--file-by-basename (files basename)
  "Return the file in FILES whose basename is BASENAME."
  (cl-find basename files
           :key #'file-name-nondirectory :test #'equal))

(ert-deftest herdr-test-terminal-engine-lifecycle-and-sources ()
  "Engine feeds, sends and resizes until closed."
  (let* ((events nil)
         (outbound nil)
         (engine
          (herdr-terminal-engine-create
           :id 'engine-1
           :input-callback
           (lambda (bytes source)
             (push (cons source bytes) outbound))
           :adapter (herdr-test-engine-adapter events))))
    (should (= (herdr-terminal-engine-feed engine "hello") 5))
    (should (= (herdr-terminal-engine-send-user engine "x") 1))
    (should (= (herdr-terminal-engine-send-automatic
                engine "\e[?62;22c")
               9))
    (should (= (herdr-terminal-engine-feed
                engine (unibyte-string #x1b ?\[ ?c))
               3))
    (should (equal (reverse outbound)
                   '((user . "x")
                     (automatic . "\e[?62;22c")
                     (automatic . "\e[?62;22c"))))
    (should (equal (herdr-terminal-engine-resize engine 100 30)
                   '(100 . 30)))
    (should (= (herdr-terminal-engine-received-bytes engine) 8))
    (should (= (herdr-terminal-engine-sent-bytes engine) 10))
    (should (eq (herdr-terminal-engine-close engine) 'closed))
    (should (eq (herdr-terminal-engine-close engine) 'closed))
    (should-error (herdr-terminal-engine-feed engine "late")
                  :type 'herdr-terminal-engine-state-error)
    (should-error (herdr-terminal-engine-resize engine 0 24)
                  :type 'herdr-terminal-engine-state-error)))

(ert-deftest herdr-test-terminal-engine-window-resize-requests-dedupe ()
  "Window requests bypass adapter resize and Core application stays passive."
  (let* ((events nil)
         (requests nil)
         (engine
          (herdr-terminal-engine-create
           :id 'window-resize
           :input-callback #'ignore
           :resize-request-callback
           (lambda (_engine columns rows)
             (push (cons columns rows) requests))
           :adapter
           (list
            :create
            (lambda (_engine)
              (push 'create events)
              '(:buffer nil))
            :feed (lambda (&rest _arguments) nil)
            :send (lambda (&rest _arguments) nil)
            :resize
            (lambda (_engine _backend columns rows)
              (push (list :resize columns rows) events))
            :close (lambda (&rest _arguments) nil)))))
    (unwind-protect
        (progn
          (should (equal (herdr-terminal-engine-request-resize engine 100 30)
                         '(100 . 30)))
          (should-not (herdr-terminal-engine-request-resize engine '(100 . 30)))
          (should (equal requests '((100 . 30))))
          (should-not
           (cl-find-if (lambda (event)
                         (and (listp event) (eq (car event) :resize)))
                       events))
          (should (= (herdr-terminal-engine-columns engine) 80))
          (should (= (herdr-terminal-engine-rows engine) 24))
          (should (equal (herdr-terminal-engine-resize engine 100 30)
                         '(100 . 30)))
          (should (member '(:resize 100 30) events))
          (should-not (herdr-terminal-engine-request-resize engine 100 30))
          (should (equal requests '((100 . 30))))
          (should (equal (herdr-terminal-engine-request-resize engine 101 29)
                         '(101 . 29)))
          (should (equal (reverse requests)
                         '((100 . 30) (101 . 29))))
          (should (= (herdr-terminal-engine-columns engine) 100))
          (should-error (herdr-terminal-engine-request-resize engine 0 24)
                        :type 'herdr-terminal-engine-error)
          (herdr-terminal-engine-close engine)
          (should-error (herdr-terminal-engine-request-resize engine 102 30)
                        :type 'herdr-terminal-engine-state-error))
      (when (eq (herdr-terminal-engine-state engine) 'alive)
        (herdr-terminal-engine-close engine)))))

(ert-deftest herdr-test-terminal-engine-ghostel-adapter-provides-resize ()
  "The production Ghostel constructor receives a request-only callback."
  (let* ((buffer (generate-new-buffer " *herdr-ghostel-resize-test*"))
         (make-arguments nil)
         (requests nil)
         engine)
    (cl-letf (((symbol-function 'herdr-terminal-engine-require-dependencies)
               (lambda (&rest _arguments) nil))
              ((symbol-function 'ghostel-make-terminal)
               (lambda (_buffer-or-name &rest arguments)
                 (setq make-arguments arguments)
                 buffer))
              ((symbol-function 'ghostel-end-terminal) #'ignore))
      (unwind-protect
          (progn
            (setq engine
                  (herdr-terminal-engine-create
                   :id 'ghostel-resize
                   :input-callback #'ignore
                   :resize-request-callback
                   (lambda (_engine columns rows)
                     (push (cons columns rows) requests))
                   :columns 40
                   :rows 12))
            (let ((resize (plist-get make-arguments :resize)))
              (should (functionp resize))
              (funcall resize (cons 50 15))
              (funcall resize (cons 50 15))
              (should (equal requests '((50 . 15))))
              (should (= (herdr-terminal-engine-columns engine) 40))
              (should (= (herdr-terminal-engine-rows engine) 12))))
        (when (and engine
                   (eq (herdr-terminal-engine-state engine) 'alive))
          (herdr-terminal-engine-close engine))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest herdr-test-terminal-engine-ghostel-adapter-provides-send-files ()
  "The production Ghostel adapter receives :send-files and owns a root."
  (herdr-test-engine--with-stubbed-ghostel engine
    (should (functionp
             (plist-get herdr-test-engine--make-arguments :send-files)))
    (let ((root (herdr-terminal-engine-staging-root engine)))
      (should (stringp root))
      (should (file-directory-p root))
      (should (string-prefix-p
               herdr-terminal-engine-staging-prefix
               (file-name-nondirectory (directory-file-name root))))
      (should (file-in-directory-p root temporary-file-directory))
      (herdr-terminal-engine-close engine)
      (should-not (file-directory-p root))
      (should-not (herdr-terminal-engine-staging-root engine)))))

(ert-deftest herdr-test-terminal-engine-failed-create-leaks-no-staging-root ()
  "Invalid adapters and backend create failures remove their staging root."
  (let ((before (herdr-test-engine--staging-roots)))
    (should-error
     (herdr-terminal-engine-create
      :id 'invalid-adapter
      :input-callback #'ignore
      :adapter '(:create ignore))
     :type 'herdr-terminal-engine-adapter-error)
    (should (equal (herdr-test-engine--staging-roots) before))
    (should-error
     (herdr-terminal-engine-create
      :id 'create-failure
      :input-callback #'ignore
      :adapter
      (list
       :create (lambda (_engine) (error "backend create failed"))
       :feed (lambda (&rest _arguments) nil)
       :send (lambda (&rest _arguments) nil)
       :resize (lambda (&rest _arguments) nil)
       :close (lambda (&rest _arguments) nil)))
     :type 'error)
    (should (equal (herdr-test-engine--staging-roots) before))))

(ert-deftest herdr-test-terminal-engine-drop-staging-preserves-files ()
  "Dropped files keep basename, extension and exact binary content."
  (herdr-test-engine--with-stubbed-ghostel engine
    (let* ((source-directory (make-temp-file "herdr-drop-source-" t))
           (text-bytes
            (encode-coding-string "line one\n第二行\n" 'utf-8))
           (binary-bytes (apply #'unibyte-string (number-sequence 0 255)))
           (text-source
            (expand-file-name "notes 笔记.txt" source-directory))
           (binary-source
            (expand-file-name "screen shot.png" source-directory))
           (send-files
            (plist-get herdr-test-engine--make-arguments :send-files))
           (root (herdr-terminal-engine-staging-root engine))
           staged pasted)
      (unwind-protect
          (progn
            (herdr-test-engine--write-bytes text-source text-bytes)
            (herdr-test-engine--write-bytes binary-source binary-bytes)
            (setq staged (funcall send-files
                                  (list text-source binary-source)))
            (should (= (length staged) 2))
            (should (equal (mapcar #'file-name-nondirectory staged)
                           '("notes 笔记.txt" "screen shot.png")))
            (should (= (length herdr-test-engine--pasted) 1))
            (setq pasted (car herdr-test-engine--pasted))
            (should (= (length (herdr-test-engine--drop-directories root))
                       1))
            (should (= (length (herdr-test-engine--staged-files root)) 2))
            (dolist (path staged)
              (should (string-prefix-p root path))
              (should (file-exists-p path))
              (should (string-match-p
                       (regexp-quote (shell-quote-argument path))
                       pasted)))
            (should-not (string-match-p
                         (regexp-quote source-directory) pasted))
            (should (equal (herdr-test-engine--read-bytes
                            (herdr-test-engine--file-by-basename
                             staged "notes 笔记.txt"))
                           text-bytes))
            (should (equal (herdr-test-engine--read-bytes
                            (herdr-test-engine--file-by-basename
                             staged "screen shot.png"))
                           binary-bytes))
            (should (= (length
                        (herdr-test-engine--read-bytes
                         (herdr-test-engine--file-by-basename
                          staged "screen shot.png")))
                       256)))
        (delete-directory source-directory t)))))

(ert-deftest herdr-test-terminal-engine-drop-staging-dedupes-basenames ()
  "Two dropped files with one basename never overwrite each other."
  (herdr-test-engine--with-stubbed-ghostel engine
    (let* ((source-directory (make-temp-file "herdr-drop-dup-" t))
           (first-directory (expand-file-name "first" source-directory))
           (second-directory (expand-file-name "second" source-directory))
           (first-source (expand-file-name "dup.png" first-directory))
           (second-source (expand-file-name "dup.png" second-directory))
           (send-files
            (plist-get herdr-test-engine--make-arguments :send-files))
           (root (herdr-terminal-engine-staging-root engine))
           staged)
      (unwind-protect
          (progn
            (make-directory first-directory)
            (make-directory second-directory)
            (herdr-test-engine--write-bytes first-source "first")
            (herdr-test-engine--write-bytes second-source "second")
            (setq staged (funcall send-files
                                  (list first-source second-source)))
            (should (= (length staged) 2))
            (should (equal
                     (sort (mapcar #'file-name-nondirectory staged) #'string<)
                     '("dup-2.png" "dup.png")))
            (should (= (length (herdr-test-engine--staged-files root)) 2))
            (should (equal (herdr-test-engine--read-bytes
                            (herdr-test-engine--file-by-basename
                             staged "dup.png"))
                           "first"))
            (should (equal (herdr-test-engine--read-bytes
                            (herdr-test-engine--file-by-basename
                             staged "dup-2.png"))
                           "second"))
            (should (= (length herdr-test-engine--pasted) 1)))
        (delete-directory source-directory t)))))

(ert-deftest herdr-test-terminal-engine-drop-staging-is-all-or-none ()
  "A failed drop pastes nothing and removes only its own directory."
  (herdr-test-engine--with-stubbed-ghostel engine
    (let* ((source-directory (make-temp-file "herdr-drop-fail-" t))
           (good-source (expand-file-name "good.txt" source-directory))
           (missing-source
            (expand-file-name "missing.txt" source-directory))
           (good-bytes (encode-coding-string "keep me\n" 'utf-8))
           (send-files
            (plist-get herdr-test-engine--make-arguments :send-files))
           (root (herdr-terminal-engine-staging-root engine))
           good-staged drop-directories)
      (unwind-protect
          (progn
            (herdr-test-engine--write-bytes good-source good-bytes)
            (should-error (funcall send-files
                                   (list good-source missing-source))
                          :type 'file-error)
            (should-not herdr-test-engine--pasted)
            (should (file-directory-p root))
            (should-not (herdr-test-engine--drop-directories root))
            (setq good-staged (funcall send-files (list good-source)))
            (should (= (length herdr-test-engine--pasted) 1))
            (setq drop-directories
                  (herdr-test-engine--drop-directories root))
            (should (= (length drop-directories) 1))
            (should-error (funcall send-files
                                   (list good-source missing-source))
                          :type 'file-error)
            (should (= (length herdr-test-engine--pasted) 1))
            (should (equal (herdr-test-engine--drop-directories root)
                           drop-directories))
            (should (file-exists-p (car good-staged)))
            (should (equal (herdr-test-engine--read-bytes
                            (car good-staged))
                           good-bytes)))
        (delete-directory source-directory t)))))

(ert-deftest herdr-test-terminal-engine-close-removes-staging-root ()
  "Closing an engine removes its whole staging root exactly once."
  (herdr-test-engine--with-stubbed-ghostel engine
    (let* ((source-directory (make-temp-file "herdr-drop-close-" t))
           (source (expand-file-name "shot.png" source-directory))
           (send-files
            (plist-get herdr-test-engine--make-arguments :send-files))
           (root (herdr-terminal-engine-staging-root engine))
           staged)
      (unwind-protect
          (progn
            (herdr-test-engine--write-bytes source "bytes")
            (setq staged (funcall send-files (list source)))
            (should (file-exists-p (car staged)))
            (should (file-directory-p root))
            (herdr-terminal-engine-close engine)
            (should-not (file-directory-p root))
            (should-error (herdr-terminal-engine-send-files
                           engine (list source))
                          :type 'herdr-terminal-engine-state-error))
        (delete-directory source-directory t)))))

(ert-deftest herdr-test-terminal-engine-real-ghostel-drop-staging ()
  "Real Ghostel SEND-FILES stages a readable path and pastes it as user."
  (skip-unless
   (file-directory-p herdr-ghostel-test-ghostel-lisp-directory))
  (herdr-ghostel-test-prepare-environment)
  (let* ((source-directory (make-temp-file "herdr-real-drop-" t))
         (source (expand-file-name "real shot.bin" source-directory))
         (bytes (apply #'unibyte-string (number-sequence 0 255)))
         (outbound nil)
         root staged engine)
    (unwind-protect
        (progn
          (herdr-test-engine--write-bytes source bytes)
          (setq engine
                (herdr-terminal-engine-create
                 :id 'real-ghostel-drop
                 :input-callback
                 (lambda (output source)
                   (push (cons source output) outbound))
                 :columns 40
                 :rows 12))
          (setq root (herdr-terminal-engine-staging-root engine))
          (let* ((buffer (herdr-terminal-engine-owned-buffer engine))
                 (send-files
                  (buffer-local-value 'ghostel--send-files-function buffer)))
            (should (buffer-live-p buffer))
            (should (functionp send-files))
            (funcall send-files (list source)))
          (should (= (length (herdr-test-engine--staged-files root)) 1))
          (setq staged (car (herdr-test-engine--staged-files root)))
          (should (file-exists-p staged))
          (should (equal (herdr-test-engine--read-bytes staged) bytes))
          (should (cl-find-if
                   (lambda (entry)
                     (and (eq (car entry) 'user)
                          (string-match-p
                           (regexp-quote (shell-quote-argument staged))
                           (cdr entry))
                          (not (string-match-p
                                (regexp-quote source)
                                (cdr entry)))))
                   outbound)))
      (when (and engine
                 (eq (herdr-terminal-engine-state engine) 'alive))
        (herdr-terminal-engine-close engine))
      (when (and root (file-directory-p root))
        (delete-directory root t))
      (delete-directory source-directory t))))

(ert-deftest herdr-test-terminal-engine-real-ghostel-resize-request ()
  "Real Ghostel resize callbacks request without bypassing Core apply."
  (skip-unless
   (file-directory-p herdr-ghostel-test-ghostel-lisp-directory))
  (herdr-ghostel-test-prepare-environment)
  (let* ((requests nil)
         (engine
          (herdr-terminal-engine-create
           :id 'real-ghostel-resize
           :input-callback #'ignore
           :resize-request-callback
           (lambda (_engine columns rows)
             (push (cons columns rows) requests))
           :columns 40
           :rows 12)))
    (unwind-protect
        (let* ((buffer (herdr-terminal-engine-owned-buffer engine))
               (resize (buffer-local-value 'ghostel--resize-function
                                           buffer)))
          (should (buffer-live-p buffer))
          (should (functionp resize))
          (funcall resize (cons 50 15))
          (funcall resize (cons 50 15))
          (should (equal requests '((50 . 15))))
          (should (equal (herdr-terminal-engine-resize engine 50 15)
                         '(50 . 15)))
          (funcall resize (cons 50 15))
          (should (equal requests '((50 . 15)))))
      (when (eq (herdr-terminal-engine-state engine) 'alive)
        (herdr-terminal-engine-close engine)))))

(ert-deftest herdr-test-terminal-engine-automatic-context-does-not-leak ()
  "Automatic context applies only for the dynamic call."
  (let* ((outbound nil)
         (engine
          (herdr-terminal-engine-create
           :input-callback
           (lambda (bytes source) (push (cons source bytes) outbound))
           :adapter (herdr-test-engine-adapter nil))))
    (unwind-protect
        (progn
          (herdr-terminal-engine-call-automatic
           (lambda ()
             (herdr-terminal-engine-send engine "reply")))
          (herdr-terminal-engine-send-user engine "typed")
          (should (equal (reverse outbound)
                         '((automatic . "reply")
                           (user . "typed"))))
          (should (eq herdr-terminal-engine-outbound-source 'user)))
      (herdr-terminal-engine-close engine))))

(ert-deftest herdr-test-terminal-engine-source-kinds-are-explicit ()
  "Source mapping never inspects bytes."
  (should (= (herdr-terminal-engine-source-kind 'user) 0))
  (should (= (herdr-terminal-engine-source-kind 'automatic) 6))
  (should-error (herdr-terminal-engine-source-kind 'unknown)
                :type 'herdr-terminal-engine-error))

(ert-deftest herdr-test-terminal-engine-ghostel-compatibility-matching ()
  "The pure compatibility query reports a matching checkout."
  (let ((expected herdr-terminal-engine-ghostel-revision)
        result)
    (cl-letf (((symbol-function
                'herdr-terminal-engine-ghostel-checkout-revision)
               (lambda (&optional _source-root) expected))
              ((symbol-function 'display-warning)
               (lambda (&rest _arguments)
                 (ert-fail "Compatibility query displayed a warning"))))
      (setq result (herdr-terminal-engine-ghostel-compatibility)))
    (should (eq (plist-get result :compatible) t))
    (should (equal (plist-get result :expected) expected))
    (should (equal (plist-get result :actual) expected))
    (should (stringp (plist-get result :message)))))

(ert-deftest herdr-test-terminal-engine-ghostel-compatibility-mismatch ()
  "The pure compatibility query reports a different checkout."
  (let ((actual "0123456789abcdef0123456789abcdef01234567")
        result)
    (cl-letf (((symbol-function
                'herdr-terminal-engine-ghostel-checkout-revision)
               (lambda (&optional _source-root) actual)))
      (setq result (herdr-terminal-engine-ghostel-compatibility)))
    (should-not (plist-get result :compatible))
    (should (equal (plist-get result :actual) actual))
    (should (string-match-p actual (plist-get result :message)))))

(ert-deftest herdr-test-terminal-engine-ghostel-compatibility-unreadable ()
  "The pure compatibility query treats an unreadable revision as incompatible."
  (let (result)
    (cl-letf (((symbol-function
                'herdr-terminal-engine-ghostel-checkout-revision)
               (lambda (&optional _source-root)
                 (error "No checkout")))
              ((symbol-function 'display-warning)
               (lambda (&rest _arguments)
                 (ert-fail "Compatibility query displayed a warning"))))
      (setq result (herdr-terminal-engine-ghostel-compatibility)))
    (should-not (plist-get result :compatible))
    (should-not (plist-get result :actual))
    (should (stringp (plist-get result :message)))))

(ert-deftest herdr-test-terminal-engine-ghostel-compatibility-real-checkout ()
  "The compatibility query reads the branch-local package-vc checkout."
  (herdr-ghostel-test-add-load-path)
  (require 'ghostel)
  (let ((result (herdr-terminal-engine-ghostel-compatibility)))
    (should (eq (plist-get result :compatible) t))
    (should (equal (plist-get result :actual)
                   herdr-terminal-engine-ghostel-revision))))

(ert-deftest herdr-test-terminal-engine-require-dependencies-performs-no-checks ()
  "Dependency loading does not perform the compatibility query."
  (herdr-ghostel-test-add-load-path)
  (let ((compatibility-calls 0))
    (cl-letf (((symbol-function
                'herdr-terminal-engine-ghostel-compatibility)
               (lambda ()
                 (cl-incf compatibility-calls)
                 (ert-fail "Dependency loading checked compatibility"))))
      (should (plist-get
               (herdr-terminal-engine-require-dependencies)
               :library)))
    (should (= compatibility-calls 0))))

(ert-deftest herdr-test-terminal-engine-real-ghostel-data-plane ()
  "Run the data plane through the fixed Ghostel source and native module."
  (let* ((dependencies (herdr-ghostel-test-prepare-environment))
         (outbound nil)
         (engine nil))
    (unwind-protect
        (progn
          (should (equal (plist-get dependencies :library)
                         (locate-library "ghostel")))
          (setq engine
                (herdr-terminal-engine-create
                 :id 'real-ghostel
                 :input-callback
                 (lambda (bytes source)
                   (push (list :bytes bytes :source source) outbound))
                 :columns 40
                 :rows 12))
          (should (buffer-live-p
                   (herdr-terminal-engine-owned-buffer engine)))
          (should (equal (herdr-terminal-engine-resize engine 44 14)
                         '(44 . 14)))
          (herdr-terminal-engine-send-user engine "x")
          (should (equal (pop outbound) '(:bytes "x" :source user)))

          (herdr-terminal-engine-feed
           engine (unibyte-string #x1b ?\[ ?c))
          (let ((reply (pop outbound)))
            (should (equal (plist-get reply :bytes) "\e[?62;22c"))
            (should (eq (plist-get reply :source) 'automatic))
            (should-not
             (multibyte-string-p (plist-get reply :bytes))))

          ;; The same bytes through the user API remain user input.
          (herdr-terminal-engine-send-user engine "\e[?62;22c")
          (should (equal (pop outbound)
                         '(:bytes "\e[?62;22c" :source user)))

          (require 'herdr-ghostel-compat)
          (should (herdr-ghostel-compat-enable))

          ;; Mode 2031 reports through the advised palette path.
          (herdr-terminal-engine-feed
           engine (unibyte-string #x1b ?\[ ?? ?2 ?0 ?3 ?1 ?h))
          (setq outbound nil)
          (cl-letf (((symbol-function 'ghostel-theme-colors)
                     (lambda ()
                       '((foreground . "#000000")
                         (background . "#ffffff")
                         (cursor . nil)
                         (scheme . light)
                         (palette . [])))))
            (with-current-buffer
                (herdr-terminal-engine-owned-buffer engine)
              (ghostel-sync-theme)))
          (should (equal (pop outbound)
                         '(:bytes "\e[?997;2n" :source automatic)))

          ;; Mode 1004 focus reports also bypass ghostel-write-output.
          (herdr-terminal-engine-feed
           engine (unibyte-string #x1b ?\[ ?? ?1 ?0 ?0 ?4 ?h))
          (setq outbound nil)
          (with-current-buffer
              (herdr-terminal-engine-owned-buffer engine)
            (with-no-warnings
              (setq ghostel--focus-state t))
            (ghostel--focus-change))
          (should (equal (pop outbound)
                         '(:bytes "\e[O" :source automatic))))
      (when (and engine
                 (eq (herdr-terminal-engine-state engine) 'alive))
        (herdr-terminal-engine-close engine))
      (when (fboundp 'herdr-ghostel-compat-disable)
        (herdr-ghostel-compat-disable)))))

;;; herdr-terminal-engine-tests.el ends here
