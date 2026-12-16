;;; herdr-terminal-engine.el --- Herdr terminal engine boundary -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; This layer owns terminal screen state and the adapter to Ghostel.  The
;; public engine APIs hide Ghostel's constructor and its raw send callback.
;; Tests and future terminal backends can provide a narrow adapter plist.

;;; Code:

(require 'cl-lib)

(define-error 'herdr-terminal-engine-error
  "Herdr terminal-engine error")
(define-error 'herdr-terminal-engine-state-error
  "Invalid Herdr terminal-engine state"
  'herdr-terminal-engine-error)
(define-error 'herdr-terminal-engine-adapter-error
  "Invalid Herdr terminal-engine adapter"
  'herdr-terminal-engine-error)

(defconst herdr-terminal-engine-ghostel-revision
  "5e84f96b8c157d407b4dde0e0d53cefd50af9675"
  "Ghostel source revision accepted by the Herdr terminal engine.")

(defconst herdr-terminal-engine-valid-sources
  '(user automatic)
  "Sources accepted for bytes leaving the terminal engine.")

(defconst herdr-terminal-engine-frame-data 0
  "Herdr Core frame kind for user terminal input.")

(defconst herdr-terminal-engine-frame-automatic-input 6
  "Herdr Core frame kind for terminal-generated automatic input.")

(defvar herdr-terminal-engine-outbound-source 'user
  "Dynamic source attached to bytes leaving the terminal engine.
Ordinary user-input APIs bind this to `user'.  Program output and known
terminal-generated reports bind it to `automatic'.")

(declare-function ghostel-end-terminal "ghostel" ())
(declare-function ghostel-make-terminal
                  "ghostel" (buffer-or-name &rest arguments))
(declare-function ghostel-paste-string "ghostel" (string))
(declare-function ghostel-send-string "ghostel" (string &optional raw))
(declare-function ghostel-set-size "ghostel" (size))
(declare-function ghostel-write-output
                  "ghostel" (bytes &optional no-reply))

(cl-defstruct (herdr-terminal-engine
               (:constructor herdr-terminal-engine--make))
  id
  state
  columns
  rows
  input-callback
  resize-request-callback
  last-resize-request
  received-bytes
  sent-bytes
  buffer-name
  adapter
  backend-data
  staging-root
  owned-buffer)

(defmacro herdr-terminal-engine-with-automatic-source (&rest body)
  "Evaluate BODY with engine outbound bytes marked automatic."
  (declare (indent 0) (debug t))
  `(let ((herdr-terminal-engine-outbound-source 'automatic))
     ,@body))

(defun herdr-terminal-engine-call-automatic (function)
  "Call zero-argument FUNCTION in automatic-source context."
  (unless (functionp function)
    (signal 'herdr-terminal-engine-error
            (list "Automatic source wrapper requires a function" function)))
  (herdr-terminal-engine-with-automatic-source
    (funcall function)))

(defun herdr-terminal-engine-source-kind (source)
  "Return the Herdr Core frame kind for SOURCE."
  (pcase source
    ('user herdr-terminal-engine-frame-data)
    ('automatic herdr-terminal-engine-frame-automatic-input)
    (_
     (signal 'herdr-terminal-engine-error
             (list "Unknown terminal outbound source" source)))))

(defun herdr-terminal-engine--require-alive (engine operation)
  "Require ENGINE alive for OPERATION."
  (unless (herdr-terminal-engine-p engine)
    (signal 'herdr-terminal-engine-error
            (list "Expected a Herdr terminal engine" engine)))
  (unless (eq (herdr-terminal-engine-state engine) 'alive)
    (signal 'herdr-terminal-engine-state-error
            (list operation (herdr-terminal-engine-state engine)))))

(defun herdr-terminal-engine-ghostel-source-root (&optional library)
  "Return the package-vc checkout root for Ghostel LIBRARY.
LIBRARY defaults to the result of locating the `ghostel' feature."
  (let* ((library (or library (locate-library "ghostel")))
         (lisp-directory
          (and library
               (file-name-directory (expand-file-name library))))
         (root
          (and lisp-directory
               (file-name-as-directory
                (expand-file-name ".." lisp-directory)))))
    (and root
         (file-directory-p (expand-file-name ".git" root))
         root)))

(defun herdr-terminal-engine-ghostel-checkout-revision (&optional source-root)
  "Return the Git revision checked out at SOURCE-ROOT.
SOURCE-ROOT defaults to `herdr-terminal-engine-ghostel-source-root'."
  (let* ((root
          (or source-root
              (herdr-terminal-engine-ghostel-source-root)
              (error "Ghostel package-vc checkout was not found")))
         (default-directory root))
    (unless (file-directory-p (expand-file-name ".git" root))
      (error "Ghostel is not a Git checkout: %s" root))
    (string-trim-right
     (with-output-to-string
       (unless (eq 0
                   (process-file "git" nil standard-output nil
                                 "rev-parse" "HEAD"))
         (error "Cannot read Ghostel Git revision: %s" root)))
     "\n")))

(defun herdr-terminal-engine-ghostel-compatibility ()
  "Return whether the loaded Ghostel checkout matches Herdr's revision.
This is a pure query: it does not warn, install, load or exit."
  (let* ((expected herdr-terminal-engine-ghostel-revision)
         (actual
          (condition-case nil
              (herdr-terminal-engine-ghostel-checkout-revision)
            (error nil)))
         (compatible (equal expected actual))
         (message
          (cond
           ((null actual)
            (format "无法读取 Ghostel revision（期望 %s）" expected))
           (compatible
            (format "Ghostel revision %s" expected))
           (t
            (format "Ghostel revision 为 %s，期望 %s"
                    actual expected)))))
    (list :compatible compatible
          :expected expected
          :actual actual
          :message message)))

(cl-defun herdr-terminal-engine-require-dependencies
    (&rest _arguments)
  "Load the Ghostel Lisp API without provisioning or checking it."
  (require 'ghostel)
  (list :library (locate-library "ghostel")))

(defun herdr-terminal-engine--validate-adapter (adapter)
  "Validate and return terminal backend ADAPTER."
  (unless (and (listp adapter)
               (cl-every
                (lambda (key)
                  (functionp (plist-get adapter key)))
                '(:create :feed :send :resize :close)))
    (signal 'herdr-terminal-engine-adapter-error
            (list "Adapter requires create, feed, send, resize and close"
                  adapter)))
  adapter)

(defconst herdr-terminal-engine-staging-prefix
  "herdr-terminal-drop-"
  "Prefix of the per-terminal root that stages dropped files.")

(defconst herdr-terminal-engine-drop-directory-prefix
  "drop-"
  "Prefix of one drop's subdirectory inside the staging root.")

(defun herdr-terminal-engine--create-staging-root ()
  "Create and return a private staging root for dropped files."
  (file-name-as-directory
   (make-temp-file herdr-terminal-engine-staging-prefix t)))

(defun herdr-terminal-engine--ensure-staging-root (engine)
  "Return ENGINE's staging root, creating it again when it disappeared."
  (let ((root (herdr-terminal-engine-staging-root engine)))
    (unless (and root (file-directory-p root))
      (setq root (herdr-terminal-engine--create-staging-root))
      (setf (herdr-terminal-engine-staging-root engine) root))
    root))

(defun herdr-terminal-engine--delete-staging-root (engine)
  "Delete ENGINE's whole staging root, tolerating repeated cleanup."
  (let ((root (herdr-terminal-engine-staging-root engine)))
    (when (and root (file-directory-p root))
      (condition-case nil
          (delete-directory root t)
        (error nil)))
    (setf (herdr-terminal-engine-staging-root engine) nil))
  nil)

(defun herdr-terminal-engine--drop-basename (file)
  "Return FILE's basename for staging, refusing unusable components.
The basename must come from `file-name-nondirectory' so a drag source
cannot inject path components into the staging directory."
  (let ((name (file-name-nondirectory (directory-file-name file))))
    (when (or (zerop (length name))
              (equal name ".")
              (equal name "..")
              (string-match-p "/" name))
      (signal 'herdr-terminal-engine-error
              (list "Dropped file has no usable basename" file)))
    name))

(defun herdr-terminal-engine--unique-drop-name (basename used)
  "Return a staging name for BASENAME that is absent from USED.
USED maps case-folded names to t, so case-insensitive file systems also
keep duplicate names apart.  The extension is preserved."
  (let* ((base (file-name-sans-extension basename))
         (extension (file-name-extension basename))
         (index 1)
         (candidate basename))
    (while (gethash (downcase candidate) used)
      (setq index (1+ index)
            candidate
            (if extension
                (format "%s-%d.%s" base index extension)
              (format "%s-%d" base index))))
    (puthash (downcase candidate) t used)
    candidate))

(defun herdr-terminal-engine--copy-file-binary (source target)
  "Copy SOURCE to TARGET byte-for-byte using binary I/O.
Reading happens immediately so a protected source path is no longer
needed once staging returns."
  (let ((coding-system-for-read 'binary)
        (coding-system-for-write 'binary))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally source)
      (write-region (point-min) (point-max) target nil 'silent))))

(defun herdr-terminal-engine--stage-drop-files (files directory)
  "Copy FILES into DIRECTORY and return their staged paths.
Every failure propagates, leaving the caller to discard DIRECTORY."
  (let ((used (make-hash-table :test #'equal))
        staged)
    (dolist (file files)
      (let* ((source (directory-file-name (expand-file-name file)))
             (basename (herdr-terminal-engine--drop-basename source))
             (target
              (expand-file-name
               (herdr-terminal-engine--unique-drop-name basename used)
               directory)))
        (herdr-terminal-engine--copy-file-binary source target)
        (push target staged)))
    (nreverse staged)))

(defun herdr-terminal-engine-send-files (engine files)
  "Stage dropped FILES for ENGINE and paste their staging paths.
Each file is copied byte-for-byte into a fresh child of ENGINE's
staging root, keeping its original basename and extension.  Only after
every copy succeeds are the shell-quoted staging paths pasted as user
input through `ghostel-paste-string'.  A failure discards the whole
drop directory and pastes nothing.  Return the staged paths in input
order."
  (herdr-terminal-engine--require-alive engine 'send-files)
  (unless (listp files)
    (signal 'herdr-terminal-engine-error
            (list "Dropped files must be a list" files)))
  (dolist (file files)
    (unless (stringp file)
      (signal 'herdr-terminal-engine-error
              (list "Dropped file path must be a string" file))))
  (when files
    (let* ((root (herdr-terminal-engine--ensure-staging-root engine))
           (directory
            (file-name-as-directory
             (make-temp-file
              (expand-file-name
               herdr-terminal-engine-drop-directory-prefix root)
              t)))
           staged
           complete)
      (unwind-protect
          (progn
            (setq staged
                  (herdr-terminal-engine--stage-drop-files files directory))
            (let ((buffer (herdr-terminal-engine-owned-buffer engine)))
              (unless (buffer-live-p buffer)
                (signal 'herdr-terminal-engine-state-error
                        (list 'send-files
                              "Ghostel buffer is no longer live")))
              (let ((herdr-terminal-engine-outbound-source 'user))
                (with-current-buffer buffer
                  (ghostel-paste-string
                   (concat (mapconcat #'shell-quote-argument
                                      staged " ")
                           " ")))))
            (setq complete t)
            staged)
        (unless complete
          (ignore-errors (delete-directory directory t)))))))

(defun herdr-terminal-engine--ghostel-adapter ()
  "Return the production Ghostel adapter."
  (list
   :create
   (lambda (engine)
     (herdr-terminal-engine-require-dependencies)
     (let ((buffer
            (ghostel-make-terminal
             (herdr-terminal-engine-buffer-name engine)
             :size (cons (herdr-terminal-engine-columns engine)
                         (herdr-terminal-engine-rows engine))
             :send
             (lambda (bytes)
               (herdr-terminal-engine--emit
                engine bytes herdr-terminal-engine-outbound-source))
             :resize
             (lambda (size)
               (herdr-terminal-engine-request-resize
                engine (car size) (cdr size)))
             :send-files
             (lambda (files)
               (herdr-terminal-engine-send-files engine files)))))
       (setf (herdr-terminal-engine-owned-buffer engine) buffer)
       (list :buffer buffer)))
   :feed
   (lambda (_engine backend bytes _source)
     (let ((buffer (plist-get backend :buffer)))
       (unless (buffer-live-p buffer)
         (signal 'herdr-terminal-engine-state-error
                 (list 'feed "Ghostel buffer is no longer live")))
       (with-current-buffer buffer
         (ghostel-write-output bytes))))
   :send
   (lambda (_engine backend bytes source)
     (let ((buffer (plist-get backend :buffer)))
       (unless (buffer-live-p buffer)
         (signal 'herdr-terminal-engine-state-error
                 (list 'send "Ghostel buffer is no longer live")))
       (let ((herdr-terminal-engine-outbound-source source))
         (with-current-buffer buffer
           (ghostel-send-string bytes (eq source 'automatic))))))
   :resize
   (lambda (_engine backend columns rows)
     (let ((buffer (plist-get backend :buffer)))
       (unless (buffer-live-p buffer)
         (signal 'herdr-terminal-engine-state-error
                 (list 'resize "Ghostel buffer is no longer live")))
       (with-current-buffer buffer
         (ghostel-set-size (cons columns rows)))))
   :close
   (lambda (engine backend)
     (let ((buffer (plist-get backend :buffer)))
       (when (buffer-live-p buffer)
         (herdr-terminal-engine-with-automatic-source
           (with-current-buffer buffer
             (ghostel-end-terminal)))
         (when (buffer-live-p buffer)
           (kill-buffer buffer)))
       (setf (herdr-terminal-engine-owned-buffer engine) nil)))))

(defun herdr-terminal-engine--emit (engine bytes source)
  "Deliver outbound BYTES from ENGINE with SOURCE.
This is the only bridge from adapter callbacks to the public input port."
  (herdr-terminal-engine--require-alive engine 'emit)
  (unless (stringp bytes)
    (signal 'herdr-terminal-engine-error
            (list "Terminal outbound bytes must be a string" bytes)))
  (unless (memq source herdr-terminal-engine-valid-sources)
    (signal 'herdr-terminal-engine-error
            (list "Invalid terminal outbound source" source)))
  (when-let* ((callback (herdr-terminal-engine-input-callback engine)))
    (funcall callback bytes source))
  bytes)

(cl-defun herdr-terminal-engine-create
    (&key id input-callback resize-request-callback
          (columns 80) (rows 24) buffer-name adapter)
  "Create an alive terminal engine named ID.

INPUT-CALLBACK receives (BYTES SOURCE), where SOURCE is `user' or
`automatic'.  RESIZE-REQUEST-CALLBACK receives (ENGINE COLUMNS ROWS)
for a window size requested by the backend.  ADAPTER is an optional
narrow backend plist.  Without it, the engine uses the loaded Ghostel
API.  COLUMNS and ROWS default to 80 by 24."
  (unless (or (null input-callback) (functionp input-callback))
    (signal 'herdr-terminal-engine-error
            (list "Input callback must be a function or nil"
                  input-callback)))
  (unless (or (null resize-request-callback)
              (functionp resize-request-callback))
    (signal 'herdr-terminal-engine-error
            (list "Resize request callback must be a function or nil"
                  resize-request-callback)))
  (unless (and (integerp columns) (> columns 0)
               (integerp rows) (> rows 0))
    (signal 'herdr-terminal-engine-error
            (list "Terminal dimensions must be positive integers"
                  columns rows)))
  (let* ((id (or id (gensym "herdr-terminal-engine-")))
         (adapter
          (herdr-terminal-engine--validate-adapter
           (or adapter (herdr-terminal-engine--ghostel-adapter))))
         staging-root
         engine
         backend)
    (condition-case err
        (progn
          (setq staging-root
                (herdr-terminal-engine--create-staging-root)
                engine
                (herdr-terminal-engine--make
                 :id id
                 :state 'alive
                 :columns columns
                 :rows rows
                 :input-callback input-callback
                 :resize-request-callback resize-request-callback
                 :last-resize-request nil
                 :received-bytes 0
                 :sent-bytes 0
                 :buffer-name
                 (or buffer-name (format " *Herdr terminal %s*" id))
                 :staging-root staging-root
                 :adapter adapter)
                backend
                (funcall (plist-get adapter :create) engine))
          (setf (herdr-terminal-engine-backend-data engine) backend)
          engine)
      (error
       (when engine
         (setf (herdr-terminal-engine-state engine) 'closed
               (herdr-terminal-engine-backend-data engine) nil)
         (herdr-terminal-engine--delete-staging-root engine))
       (when (and (null engine)
                  staging-root
                  (file-directory-p staging-root))
         (ignore-errors (delete-directory staging-root t)))
       (signal (car err) (cdr err))))))

(defun herdr-terminal-engine-feed (engine bytes)
  "Feed program output BYTES to ENGINE.
Parser replies produced synchronously while consuming BYTES use
`automatic' source.  Return the number of consumed bytes."
  (herdr-terminal-engine--require-alive engine 'feed)
  (unless (stringp bytes)
    (signal 'herdr-terminal-engine-error
            (list "Terminal output must be a string" bytes)))
  (let ((backend (herdr-terminal-engine-backend-data engine))
        (bytes (copy-sequence bytes)))
    (herdr-terminal-engine-with-automatic-source
      (funcall (plist-get (herdr-terminal-engine-adapter engine) :feed)
               engine backend bytes 'automatic))
    (cl-incf (herdr-terminal-engine-received-bytes engine) (length bytes))
    (length bytes)))

(defun herdr-terminal-engine-send (engine bytes &optional source)
  "Send BYTES to ENGINE as user or automatic input.
SOURCE defaults to `herdr-terminal-engine-outbound-source' and must be
`user' or `automatic'.  The adapter invokes the engine input callback
synchronously with the same source."
  (herdr-terminal-engine--require-alive engine 'send)
  (unless (stringp bytes)
    (signal 'herdr-terminal-engine-error
            (list "Terminal input must be a string" bytes)))
  (let ((source (or source herdr-terminal-engine-outbound-source)))
    (unless (memq source herdr-terminal-engine-valid-sources)
      (signal 'herdr-terminal-engine-error
              (list "Invalid terminal outbound source" source)))
    (let ((backend (herdr-terminal-engine-backend-data engine))
          (bytes (copy-sequence bytes)))
      (let ((herdr-terminal-engine-outbound-source source))
        (funcall (plist-get (herdr-terminal-engine-adapter engine) :send)
                 engine backend bytes source))
      (cl-incf (herdr-terminal-engine-sent-bytes engine) (length bytes))
      (length bytes))))

(defun herdr-terminal-engine-send-user (engine bytes)
  "Send user input BYTES through ENGINE."
  (herdr-terminal-engine-send engine bytes 'user))

(defun herdr-terminal-engine-send-automatic (engine bytes)
  "Send known terminal-generated BYTES through ENGINE as automatic input."
  (herdr-terminal-engine-send engine bytes 'automatic))

(defun herdr-terminal-engine-request-resize (engine columns &optional rows)
  "Request COLUMNS by ROWS for ENGINE's attached window.
ROWS may be omitted when COLUMNS is a cons of (COLUMNS . ROWS), the
form used by Ghostel's resize callback.

A request matching the applied size or the last accepted request is
suppressed.  The backend adapter's :resize is never called here; only
the engine's resize request callback runs.  Return the requested cons
when the callback ran, or nil when suppressed or when the engine has
no callback.  A closed engine signals
`herdr-terminal-engine-state-error'."
  (herdr-terminal-engine--require-alive engine 'request-resize)
  (when (and (consp columns) (null rows))
    (setq rows (cdr columns)
          columns (car columns)))
  (unless (and (integerp columns) (> columns 0)
               (integerp rows) (> rows 0))
    (signal 'herdr-terminal-engine-error
            (list "Terminal dimensions must be positive integers"
                  columns rows)))
  (let ((size (cons columns rows))
        (applied
         (cons (herdr-terminal-engine-columns engine)
               (herdr-terminal-engine-rows engine)))
        (callback (herdr-terminal-engine-resize-request-callback engine)))
    (unless (or (equal size applied)
                (equal size (herdr-terminal-engine-last-resize-request engine)))
      (when callback
        (let ((previous
               (herdr-terminal-engine-last-resize-request engine)))
          ;; Record before the call so a reentrant callback cannot
          ;; submit the same request twice.
          (setf (herdr-terminal-engine-last-resize-request engine) size)
          (condition-case err
              (progn
                (funcall callback engine columns rows)
                size)
            (error
             (setf (herdr-terminal-engine-last-resize-request engine)
                   previous)
             (signal (car err) (cdr err)))))))))

(defun herdr-terminal-engine-resize (engine columns rows)
  "Resize ENGINE to COLUMNS by ROWS cells."
  (herdr-terminal-engine--require-alive engine 'resize)
  (unless (and (integerp columns) (> columns 0)
               (integerp rows) (> rows 0))
    (signal 'herdr-terminal-engine-error
            (list "Terminal dimensions must be positive integers"
                  columns rows)))
  (funcall (plist-get (herdr-terminal-engine-adapter engine) :resize)
           engine
           (herdr-terminal-engine-backend-data engine)
           columns rows)
  (setf (herdr-terminal-engine-columns engine) columns
        (herdr-terminal-engine-rows engine) rows)
  ;; A Core-applied size different from the pending request lets a later
  ;; identical window callback request again instead of being swallowed.
  (unless (equal (herdr-terminal-engine-last-resize-request engine)
                 (cons columns rows))
    (setf (herdr-terminal-engine-last-resize-request engine) nil))
  (cons columns rows))

(defun herdr-terminal-engine-close (engine)
  "Close ENGINE idempotently and release its terminal-owned UI."
  (unless (herdr-terminal-engine-p engine)
    (signal 'herdr-terminal-engine-error
            (list "Expected a Herdr terminal engine" engine)))
  (if (eq (herdr-terminal-engine-state engine) 'closed)
      'closed
    (setf (herdr-terminal-engine-state engine) 'closing)
    (unwind-protect
        (funcall (plist-get (herdr-terminal-engine-adapter engine) :close)
                 engine
                 (herdr-terminal-engine-backend-data engine))
      (setf (herdr-terminal-engine-state engine) 'closed
            (herdr-terminal-engine-backend-data engine) nil)
      (herdr-terminal-engine--delete-staging-root engine))
    'closed))

(provide 'herdr-terminal-engine)

;;; herdr-terminal-engine.el ends here
