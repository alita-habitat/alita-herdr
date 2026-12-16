;;; herdr-m5-s4-edit-navigation-tests.el --- M5-S4 item 6 tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 6 coverage for project navigation from an editing buffer:
;; `[[Markdown links]]' keep using the single existing
;; `alita-herdr-open-file-at-point' resolver, ordinary paths and Layout-rendered
;; tree entries still resolve, and no second wikilink parser is added to
;; the tree or command layer.  Files opened from the tree are ordinary
;; file buffers, so their Markdown mode keeps its own link configuration.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-commands)

(defconst herdr-m5-s4-nav--source-directory
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory containing this test file.")

(defun herdr-m5-s4-nav--source-root ()
  "Return this project's `src/' directory."
  (expand-file-name "../../src"
                    herdr-m5-s4-nav--source-directory))

(defmacro herdr-m5-s4-nav--with-submit (&rest body)
  "Run BODY with submissions captured in SUBMITTED.
Each submission is `(COMMAND ARGUMENTS CORRELATION-ID CONTEXT)'."
  (declare (indent 0) (debug t))
  `(let (submitted)
     (let ((herdr-commands-submit-function
            (lambda (command arguments correlation-id context)
              (push (list command arguments correlation-id context)
                    submitted))))
       ,@body)))

(defun herdr-m5-s4-nav--call-at (needle)
  "Place point inside NEEDLE in the current buffer and submit open-file."
  (goto-char (point-min))
  (search-forward needle)
  (goto-char (1- (point)))
  (alita-herdr-open-file-at-point))

(defun herdr-m5-s4-nav--submission (submitted)
  "Return the single submission in SUBMITTED as a plist."
  (should (= 1 (length submitted)))
  (let ((call (car submitted)))
    (list :command (nth 0 call)
          :arguments (nth 1 call)
          :correlation-id (nth 2 call)
          :context (nth 3 call))))

(ert-deftest herdr-m5-s4-wikilinks-use-the-existing-resolver ()
  "Alias and heading wikilinks resolve through the one existing command.
The tree layer adds no link parser: a file opened from it stays an ordinary
Markdown buffer whose link handling is owned by the existing command."
  (let* ((root (make-temp-file "herdr-m5-s4-links-" t))
         (notes (expand-file-name "notes.md" root))
         (linked (expand-file-name "linked.md" root))
         buffer)
    (with-temp-file notes
      (insert "See [[linked]].\n"
              "And [[linked|Alias]].\n"
              "And [[linked#Heading]].\n"))
    (with-temp-file linked
      (insert "# linked\n"))
    (unwind-protect
        (progn
          (setq buffer (find-file-noselect notes))
          (dolist (needle '("[[linked]]" "[[linked|Alias]]"
                            "[[linked#Heading]]"))
            (herdr-m5-s4-nav--with-submit
              (with-current-buffer buffer
                (herdr-m5-s4-nav--call-at needle))
              (let* ((result (herdr-m5-s4-nav--submission submitted))
                     (arguments (plist-get result :arguments))
                     (context (plist-get result :context)))
                (should (eq (plist-get result :command)
                            'herdr-open-file-at-point))
                (should (file-equal-p (plist-get arguments :path) linked))
                (should (eq (plist-get arguments :kind) 'file))
                (should (eq (plist-get context :source) 'markdown))
                (should (eq (plist-get context :origin) 'wikilink))))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory root t))))

(ert-deftest herdr-m5-s4-path-and-tree-navigation-still-work ()
  "Ordinary paths and Layout-rendered tree rows keep their existing sources."
  (let* ((root (make-temp-file "herdr-m5-s4-paths-" t))
         (file (expand-file-name "notes.md" root))
         (other (expand-file-name "other.md" root))
         file-buffer
         tree-buffer)
    (with-temp-file file
      (insert "Open other.md now.\n"))
    (with-temp-file other
      (insert "# other\n"))
    (unwind-protect
        (progn
          (setq file-buffer (find-file-noselect file))
          (herdr-m5-s4-nav--with-submit
            (with-current-buffer file-buffer
              (herdr-m5-s4-nav--call-at "other.md"))
            (let* ((result (herdr-m5-s4-nav--submission submitted))
                   (arguments (plist-get result :arguments))
                   (context (plist-get result :context)))
              (should (file-equal-p (plist-get arguments :path) other))
              (should (eq (plist-get arguments :kind) 'file))
              (should (eq (plist-get context :source) 'file))
              (should (eq (plist-get context :origin) 'path))))

          (setq tree-buffer (get-buffer-create " *Herdr M5-S4 tree text*"))
          (with-current-buffer tree-buffer
            (setq default-directory root)
            (insert (propertize "notes.md" 'herdr-layout-path file))
            (goto-char (point-min)))
          (herdr-m5-s4-nav--with-submit
            (with-current-buffer tree-buffer
              (goto-char (point-min))
              (alita-herdr-open-file-at-point))
            (let* ((result (herdr-m5-s4-nav--submission submitted))
                   (arguments (plist-get result :arguments))
                   (context (plist-get result :context)))
              (should (file-equal-p (plist-get arguments :path) file))
              (should (eq (plist-get arguments :kind) 'file))
              (should (eq (plist-get context :source) 'tree))
              (should (eq (plist-get context :origin) 'tree)))))
      (dolist (buffer (list file-buffer tree-buffer))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (set-buffer-modified-p nil))
          (kill-buffer buffer)))
      (delete-directory root t))))

(ert-deftest herdr-m5-s4-only-one-wikilink-parser ()
  "No tree or command file adds a second Markdown link parser."
  (let* ((source-root (herdr-m5-s4-nav--source-root))
         (files (directory-files-recursively source-root "\\.el\\'"))
         (parsers nil))
    (dolist (file files)
      (let ((source (with-temp-buffer
                      (insert-file-contents file)
                      (buffer-string))))
        (when (or (string-match-p (regexp-quote "\\\\[\\\\[") source)
                  (string-match-p "markdown-follow" source)
                  (string-match-p "markdown-wiki-link" source)
                  (string-match-p "markdown-convert-wiki-link" source))
          (push (file-relative-name file source-root) parsers))))
    (should (equal '("commands/herdr-commands.el")
                   (sort parsers #'string<)))))

(provide 'herdr-m5-s4-edit-navigation-tests)
;;; herdr-m5-s4-edit-navigation-tests.el ends here
