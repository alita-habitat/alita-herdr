;;; herdr-packaging-pin-tests.el --- M6 packaging pin tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Static packaging assertions.  These tests only read file contents; they
;; start no Core, touch no network and install nothing.  They pin the single
;; source of the Ghostel revision (`early-init.el'), its downstream copies
;; (the test fixture and the terminal engine constant), the frozen values
;; recorded in `docs/安装与升级.md', the native-module directory and policy,
;; the `real-tty' gate and the `herdr-config-source-directory' resolution.

;;; Code:

(require 'ert)
(require 'herdr-terminal-engine)
(require 'herdr-test-helper)

(defvar herdr-config-source-directory)

(defconst herdr-test-packaging--ghostel-url
  "https://github.com/dakra/ghostel"
  "Frozen package-vc URL for Ghostel.")

(defconst herdr-test-packaging--ghostel-lisp-directory
  "lisp"
  "Frozen package-vc `:lisp-dir' for Ghostel.")

(defconst herdr-test-packaging--real-tty-selector
  "^herdr-test-layout-real-frame-suite-runs-in-tty$"
  "Selector for the standalone window suite in the installation document.")

(defun herdr-test-packaging--project-root ()
  "Return the Herdr project root from the loaded package feature."
  (file-name-directory
   (directory-file-name
    (file-name-directory (locate-library "herdr-emacs")))))

(defun herdr-test-packaging--emacs-d ()
  "Return the personal configuration checkout supplied for integration tests."
  (herdr-test--external-path "HERDR_TEST_EMACS_CONFIG"))


(defun herdr-test-packaging--read-project (relative)
  "Return the text of project-relative RELATIVE."
  (herdr-test-packaging--read-file
   (expand-file-name relative (herdr-test-packaging--project-root))))

(defun herdr-test-packaging--read (relative)
  "Return the text of RELATIVE under the sibling emacs.d."
  (herdr-test-packaging--read-file
   (expand-file-name relative (herdr-test-packaging--emacs-d))))

(defun herdr-test-packaging--read-file (path)
  "Return the text of PATH, or fail the current test."
  (unless (file-readable-p path)
    (ert-fail (format "Missing packaging file: %s" path)))
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(defun herdr-test-packaging--make-recipe-text (recipe)
  "Return RECIPE with make's `$$' unescaped to `$'.
Make turns `$$' in a recipe into a literal `$' for the shell."
  (replace-regexp-in-string "\\$\\$" "$" recipe t t))

(defun herdr-test-packaging--hex-revisions (text)
  "Return the distinct 40-hex revision strings in TEXT."
  (let (found)
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward "\\([0-9a-f]\\{40\\}\\)" nil t)
        (push (match-string 1) found)))
    (delete-dups (nreverse found))))

(defun herdr-test-packaging--documentation ()
  "Return the text of the installation document."
  (herdr-test-packaging--read-file
   (herdr-test--external-path "HERDR_TEST_INSTALL_DOC")))

(defun herdr-test-packaging--documented-revision ()
  "Return the frozen Ghostel revision recorded in the documentation."
  (let* ((text (herdr-test-packaging--documentation))
         (revisions (herdr-test-packaging--hex-revisions text)))
    (unless (= 1 (length revisions))
      (ert-fail
       (format "Documentation must record exactly one revision: %S"
               revisions)))
    (car revisions)))

(defun herdr-test-packaging--early-init-ghostel ()
  "Return (URL LISP-DIRECTION REVISION) from early-init.el."
  (let ((text (herdr-test-packaging--read "early-init.el")))
    (unless
        (string-match
         (concat
          "(ghostel[ \t\n]+"
          ":url[ \t\n]+\"\\([^\"]+\\)\"[ \t\n]+"
          ":lisp-dir[ \t\n]+\"\\([^\"]+\\)\"[ \t\n]+"
          ":rev[ \t\n]+\"\\([^\"]+\\)\"")
         text)
      (ert-fail "early-init.el has no complete Ghostel package-vc entry"))
    (list (match-string 1 text)
          (match-string 2 text)
          (match-string 3 text))))

(defun herdr-test-packaging--fixture-revision ()
  "Return the Ghostel revision literal in prepare-ghostel.el."
  (let ((text
         (herdr-test-packaging--read-project
          "test/fixtures/prepare-ghostel.el"))
        revisions)
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while
          (re-search-forward
           "(revision[ \t\n]+\"\\([0-9a-f]\\{40\\}\\)\")" nil t)
        (push (match-string 1) revisions)))
    (unless (= 1 (length revisions))
      (ert-fail
       (format "prepare-ghostel.el must have one revision: %S"
               revisions)))
    (car revisions)))

(ert-deftest herdr-test-packaging-early-init-pins-ghostel ()
  "early-init.el pins the frozen Ghostel url, lisp-dir and revision."
  (let* ((entry (herdr-test-packaging--early-init-ghostel))
         (url (nth 0 entry))
         (lisp-directory (nth 1 entry))
         (revision (nth 2 entry)))
    (should (equal herdr-test-packaging--ghostel-url url))
    (should (equal herdr-test-packaging--ghostel-lisp-directory
                   lisp-directory))
    (should (string-match-p "\\`[0-9a-f]\\{40\\}\\'" revision))
    (should (equal (herdr-test-packaging--fixture-revision) revision))))

(ert-deftest herdr-test-packaging-fixture-matches-early-init ()
  "The test fixture revision equals the early-init.el revision."
  (should (equal (herdr-test-packaging--fixture-revision)
                 (nth 2 (herdr-test-packaging--early-init-ghostel)))))

(ert-deftest herdr-test-packaging-engine-constant-matches-pin ()
  "The runtime compatibility gate uses the same pinned revision."
  (should (boundp 'herdr-terminal-engine-ghostel-revision))
  (should (equal (herdr-test-packaging--fixture-revision)
                 herdr-terminal-engine-ghostel-revision)))

(ert-deftest herdr-test-packaging-native-module-directory-and-policy ()
  "The Ghostel policy keeps the native module out of the package tree."
  (let ((text (herdr-test-packaging--read
               "core/alita-core-ghostel.el")))
    (should
     (string-match-p
      (concat
       "ghostel-module-directory[ \t\n]+"
       "(expand-file-name[ \t\n]+\"native-modules/ghostel/\""
       "[ \t\n]+emacs-cache-directory)")
      text))
    (should (string-match-p
             "ghostel-module-auto-install[ \t\n]+'download"
             text))
    (should (string-match-p
             "\"native-modules/ghostel/\"" text))))

(ert-deftest herdr-test-packaging-makefile-real-tty-target ()
  "The Makefile exposes the real TTY sub-suite through the strict real-tty profile."
  (let* ((text (herdr-test-packaging--read-project "Makefile"))
         (start (string-match "^real-tty:" text)))
    (should start)
    (let* ((end (or (string-match "^[A-Za-z.#]" text (match-end 0))
                    (length text)))
           (recipe (herdr-test-packaging--make-recipe-text
                    (substring text start end))))
      (should (string-match-p "HERDR_TEST_PROFILE=real-tty" recipe))
      (should (string-match-p "HERDR_TEST_REQUIRED_COUNT=2" recipe))
      (should (string-match-p "-L \"$(SRC_ROOT)\"" recipe))
      (should (string-match-p "-l \"$(TEST_ROOT)/run-tests.el\""
                              recipe))))
  (let ((text (herdr-test-packaging--read-project "Makefile")))
    (should (string-match-p "\\.PHONY:.*\\breal-tty\\b" text))))

(ert-deftest herdr-test-packaging-config-source-directory-resolves ()
  "herdr-config-source-directory resolves to this repository's src."
  (let* ((config
          (expand-file-name
           "integrations/herdr/alita-integrations-herdr.el"
           (herdr-test-packaging--emacs-d)))
         (expected
          (expand-file-name "src"
                            (herdr-test-packaging--project-root))))
    (unless (file-readable-p config)
      (ert-fail (format "Missing herdr-config: %s" config)))
    ;; Load the file itself so an earlier isolated test that copied the
    ;; integration elsewhere cannot leave a stale source-directory value.
    (load config nil 'nomessage)
    (should (boundp 'herdr-config-source-directory))
    (should (file-directory-p expected))
    (should (file-directory-p herdr-config-source-directory))
    (should (equal (file-truename expected)
                   (file-truename herdr-config-source-directory)))))

;;; Documentation and code agree on the frozen values

(ert-deftest herdr-test-packaging-docs-match-pinned-revision ()
  "The installation document records the same revision as early-init.el."
  (let* ((revision (nth 2 (herdr-test-packaging--early-init-ghostel)))
         (revisions
          (herdr-test-packaging--hex-revisions
           (herdr-test-packaging--documentation))))
    (should (member revision revisions))
    (should (equal (list revision) revisions))
    (should (equal (herdr-test-packaging--documented-revision)
                   herdr-terminal-engine-ghostel-revision))
    (should (string-match-p
             (regexp-quote
              (concat "HERDR_TEST_SELECTOR='"
                      herdr-test-packaging--real-tty-selector "'"))
             (herdr-test-packaging--documentation)))))

;;; herdr-packaging-pin-tests.el ends here
