;;; run-tests.el --- Load and run all Herdr M1 ERT tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with Emacs -Q --batch -L src -l test/run-tests.el.

;;; Code:

(declare-function herdr-ghostel-test-isolate-state "herdr-ghostel-test-env" ())

(require 'ert)

(let* ((project-root
        (file-name-directory
         (directory-file-name
          (file-name-directory (or load-file-name buffer-file-name)))))
       (source-root (expand-file-name "src" project-root))
       (test-root (expand-file-name "test" project-root)))
  (add-to-list 'load-path source-root)
  (add-to-list 'load-path test-root)
  (add-to-list 'load-path (expand-file-name "fixtures" test-root))
  (require 'herdr-emacs)
  (require 'herdr-ghostel-test-env)
  (herdr-ghostel-test-isolate-state)
  (require 'herdr-test-helper)
  (dolist (file (directory-files-recursively
                 test-root "herdr-.*-tests\\.el\\'"))
    (load file nil 'nomessage)))

(cond
 ((equal (getenv "HERDR_TEST_PROFILE") "check")
  (let ((real-core
         '(herdr-test-transport-real-isolated-core-status
           herdr-test-app-real-core-ghostel-terminal-e2e
           herdr-test-app-real-core-split-and-collect
           herdr-test-app-real-core-sync-stall
           herdr-test-app-real-core-visible-reattach-keeps-input
           herdr-test-app-real-core-last-terminal-exit-keeps-editor
           herdr-test-app-real-core-last-terminal-exit-shows-blank-buffer
           herdr-test-lifecycle-real-local-config-public-start
           herdr-test-package-vc-delete-and-reinstall)))
    (dolist (name real-core)
      (message "SKIP %s [expected] Use real-core or test-cross-repo" name))
    (herdr-test-run-required
     `(not (member ,@real-core)) '(cross-repo file-tree tty gui))))
 ((equal (getenv "HERDR_TEST_PROFILE") "file-tree")
  (herdr-test-run-required '(and (tag file-tree) (not (or (tag real-tty) (tag real-frame))))))
 ((equal (getenv "HERDR_TEST_PROFILE") "real-tty")
  (herdr-test-run-required '(tag real-tty)))
 ((getenv "HERDR_TEST_STRICT")
  (herdr-test-run-required (getenv "HERDR_TEST_SELECTOR")))
 (t
  (ert-run-tests-batch-and-exit (or (getenv "HERDR_TEST_SELECTOR") t))))

;;; run-tests.el ends here
