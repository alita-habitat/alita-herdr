;;; run-m2-acceptance-tests.el --- Run independent M2 acceptance tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Run:
;;   emacs -Q --batch -L src -L test -L test/fixtures \
;;     -l test/run-m2-acceptance-tests.el
;;
;; This runner is deliberately separate from `make test'.  Failed acceptance
;; checks must remain visible instead of being mistaken for a passing product
;; regression suite.

;;; Code:

(require 'ert)

(let* ((project-root
        (file-name-directory
         (directory-file-name
          (file-name-directory
           (or load-file-name buffer-file-name)))))
       (source-root (expand-file-name "src" project-root))
       (test-root (expand-file-name "test" project-root))
       (fixtures-root (expand-file-name "fixtures" test-root)))
  (add-to-list 'load-path source-root)
  (add-to-list 'load-path test-root)
  (add-to-list 'load-path fixtures-root)
  (require 'herdr-emacs)
  (require 'herdr-test-helper)
  (load (expand-file-name
         "herdr-m2-acceptance.el" test-root)
        nil 'nomessage))

(ert-run-tests-batch-and-exit
 (or (getenv "HERDR_M2_ACCEPTANCE_SELECTOR") t))

;;; run-m2-acceptance-tests.el ends here
