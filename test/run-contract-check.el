;;; run-contract-check.el --- Run Herdr static and contract ERT tests -*- lexical-binding: t; -*-

;;; Commentary:

;; This runner selects the contract-focused tests used by `make
;; contract-check'.

;;; Code:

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
  (require 'herdr-test-helper)
  (load (expand-file-name "contract/herdr-contract-tests.el" test-root)
        nil 'nomessage)
  (load (expand-file-name "config/herdr-packaging-pin-tests.el" test-root)
        nil 'nomessage)
  (load (expand-file-name "runtime/herdr-event-tests.el" test-root)
        nil 'nomessage)
  (load (expand-file-name "runtime/herdr-app-tests.el" test-root)
        nil 'nomessage)
  (load (expand-file-name "runtime/herdr-runtime-tests.el" test-root)
        nil 'nomessage))

(herdr-test-run-required
 '(or herdr-test-packaging-engine-constant-matches-pin
      herdr-test-packaging-makefile-real-tty-target
      "^herdr-contract-\\|^herdr-test-event-\\|^herdr-test-binding-\\|^herdr-test-runtime-\\|^herdr-test-app-"))

;;; run-contract-check.el ends here
