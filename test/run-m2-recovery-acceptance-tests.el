;;; run-m2-recovery-acceptance-tests.el --- Run M2 recovery acceptance -*- lexical-binding: t; -*-

;;; Commentary:

;; Run:
;;   emacs -Q --batch -L src -L test \
;;     -l test/run-m2-recovery-acceptance-tests.el
;;
;; These checks are separate from both `make test' and the frozen 13-case
;; M2-4 harness so additions do not change the historical acceptance count.

;;; Code:

(require 'ert)

(let* ((project-root
        (file-name-directory
         (directory-file-name
          (file-name-directory
           (or load-file-name buffer-file-name)))))
       (source-root (expand-file-name "src" project-root))
       (test-root (expand-file-name "test" project-root)))
  (add-to-list 'load-path source-root)
  (add-to-list 'load-path test-root)
  (require 'herdr-emacs)
  (load (expand-file-name
         "herdr-m2-recovery-acceptance.el" test-root)
        nil 'nomessage))

(ert-run-tests-batch-and-exit
 (or (getenv "HERDR_M2_RECOVERY_ACCEPTANCE_SELECTOR") t))

;;; run-m2-recovery-acceptance-tests.el ends here
