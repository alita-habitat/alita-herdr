;;; herdr-layout-interactive-runner.el --- Real terminal UI ERT runner -*- lexical-binding: t; -*-

;;; Commentary:

;; The parent batch suite launches this file in an interactive `emacs -nw'
;; allocated by `expect'.  Only real-frame cases run here.

;;; Code:

(declare-function herdr-ghostel-test-isolate-state "herdr-ghostel-test-env" ())

(defvar herdr-layout-interactive--tests-file
  (expand-file-name
   "herdr-layout-tests.el"
   (file-name-directory
    (or load-file-name buffer-file-name))))

(require 'herdr-emacs)
(require 'herdr-ghostel-test-env)
(herdr-ghostel-test-isolate-state)

(run-at-time
 0.2 nil
 (lambda ()
   (send-string-to-terminal "\nRUNNER START\n")
   (condition-case err
       (progn
         (load herdr-layout-interactive--tests-file nil 'nomessage)
         (let* ((override (getenv "HERDR_LAYOUT_INTERACTIVE_SELECTOR"))
                (selector (or override '(tag real-frame)))
                (stats (ert-run-tests-batch selector))
                (total (ert-stats-total stats))
                (expected (ert-stats-completed-expected stats))
                (unexpected
                 (ert-stats-completed-unexpected stats))
                (success (and (> total 0)
                              (or override (= total 8))
                              (zerop unexpected)
                              (zerop (ert-stats-skipped stats))))
                (text
                 (format
                  "LAYOUT INTERACTIVE %s tests=%d expected=%d unexpected=%d"
                  (if success "PASS" "FAIL")
                  total expected unexpected)))
           (send-string-to-terminal (concat "\n" text "\n"))
           (princ (concat text "\n"))
           (kill-emacs (if success 0 1))))
     (error
      (send-string-to-terminal
       (format "\nRUNNER ERROR %S\n" err))
      (kill-emacs 1)))))

;;; herdr-layout-interactive-runner.el ends here
