;;; herdr-test-helper.el --- Shared Herdr M1 test helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Helpers stay private to tests and only flatten repeated contract setup.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'herdr-event-fixtures)

(defun herdr-test--skip-environment (category reason)
  "Skip for an explicitly optional environment CATEGORY and give REASON."
  (ert-skip (list category reason)))

(defun herdr-test--require-interactive ()
  "Require the real-frames runner for this test."
  (when noninteractive
    (herdr-test--skip-environment 'tty "Runs in the real TTY suite")))

(defun herdr-test--external-path (variable)
  "Return the explicit path in VARIABLE, or skip this cross-repo test."
  (let ((path (getenv variable)))
    (unless (and path (not (equal path "")))
      (herdr-test--skip-environment
       'cross-repo (format "Set %s to run this cross-repository check" variable)))
    (unless (file-exists-p path)
      (ert-fail (format "%s does not exist: %s" variable path)))
    (expand-file-name path)))

(defun herdr-test--require-file-tree ()
  "Load the explicitly supplied file tree for adapter and UI tests."
  (unless (locate-library "alita-file-tree")
    (herdr-test--skip-environment
     'file-tree "Supply ALITA_FILE_TREE_SRC to run file-tree integration checks"))
  (require 'alita-file-tree)
  (require 'tree-widget))

(defun herdr-test--project-root ()
  "Return this project's absolute root directory."
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name)))))

(defun herdr-test--event (event-id type &optional payload context)
  "Return a test event using EVENT-ID, TYPE, PAYLOAD and CONTEXT."
  (herdr-fixture-event event-id type 'session payload 's1 context))

(defun herdr-test--runtime ()
  "Return an isolated runtime bound to session s1."
  (herdr-runtime-create 'test-runtime 's1))

(defun herdr-test-run-required (selector &optional allowed-environments)
  "Run SELECTOR, permitting skips tagged with ALLOWED-ENVIRONMENTS."
  (let ((tests (ert-select-tests selector t))
        (required (getenv "HERDR_TEST_REQUIRED_COUNT")))
    (unless tests
      (error "FAIL ERT: selector matched zero tests: %S" selector))
    (when (and required (/= (length tests) (string-to-number required)))
      (error "FAIL ERT: required %s tests, selected %d" required (length tests)))
    (let ((stats (ert-run-tests-batch selector))
          (unexpected-skips 0))
      (dolist (test tests)
        (let ((result (ert-test-most-recent-result test)))
          (when (ert-test-skipped-p result)
            (let* ((data (cadr (ert-test-result-with-condition-condition result)))
                   (allowed (and (consp data)
                                 (memq (car data) allowed-environments))))
              ;; A missing file-tree dependency may only skip tests covered
              ;; by the mandatory CI file-tree and real-tty profiles.
              (when (eq (car-safe data) 'file-tree)
                (setq allowed (and allowed (memq 'file-tree (ert-test-tags test)))))
              (unless allowed
                (cl-incf unexpected-skips))
              (message "SKIP %s [%s] %s" (ert-test-name test)
                       (if allowed "expected" "unexpected")
                       (if allowed (cadr data) (prin1-to-string data)))))))
      (when (> unexpected-skips 0)
        (message "FAIL ERT: %d unexpected skips" unexpected-skips))
      (when (= (ert-stats-skipped stats) (length tests))
        (message "FAIL ERT: no tests executed"))
      (kill-emacs
       (if (or (> unexpected-skips 0)
               (= (ert-stats-skipped stats) (length tests))
               (> (ert-stats-completed-unexpected stats) 0))
           1 0)))))

(provide 'herdr-test-helper)

;;; herdr-test-helper.el ends here
