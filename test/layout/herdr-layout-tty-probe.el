;;; herdr-layout-tty-probe.el --- Interactive file-notify probe -*- lexical-binding: t; -*-

;;; Commentary:

;; Run by the Layout ERT suite in a separate Emacs with a real PTY.  It writes
;; one file after the directory watch is active, waits for the debounced tree
;; refresh, prints a machine-readable marker and exits by itself.

;;; Code:

(require 'herdr-layout)

(defvar file-tree-watches)

(defun herdr-layout-tty-probe--emit (text)
  "Write TEXT visibly from the interactive probe."
  (send-string-to-terminal (concat "\n" text "\n"))
  (princ text)
  (terpri))

(defun herdr-layout-tty-probe--finish
    (_layout root marker)
  "Print probe evidence after checking ROOT and MARKER."
  (let* ((buffer (herdr-layout-file-tree-buffer))
         (text (and (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (buffer-substring-no-properties
                       (point-min) (point-max)))))
         (marker-present
          (and text (string-match-p (regexp-quote marker) text)))
         (watch-valid
          (and (buffer-live-p buffer)
               (with-current-buffer buffer
                 (and (hash-table-p file-tree-watches)
                      (gethash (file-name-as-directory root)
                               file-tree-watches))))))
    (herdr-layout-tty-probe--emit
     (format
      "TREE tree_refreshed=%s watch_valid=%s tree_contains_marker=%s"
      (if marker-present "true" "false")
      (if watch-valid "true" "false")
      (if marker-present "true" "false")))
    (herdr-layout-tty-probe--emit
     (if (and marker-present watch-valid)
         "FILE-NOTIFY PASS marker=present watch=valid"
       "FILE-NOTIFY FAIL marker=missing-or-watch-invalid"))
    (kill-emacs
     (if (and marker-present watch-valid) 0 1))))

(let* ((root (make-temp-file "herdr-layout-tty-" t))
       (marker (format "notify-%s-%s"
                       (emacs-pid) (float-time)))
       (layout (herdr-layout-create 'layout-tty-probe)))
  (condition-case err
      (progn
        (herdr-layout-show-tree layout root)
        (run-at-time
         0.35 nil
         (lambda ()
           (write-region
            "created\n" nil
            (expand-file-name marker root))))
        (run-at-time
         1.8 nil
         (lambda ()
           (unwind-protect
               (herdr-layout-tty-probe--finish
                layout root marker)
             (ignore-errors
               (herdr-layout-close-tree layout))
             (when (file-directory-p root)
               (delete-directory root t)))))
        (run-at-time
         7 nil
         (lambda ()
           (herdr-layout-tty-probe--emit
            "FILE-NOTIFY FAIL timeout")
           (ignore-errors (herdr-layout-close-tree layout))
           (when (file-directory-p root)
             (delete-directory root t))
           (kill-emacs 1))))
    (error
     (herdr-layout-tty-probe--emit
      (format "FILE-NOTIFY FAIL error=%s"
              (error-message-string err)))
     (when (file-directory-p root)
       (delete-directory root t))
     (kill-emacs 1))))

(provide 'herdr-layout-tty-probe)

;;; herdr-layout-tty-probe.el ends here
