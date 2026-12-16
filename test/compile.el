;;; compile.el --- Byte-compile all Herdr .el files with warnings as errors -*- lexical-binding: t; -*-

;;; Commentary:

;; Run from `make compile'.  Loading the package and shared test helpers first
;; makes the complete function/variable contract visible to the compiler.
;; Every file result is checked so a failure always fails `make compile'
;; instead of being hidden by the final summary line.

;;; Code:

(require 'cl-lib)

(let* ((project-root
        (file-name-directory
         (directory-file-name
          (file-name-directory (or load-file-name buffer-file-name)))))
       (source-root (expand-file-name "src" project-root))
       (test-root (expand-file-name "test" project-root))
       (files
        (sort
         (append
          (directory-files-recursively source-root "\\.el\\'")
          (directory-files-recursively test-root "\\.el\\'"))
         #'string<))
       (failures nil))
  (add-to-list 'load-path source-root)
  (add-to-list 'load-path test-root)
  (add-to-list 'load-path (expand-file-name "fixtures" test-root))
  (setq byte-compile-error-on-warn t)
  (require 'herdr-emacs)
  (require 'herdr-test-helper)
  (dolist (file files)
    (message "Byte-compiling %s"
             (file-relative-name file project-root))
    ;; The byte compiler reports warnings as errors and can either return nil
    ;; or signal, so both outcomes count as a failed file.
    (condition-case err
        (unless (byte-compile-file file)
          (push file failures))
      (error
       (push file failures)
       (message "Failed: %s: %s"
                (file-relative-name file project-root)
                (error-message-string err)))))
  (if failures
      (progn
        (princ (format "%d of %d Herdr .el files failed with warnings as errors:\n"
                       (length failures) (length files)))
        (dolist (file (nreverse failures))
          (princ (format "  %s\n" (file-relative-name file project-root))))
        (kill-emacs 1))
    (princ (format "Compiled %d Herdr .el files with warnings as errors.\n"
                   (length files)))))

;;; compile.el ends here
