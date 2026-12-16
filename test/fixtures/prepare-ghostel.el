;;; prepare-ghostel.el --- Prepare pinned Ghostel test dependency -*- lexical-binding: t; -*-

;;; Commentary:

;; Run by `make prepare-ghostel'.  Package-vc installs the exact Ghostel
;; revision into the local test cache.  Ghostel's own ensure flow provisions the
;; branch-local native module without using a Herdr installation API.

;;; Code:

(require 'package)
(require 'package-vc)
(require 'project)
(require 'herdr-terminal-engine)

(let ((fixture-directory (file-name-directory load-file-name)))
  (add-to-list 'load-path fixture-directory))
(require 'herdr-ghostel-test-env)

(defun herdr-test-prepare-ghostel (revision)
  "Validate cached Ghostel REVISION or provision it explicitly."
  (unless (equal revision herdr-terminal-engine-ghostel-revision)
    (error "Ghostel fixture and engine pins differ; update both and run make contract-check"))
  (let ((cache herdr-ghostel-test-cache-directory))
    (cond
     ((file-directory-p cache)
      (unless (equal revision
                     (herdr-terminal-engine-ghostel-checkout-revision
                      herdr-ghostel-test-source-directory))
        (error "Invalid Ghostel checkout in %s" cache))
      ;; A published cache is read-only during checks.
      (let ((process-environment (copy-sequence process-environment)))
        (setenv "HERDR_TEST_OFFLINE" "1")
        (condition-case err
            (herdr-ghostel-test-prepare-environment)
          (error
           (error "Cannot load Ghostel test dependency in %s: %s. Move aside that cache entry and run make prepare-check"
                  cache (error-message-string err))))))
     ((getenv "HERDR_TEST_OFFLINE")
      (error "Ghostel test cache missing at %s; run make prepare-check (requires network)"
             cache))
     (t
      (let* ((parent (file-name-directory cache))
             (staging (progn
                        (make-directory parent t)
                        (make-temp-file (expand-file-name ".prepare-" parent) t)))
             (payload (expand-file-name "dependencies" staging))
             (user-emacs-directory (file-name-as-directory staging))
             (project-list-file (expand-file-name "projects.eld" staging))
             (package-user-dir (expand-file-name "elpa-pinned" payload))
             (package-archives nil)
             (package-quickstart nil)
             (herdr-ghostel-test-source-directory
              (expand-file-name "ghostel" package-user-dir))
             (herdr-ghostel-test-ghostel-lisp-directory
              (expand-file-name "lisp" herdr-ghostel-test-source-directory))
             (herdr-ghostel-test-native-directory
              (expand-file-name "ghostel-native" payload)))
        (unwind-protect
            (progn
              (package-initialize)
              (message "Installing Ghostel package-vc revision %s" revision)
              (package-vc-install
               '(ghostel :url "https://github.com/dakra/ghostel" :lisp-dir "lisp")
               revision)
              (herdr-ghostel-test-prepare-environment)
              (unless (file-directory-p cache)
                (condition-case err
                    (rename-file payload cache)
                  (file-already-exists
                   (unless (file-directory-p cache)
                     (signal (car err) (cdr err)))))))
          (when (file-directory-p staging)
            (delete-directory staging t))))))
    (princ (format "Prepared Ghostel %s\n" cache))))

(let ((revision "5e84f96b8c157d407b4dde0e0d53cefd50af9675"))
  (herdr-test-prepare-ghostel revision))

;;; prepare-ghostel.el ends here
