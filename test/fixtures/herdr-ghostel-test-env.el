;;; herdr-ghostel-test-env.el --- Branch-local Ghostel test fixture -*- lexical-binding: t; -*-

;;; Commentary:

;; Pinned Ghostel test dependencies are shared across disposable checkouts.
;; Package-vc prepares the source; Ghostel owns native-module provisioning.

;;; Code:

(require 'cl-lib)
(require 'herdr-terminal-engine)

(defvar ghostel-module-directory)
(defvar ghostel-module-auto-install)

(defun herdr-ghostel-test--project-root ()
  "Return the Herdr project root for fixture files."
  (let* ((fixture-directory
          (file-name-directory
           (expand-file-name (or load-file-name buffer-file-name))))
         (test-directory
          (file-name-directory
           (directory-file-name fixture-directory))))
    (file-name-directory
     (directory-file-name test-directory))))

(defconst herdr-ghostel-test-cache-directory
  (expand-file-name
   (format "%s/%s-%s" herdr-terminal-engine-ghostel-revision
           system-configuration emacs-version)
   (or (getenv "HERDR_TEST_CACHE_ROOT")
       "~/.emacs.cache/herdr/check-dependencies/"))
  "Test dependency cache keyed by the Ghostel pin, platform and Emacs version.")

(defvar project-list-file)
(defvar tramp-persistency-file-name)

(defconst herdr-ghostel-test-state-directory
  (file-name-as-directory
   (or (getenv "HERDR_TEST_STATE_DIRECTORY")
       (expand-file-name
        (substring (secure-hash
                    'sha256 (file-truename (herdr-ghostel-test--project-root)))
                   0 16)
        "~/.emacs.cache/herdr/tests/")))
  "Writable state for the current test invocation.")

(defun herdr-ghostel-test-isolate-state ()
  "Keep standalone test runners out of the user's Emacs configuration."
  (let ((dir herdr-ghostel-test-state-directory))
    (make-directory dir t)
    (setq project-list-file (expand-file-name "projects.eld" dir)
          tramp-persistency-file-name (expand-file-name "tramp" dir)
          auto-save-list-file-prefix (expand-file-name "auto-save-list/saves-" dir))
    (when (and (boundp 'native-comp-eln-load-path)
               (fboundp 'startup-redirect-eln-cache))
      (startup-redirect-eln-cache (expand-file-name "eln-cache/" dir)))))

(defconst herdr-ghostel-test-package-directory
  (expand-file-name "elpa-pinned" herdr-ghostel-test-cache-directory)
  "Pinned package-vc installation directory for Ghostel.")

(defconst herdr-ghostel-test-source-directory
  (expand-file-name "ghostel" herdr-ghostel-test-package-directory)
  "Pinned package-vc Ghostel checkout.")

(defconst herdr-ghostel-test-ghostel-lisp-directory
  (expand-file-name "lisp" herdr-ghostel-test-source-directory)
  "Lisp directory of the pinned Ghostel checkout.")

(defconst herdr-ghostel-test-native-directory
  (expand-file-name "ghostel-native" herdr-ghostel-test-cache-directory)
  "Branch-local Ghostel native module directory.")

(defconst herdr-ghostel-test-test-directory
  (file-name-as-directory
   (expand-file-name "test" (herdr-ghostel-test--project-root)))
  "Project test directory that shadows Emacs's built-in `compile'.")

(defun herdr-ghostel-test-add-load-path ()
  "Put the pinned Ghostel Lisp directory first on `load-path'."
  (unless (file-directory-p herdr-ghostel-test-ghostel-lisp-directory)
    (error "Pinned Ghostel checkout is missing: %s"
           herdr-ghostel-test-ghostel-lisp-directory))
  (add-to-list 'load-path herdr-ghostel-test-ghostel-lisp-directory))

(defun herdr-ghostel-test-prepare-environment ()
  "Load Ghostel from the pinned checkout with the pinned module.
Let Ghostel's own ensure flow provision the module.  Return the plain
dependency plist without performing Herdr revision or module checks."
  (herdr-ghostel-test-add-load-path)
  ;; `test/compile.el` is a runner, not Emacs's `compile' feature.
  (let ((load-path
         (cl-remove-if
          (lambda (path)
            (equal (file-name-as-directory (expand-file-name path))
                   herdr-ghostel-test-test-directory))
          load-path)))
    (let ((ghostel-module-directory
           herdr-ghostel-test-native-directory)
          (ghostel-module-auto-install
           (unless (getenv "HERDR_TEST_OFFLINE") 'download)))
      (require 'ghostel)
      (ghostel-ensure-module)
      (herdr-terminal-engine-require-dependencies))))

(declare-function ghostel-ensure-module "ghostel-module-install" ())

(provide 'herdr-ghostel-test-env)

;;; herdr-ghostel-test-env.el ends here
