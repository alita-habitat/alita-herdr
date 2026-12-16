;;; herdr-package-tests.el --- Package metadata and reinstall acceptance -*- lexical-binding: t; -*-

;;; Commentary:

;; Verify package headers, generated autoloads and a local package-vc
;; install/delete/reinstall cycle followed by a fresh M-x start/stop smoke.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'package)
(require 'loaddefs-gen)
(require 'herdr-test-helper)
(require 'herdr-ghostel-test-env)
(require 'herdr-core-test-env)

(defun herdr-test-package--set-env (environment name value)
  "Return ENVIRONMENT with NAME set to VALUE."
  (cons (concat name "=" value)
        (cl-delete-if
         (lambda (entry)
           (string-prefix-p (concat name "=") entry))
         environment)))

(defun herdr-test-package--run (action repo package-dir)
  "Run package ACTION from local REPO using PACKAGE-DIR."
  (let* ((project-root (herdr-test--project-root))
         (default-directory
          (file-name-as-directory (expand-file-name project-root)))
         (fixture
          (expand-file-name
           "test/fixtures/herdr-package-vc-reinstall.el"
           project-root))
         (emacs
          (expand-file-name invocation-name invocation-directory))
         (environment process-environment)
         (output (generate-new-buffer " *Herdr package acceptance*")))
    (unwind-protect
        (progn
          (setq environment
                (herdr-test-package--set-env
                 environment "HERDR_PACKAGE_REPO" repo))
          (setq environment
                (herdr-test-package--set-env
                 environment "HERDR_PACKAGE_USER_DIR" package-dir))
          (setq environment
                (herdr-test-package--set-env
                 environment "HERDR_PACKAGE_ACTION" action))
          (let ((process-environment environment))
            (unless
                (zerop
                 (call-process
                  emacs nil output nil "-Q" "--batch" "-l" fixture))
              (ert-fail
               (format "Package %s failed:\n%s"
                       action
                       (with-current-buffer output
                         (buffer-string))))))
          (with-current-buffer output
            (goto-char (point-min))
            (should
             (search-forward
              (format "HERDR PACKAGE %s PASS"
                      (upcase action))
              nil t))))
      (kill-buffer output))))

(ert-deftest herdr-test-package-metadata-and-autoloads ()
  "Package headers, entry commands and nested autoload cookies are present."
  (let* ((project-root (herdr-test--project-root))
         (main
          (expand-file-name "src/herdr-emacs.el" project-root))
         (autoload-file
          (make-temp-file "herdr-autoloads-" nil ".el"))
         (source-dirs
          (mapcar
           (lambda (directory)
             (expand-file-name directory
                               (expand-file-name "src" project-root)))
           '("." "runtime" "commands" "layout" "terminal-engine"
             "terminal-bridge" "session" "transport"))))
    (unwind-protect
        (progn
          (with-current-buffer (find-file-noselect main)
            (let ((description (package-buffer-info)))
              (should (eq (package-desc-name description)
                          'herdr-emacs))
              (should (equal (package-desc-version description)
                             '(0 1 0)))))
          (should (commandp 'alita-herdr-start))
          (should (commandp 'alita-herdr-stop))
          (should-not (commandp 'herdr-emacs-start))
          (should-not (commandp 'herdr-emacs-stop))
          (should-not (fboundp 'herdr-emacs-install-dependencies))
          (loaddefs-generate
           source-dirs autoload-file nil nil nil t)
          (let ((text
                 (with-temp-buffer
                   (insert-file-contents autoload-file)
                   (buffer-string))))
            (dolist (symbol (herdr-commands-public-command-symbols))
              (should
               (string-match-p
                (format "(autoload '%s" (regexp-quote
                                       (symbol-name symbol)))
                text)))
            (dolist (symbol '(herdr-internal-layout-mode-enable
                              herdr-internal-side-window-help
                              herdr-emacs-start herdr-emacs-stop))
              (should-not
               (string-match-p
                (format "(autoload '%s" (regexp-quote
                                       (symbol-name symbol)))
                text)))
            (should-not
             (string-match-p
              "herdr-emacs-install-dependencies" text))))
      (when (file-exists-p autoload-file)
        (delete-file autoload-file))
      (when-let* ((buffer (find-buffer-visiting main)))
        (kill-buffer buffer)))))

(ert-deftest herdr-test-package-vc-delete-and-reinstall ()
  "A local package-vc install can be deleted, reinstalled and M-x started.
The smoke phase runs outside personal emacs.d with the branch-local
Ghostel checkout/module and an isolated Core, exercising the full public
lifecycle and Core connection."
  (skip-unless
   (and (executable-find "git")
        (executable-find "hc")
        (file-directory-p herdr-ghostel-test-ghostel-lisp-directory)
        (file-directory-p herdr-ghostel-test-native-directory)))
  (let* ((hc (executable-find "hc"))
         (repo (make-temp-file "herdr-package-repo-" t))
         (package-dir (make-temp-file "herdr-package-user-" t))
         (source
          (expand-file-name "src" (herdr-test--project-root)))
         (target (expand-file-name "src" repo))
         (root (make-temp-file "herdr-package-e2e-" t))
         (session (format "pkg-e2e-%d-%d"
                          (emacs-pid) (random 1000000)))
         (socket (format "/tmp/herdr-package-e2e-%d-%d.sock"
                         (emacs-pid) (random 1000000)))
         (core (herdr-core-test-prepare-environment
                :root root :session session :socket socket))
         (core-environment
          (herdr-core-test-apply-environment
           (plist-get core :variables) process-environment))
         (environment
          (append
           (list
            "GIT_AUTHOR_NAME=Herdr Test"
            "GIT_AUTHOR_EMAIL=herdr-test@example.invalid"
            "GIT_COMMITTER_NAME=Herdr Test"
            "GIT_COMMITTER_EMAIL=herdr-test@example.invalid"
            (concat "HERDR_HC=" hc)
            (concat "HERDR_PACKAGE_GHOSTEL_LISP_DIR="
                    herdr-ghostel-test-ghostel-lisp-directory)
            (concat "HERDR_PACKAGE_GHOSTEL_MODULE_DIR="
                    herdr-ghostel-test-native-directory))
           core-environment)))
    (unwind-protect
        (progn
          (copy-directory source target t t)
          (let ((process-environment
                 (append
                  (list
                   "GIT_AUTHOR_NAME=Herdr Test"
                   "GIT_AUTHOR_EMAIL=herdr-test@example.invalid"
                   "GIT_COMMITTER_NAME=Herdr Test"
                   "GIT_COMMITTER_EMAIL=herdr-test@example.invalid")
                  process-environment)))
            (dolist (arguments
                     '(("init" "--initial-branch=main")
                       ("add" "src")
                       ("commit" "-m" "test package")))
              (unless (zerop
                       (apply #'call-process "git" nil nil nil
                              (append (list "-C" repo) arguments)))
                (ert-fail
                 (format "git command failed: %S" arguments)))))
          (let ((process-environment environment))
            (herdr-test-package--run "install" repo package-dir)
            (herdr-test-package--run "delete" repo package-dir)
            (herdr-test-package--run "reinstall" repo package-dir)
            (herdr-test-package--run "smoke" repo package-dir)))
      (let ((process-environment
             (herdr-core-test-apply-environment
              (plist-get core :variables) process-environment)))
        (herdr-core-test-stop-core hc socket))
      (when (file-directory-p root)
        (delete-directory root t))
      (when (file-directory-p repo)
        (delete-directory repo t))
      (when (file-directory-p package-dir)
        (delete-directory package-dir t)))))

;;; herdr-package-tests.el ends here
