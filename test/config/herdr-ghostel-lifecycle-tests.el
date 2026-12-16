;;; herdr-ghostel-lifecycle-tests.el --- Lifecycle ownership tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Verify the user-config boundary that owns Ghostel source and native-module
;; provisioning, the package-owned M-k compatibility state, and the minimal
;; emacs.d integration that only resolves the local Herdr source path.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'package)
(require 'package-vc)
(require 'project)
(require 'herdr-test-helper)

(defvar ghostel-module-directory nil)
(defvar ghostel-module-auto-install nil)
(defvar emacs-cache-directory nil)
(defvar ghostel-keymap-exceptions nil)
(defvar herdr-ghostel-test-test-directory)
(defvar alita-ghostel--ensured)
(defvar herdr-config-source-directory)

(declare-function alita-ghostel-ensure "alita-core-ghostel" ())
(declare-function ensure-elpa-packages "alita-core-packages" (packages))
(declare-function ghostel-ensure-module "ghostel" ())
(declare-function ghostel--rebuild-semi-char-keymap "ghostel" ())
(declare-function herdr-ghostel-test-add-load-path
                  "herdr-ghostel-test-env" ())
(declare-function herdr-ghostel-test-prepare-environment
                  "herdr-ghostel-test-env" ())

(defun herdr-test-lifecycle--project-root ()
  "Return the Herdr project root from the loaded package feature."
  (file-name-directory
   (directory-file-name
    (file-name-directory (locate-library "herdr-emacs")))))

(defun herdr-test-lifecycle--emacs-d ()
  "Return the personal configuration checkout supplied for integration tests."
  (herdr-test--external-path "HERDR_TEST_EMACS_CONFIG"))

(defun herdr-test-lifecycle--load-path-without-tests ()
  "Return `load-path' without the Herdr test directory.
The test runner's `compile.el' must not shadow Emacs's built-in feature."
  (let ((test-directory
         (file-name-as-directory
          (expand-file-name
           "test" (herdr-test-lifecycle--project-root)))))
    (cl-remove-if
     (lambda (path)
       (equal (file-name-as-directory (expand-file-name path))
              test-directory))
     load-path)))

(defun herdr-test-lifecycle--local-config ()
  (expand-file-name
   "init.el" (herdr-test-lifecycle--emacs-d)))

(defun herdr-test-lifecycle--early-init ()
  (expand-file-name "early-init.el" (herdr-test-lifecycle--emacs-d)))

(defun herdr-test-lifecycle--font-config ()
  (expand-file-name
   "ui/font/alita-ui-font.el"
   (herdr-test-lifecycle--emacs-d)))

(defun herdr-test-lifecycle--herdr-config ()
  (expand-file-name
   "integrations/herdr/alita-integrations-herdr.el"
   (herdr-test-lifecycle--emacs-d)))

(ert-deftest herdr-test-lifecycle-symlinked-emacs-d-loads-commands ()
  "Loading through a symlinked ~/.emacs.d resolves local sources lazily."
  (let* ((home (make-temp-file "herdr-config-home-" t))
         (emacs-d (expand-file-name ".emacs.d" home))
         (config (expand-file-name
                  "integrations/herdr/alita-integrations-herdr.el" emacs-d))
         (project-root
          (file-name-as-directory
           (expand-file-name
            (herdr-test-lifecycle--project-root))))
         (expected-source
          (expand-file-name "src" project-root))
         (default-directory project-root)
         (emacs
          (expand-file-name invocation-name invocation-directory))
         (output (generate-new-buffer " *Herdr symlink config*"))
         (process-environment
          (cons (concat "HOME=" home)
                (cl-delete-if
                 (lambda (entry)
                   (string-prefix-p "HOME=" entry))
                 process-environment))))
    (unwind-protect
        (progn
          (make-symbolic-link
           (directory-file-name (herdr-test-lifecycle--emacs-d))
           emacs-d)
          (unless
              (zerop
               (call-process
                emacs nil output nil
                "-Q" "--batch"
                "-L" (expand-file-name "core" (herdr-test-lifecycle--emacs-d))
                "-l" config
                "--eval"
                (format
                 "(progn
                    (let ((expected %S)
                          (expected-directory %S))
                      (unless (equal (file-name-as-directory
                                      (expand-file-name default-directory))
                                     expected-directory)
                        (error \"Wrong child cwd: %%S\" default-directory))
                      (unless (equal herdr-config-source-directory expected)
                        (error \"Wrong source directory: %%S\" herdr-config-source-directory))
                      (when (featurep 'herdr-emacs)
                        (error \"Herdr frontend loaded before it was requested\"))
                      (when (featurep 'herdr-app)
                        (error \"Herdr app loaded before it was requested\"))
                      (when (featurep 'ghostel)
                        (error \"Ghostel loaded before it was requested\"))
                      (when (featurep 'herdr-terminal-engine)
                        (error \"terminal-engine loaded before it was requested\"))
                      (unless (commandp 'alita-herdr-start)
                        (error \"Public start command was not loaded\"))
                      (unless (commandp 'alita-herdr-stop)
                        (error \"Public stop command was not loaded\"))
                      (when (or (fboundp 'herdr-config-start)
                                (fboundp 'herdr-config-stop))
                        (error \"Old config lifecycle helpers remain\"))
                      (require 'herdr-emacs)
                      (unless (featurep 'herdr-terminal-engine)
                        (error \"terminal-engine feature is missing\"))
                      (unless (fboundp 'herdr-terminal-engine-ghostel-compatibility)
                        (error \"compatibility function is missing\"))
                      (unless (locate-library \"herdr-terminal-engine\")
                        (error \"terminal-engine library is missing\"))
                      (princ
                       (format \"SYMLINK CONFIG PASS source=%%s library=%%s\\n\"
                               herdr-config-source-directory
                               (locate-library \"herdr-terminal-engine\")))))"
                 expected-source project-root)))
            (ert-fail
             (format "Symlinked config load failed:\n%s"
                     (with-current-buffer output
                       (buffer-string)))))
          (with-current-buffer output
            (goto-char (point-min))
            (should
             (search-forward "SYMLINK CONFIG PASS" nil t))))
      (when (file-symlink-p emacs-d)
        (delete-file emacs-d))
      (when (file-directory-p home)
        (delete-directory home t))
      (when (buffer-live-p output)
        (kill-buffer output)))))

(ert-deftest herdr-test-lifecycle-missing-source-errors ()
  "A missing local source tree blocks loading the local command layer."
  (let* ((root (make-temp-file "herdr-config-missing-" t))
         (emacs-d (expand-file-name ".emacs.d" root))
         (config-directory
          (expand-file-name "integrations/herdr" emacs-d))
         (config (expand-file-name
                  "alita-integrations-herdr.el" config-directory)))
    (make-directory config-directory t)
    (make-directory (expand-file-name "core" emacs-d) t)
    (copy-file (expand-file-name "core/alita-core-user-lisp.el"
                                 (herdr-test-lifecycle--emacs-d))
               (expand-file-name "core/alita-core-user-lisp.el" emacs-d))
    (copy-file (herdr-test-lifecycle--herdr-config) config t t t)
    (let ((had-source (boundp 'herdr-config-source-directory))
          (old-source (and (boundp 'herdr-config-source-directory)
                           herdr-config-source-directory)))
      (unwind-protect
          (let ((load-path
                 (cl-remove-if
                  (lambda (directory)
                    (and directory
                         (or (file-readable-p
                              (expand-file-name "herdr-commands-public.el" directory))
                             (file-readable-p
                              (expand-file-name "herdr-emacs.el" directory)))))
                  load-path)))
            (should-error (load config nil t) :type 'user-error))
        (if had-source
            (set 'herdr-config-source-directory old-source)
          (makunbound 'herdr-config-source-directory))
        (when (file-directory-p root)
          (delete-directory root t))))))

(ert-deftest herdr-test-lifecycle-reserves-m-k-only-while-configured ()
  "Herdr reserves M-k in Ghostel and stop removes only its own exception."
  (skip-unless
   (condition-case nil
       (progn
         (herdr-ghostel-test-prepare-environment)
         t)
     (error nil)))
  (let ((original (copy-sequence ghostel-keymap-exceptions)))
    (unwind-protect
        (progn
          (setq ghostel-keymap-exceptions
                (delete "M-k" (copy-sequence original)))
          (when (fboundp 'ghostel--rebuild-semi-char-keymap)
            (ghostel--rebuild-semi-char-keymap))
          (require 'herdr-ghostel-compat)
          (should (herdr-ghostel-compat-enable-command-prefix))
          (should (member "M-k" ghostel-keymap-exceptions))
          (should herdr-ghostel-compat--command-prefix-added)
          ;; An already present key is not owned or removed by Herdr.
          (should-not (herdr-ghostel-compat-enable-command-prefix))
          (should (herdr-ghostel-compat-disable-command-prefix))
          (should-not (member "M-k" ghostel-keymap-exceptions))
          (should-not herdr-ghostel-compat--command-prefix-added)
          (should-not (herdr-ghostel-compat-disable-command-prefix))
          ;; A user-owned M-k survives Herdr start/stop.
          (setq ghostel-keymap-exceptions
                (cons "M-k" (delete "M-k" (copy-sequence original))))
          (when (fboundp 'ghostel--rebuild-semi-char-keymap)
            (ghostel--rebuild-semi-char-keymap))
          (should-not (herdr-ghostel-compat-enable-command-prefix))
          (should-not (herdr-ghostel-compat-disable-command-prefix))
          (should (member "M-k" ghostel-keymap-exceptions)))
      (setq ghostel-keymap-exceptions original
            alita-ghostel--ensured nil)
      (when (featurep 'herdr-ghostel-compat)
        (setq herdr-ghostel-compat--command-prefix-added nil))
      (when (fboundp 'ghostel--rebuild-semi-char-keymap)
        (ghostel--rebuild-semi-char-keymap)))))

(defun herdr-test-lifecycle--read-forms (file)
  "Return all top-level forms read from FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t
            (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun herdr-test-lifecycle--use-package (name forms)
  "Return the `use-package' form for NAME in FORMS."
  (cl-find-if
   (lambda (form)
     (and (consp form)
          (eq (car form) 'use-package)
          (eq (cadr form) name)))
   forms))

(defun herdr-test-lifecycle--ghostel-package-vc-entry ()
  "Return the Ghostel package-vc entry from early-init."
  (let* ((forms
          (herdr-test-lifecycle--read-forms
           (herdr-test-lifecycle--early-init)))
         (form
          (herdr-test-lifecycle--use-package
           'alita-core-packages forms))
         (config (plist-get (cddr form) :config))
         (entries (cadr (cadr config))))
    (cl-find-if
     (lambda (entry)
       (and (consp entry) (eq (car entry) 'ghostel)))
     entries)))

(defun herdr-test-lifecycle--make-package-repo (root)
  "Create a minimal package-vc repository under ROOT and return its revision."
  (let* ((lisp (expand-file-name "lisp" root))
         (source (expand-file-name "ghostel.el" lisp))
         (environment
          (append
           '("GIT_AUTHOR_NAME=Herdr Test"
             "GIT_AUTHOR_EMAIL=herdr-test@example.invalid"
             "GIT_COMMITTER_NAME=Herdr Test"
             "GIT_COMMITTER_EMAIL=herdr-test@example.invalid")
           process-environment)))
    (make-directory lisp t)
    (with-temp-file source
      (insert
       ";;; ghostel.el --- Test Ghostel package -*- lexical-binding: t; -*-\n"
       ";; Version: 0.0.1\n"
       ";; Package-Requires: ((emacs \"27.1\"))\n"
       ";;; Code:\n"
       "(provide 'ghostel)\n"
       ";;; ghostel.el ends here\n"))
    (let ((default-directory root)
          (process-environment environment)
          (output (generate-new-buffer " *Herdr package repo*")))
      (unwind-protect
          (progn
            (dolist (arguments
                     '(("init" "-q")
                       ("add" "lisp/ghostel.el")
                       ("commit" "-q" "-m" "test package")))
              (unless (zerop
                       (apply #'call-process
                              "git" nil output nil arguments))
                (ert-fail
                 (format "Git fixture failed for %S:\n%s"
                         arguments
                         (with-current-buffer output
                           (buffer-string))))))
            (with-temp-buffer
              (let ((default-directory root))
                (unless (zerop
                         (call-process
                          "git" nil t nil "rev-parse" "HEAD"))
                  (ert-fail "Cannot read fixture revision"))
                (string-trim (buffer-string)))))
        (kill-buffer output)))))

(defun herdr-test-lifecycle--load-package-config ()
  "Load the package installer for the cross-repository tests."
  (unless (featurep 'alita-core-packages)
    (load (expand-file-name
           "core/alita-core-packages.el"
           (herdr-test-lifecycle--emacs-d))
          nil t)))

(ert-deftest herdr-test-lifecycle-ensure-installs-fixed-vc-entry ()
  "An empty cache installs the requested revision and later skips it."
  (skip-unless (executable-find "git"))
  (herdr-test-lifecycle--load-package-config)
  (let* ((entry (herdr-test-lifecycle--ghostel-package-vc-entry))
         (repo (make-temp-file "herdr-ghostel-vc-repo-" t))
         (package-directory
          (make-temp-file "herdr-ghostel-vc-elpa-" t))
         (revision (herdr-test-lifecycle--make-package-repo repo))
         (installed-entry
          (list 'ghostel
                :url repo
                :lisp-dir "lisp"
                :rev revision)))
    (should
     (equal (plist-get (cdr entry) :rev)
            "5e84f96b8c157d407b4dde0e0d53cefd50af9675"))
    (unwind-protect
        (progn
          (require 'project)
          (let ((package-user-dir package-directory)
                (package-alist nil)
                (package-activated-list nil)
                (package-selected-packages nil)
                (package-vc-selected-packages nil)
                (package--initialized nil)
                (package-archives nil)
                (project-list-file
                 (expand-file-name "projects.eld" package-directory))
                (load-path
                 (herdr-test-lifecycle--load-path-without-tests)))
            (ensure-elpa-packages (list installed-entry))
            (should (package-installed-p 'ghostel))
            (should
             (equal
              (with-temp-buffer
                (let ((default-directory
                       (expand-file-name
                        "ghostel" package-directory)))
                  (call-process "git" nil t nil "rev-parse" "HEAD")
                  (string-trim (buffer-string))))
              revision))
            ;; An installed package is skipped even if a newer requested
            ;; revision could not be fetched.
            (ensure-elpa-packages
             (list (list 'ghostel
                         :url repo
                         :lisp-dir "lisp"
                         :rev "ffffffffffffffffffffffffffffffffffffffff")))
            (should (package-installed-p 'ghostel))))
      (when (file-directory-p repo)
        (delete-directory repo t))
      (when (file-directory-p package-directory)
        (delete-directory package-directory t)))))

(ert-deftest herdr-test-lifecycle-package-vc-errors-are-isolated ()
  "One failed package-vc entry does not stop later entries."
  (skip-unless (executable-find "git"))
  (herdr-test-lifecycle--load-package-config)
  (let* ((repo (make-temp-file "herdr-ghostel-vc-repo-" t))
         (package-directory
          (make-temp-file "herdr-ghostel-vc-elpa-" t))
         (revision (herdr-test-lifecycle--make-package-repo repo)))
    (unwind-protect
        (progn
          (require 'project)
          (let ((package-user-dir package-directory)
                (package-alist nil)
                (package-activated-list nil)
                (package-selected-packages nil)
                (package-vc-selected-packages nil)
                (package--initialized nil)
                (package-archives nil)
                (project-list-file
                 (expand-file-name "projects.eld" package-directory))
                (load-path
                 (herdr-test-lifecycle--load-path-without-tests)))
            (ensure-elpa-packages
             (list
              (list 'first-vc
                    :url (expand-file-name "missing" package-directory)
                    :rev "deadbeef")
              (list 'ghostel
                    :url repo
                    :lisp-dir "lisp"
                    :rev revision)))
            (should (package-installed-p 'ghostel))))
      (when (file-directory-p repo)
        (delete-directory repo t))
      (when (file-directory-p package-directory)
        (delete-directory package-directory t)))))

(defun herdr-test-lifecycle--ghostel-policy-file ()
  "Return the Ghostel policy module of the user configuration."
  (expand-file-name
   "core/alita-core-ghostel.el"
   (herdr-test-lifecycle--emacs-d)))

(ert-deftest herdr-test-lifecycle-use-package-order-and-settings ()
  "Fonts stay eager while Ghostel and Herdr load on demand."
  (let* ((forms
          (herdr-test-lifecycle--read-forms
           (herdr-test-lifecycle--local-config)))
         (ghostel
          (herdr-test-lifecycle--use-package 'ghostel forms))
         (policy
          (herdr-test-lifecycle--use-package 'alita-core-ghostel forms))
         (fonts
          (herdr-test-lifecycle--use-package 'alita-ui-font forms))
         (herdr
          (herdr-test-lifecycle--use-package 'alita-integrations-herdr forms))
         (ghostel-index (cl-position ghostel forms :test #'eq))
         (fonts-index (cl-position fonts forms :test #'eq))
         (policy-index (cl-position policy forms :test #'eq))
         (herdr-index (cl-position herdr forms :test #'eq))
         (ghostel-config (plist-get (cddr ghostel) :config))
         (ghostel-commands (plist-get (cddr ghostel) :commands))
         (herdr-command-list (plist-get (cddr herdr) :commands)))
    (should (< fonts-index ghostel-index))
    (should (< policy-index ghostel-index))
    (should (< ghostel-index herdr-index))
    (should (eq (plist-get (cddr fonts) :demand) t))
    (should (eq (plist-get (cddr policy) :demand) t))
    (should (equal (plist-get (cddr ghostel) :if)
                   '(package-installed-p 'ghostel)))
    (should (memq 'ghostel ghostel-commands))
    (should-not (eq (plist-get (cddr ghostel) :demand) t))
    (should (equal ghostel-config '(alita-ghostel-ensure)))
    (should (equal (sort (copy-sequence herdr-command-list) #'string<)
                   (sort (copy-sequence
                          (herdr-commands-public-command-symbols))
                         #'string<)))
    (should-not (memq 'herdr-config-start herdr-command-list))
    (should-not (memq 'herdr-config-stop herdr-command-list))
    (should-not (eq (plist-get (cddr herdr) :demand) t))
    (should-not (eq (plist-get (cddr ghostel) :demand) t))
    (should-not (eq (plist-get (cddr herdr) :demand) t))))

(ert-deftest herdr-test-lifecycle-emacs-d-integration-is-minimal ()
  "The personal Herdr integration only exposes local sources and commands."
  (let ((source
         (with-temp-buffer
           (insert-file-contents (herdr-test-lifecycle--herdr-config))
           (buffer-string))))
    (dolist (forbidden
             '("herdr-config-start"
               "herdr-config-stop"
               "herdr-config--load-frontend"
               "herdr-config--require-frontend"
               "alita-ghostel-ensure"
               "ghostel-keymap-exceptions"
               "herdr-emacs-start-function"
               "herdr-emacs-stop-function"))
      (should-not (string-match-p (regexp-quote forbidden) source)))
    (should (string-match-p "herdr-config-source-directory" source))
    (should (string-match-p "herdr-commands-public" source))))

(ert-deftest herdr-test-lifecycle-ghostel-policy-points-at-the-cache ()
  "The Ghostel policy keeps the module in the cache and fails soft."
  (let* ((source
          (with-temp-buffer
            (insert-file-contents (herdr-test-lifecycle--ghostel-policy-file))
            (buffer-string)))
         (cache (file-name-as-directory
                 (make-temp-file "herdr-lifecycle-cache-" t)))
         (old-module-directory ghostel-module-directory)
         (old-auto-install ghostel-module-auto-install))
    (should
     (string-match-p
      (concat
       "ghostel-module-directory[ \t\n]+"
       "(expand-file-name[ \t\n]+\"native-modules/ghostel/\""
       "[ \t\n]+emacs-cache-directory)")
      source))
    (should (string-match-p
             "ghostel-module-auto-install[ \t\n]+'download"
             source))
    (unwind-protect
        (progn
          (let ((emacs-cache-directory cache))
            (eval `(progn ,@(herdr-test-lifecycle--read-forms
                             (herdr-test-lifecycle--ghostel-policy-file)))
                  t))
          (should
           (equal ghostel-module-directory
                  (expand-file-name "native-modules/ghostel/" cache)))
          (should (eq ghostel-module-auto-install 'download)))
      (setq ghostel-module-directory old-module-directory
            ghostel-module-auto-install old-auto-install
            alita-ghostel--ensured nil)
      (when (file-directory-p cache)
        (delete-directory cache t)))))

(ert-deftest herdr-test-lifecycle-ghostel-ensure-warns-on-failure ()
  "A failing native-module load only warns; the caller keeps running."
  (unless (featurep 'alita-core-ghostel)
    (load (expand-file-name
           "core/alita-core-ghostel.el"
           (herdr-test-lifecycle--emacs-d))
          nil t))
  (skip-unless
   (condition-case nil
       (let ((load-path
              (cl-remove-if
               (lambda (path)
                 (equal (file-name-as-directory (expand-file-name path))
                        herdr-ghostel-test-test-directory))
               load-path)))
         (herdr-ghostel-test-add-load-path)
         (require 'ghostel)
         t)
     (error nil)))
  (let (warnings)
    (setq alita-ghostel--ensured nil)
    (unwind-protect
        (progn
          (cl-letf
              (((symbol-function 'ghostel-ensure-module)
                (lambda () (error "download failed")))
               ((symbol-function 'display-warning)
                (lambda (type message &optional level _buffer)
                  (push (list type message level) warnings))))
            (alita-ghostel-ensure))
          (should (equal (caar warnings) 'ghostel))
          (should (eq (caddar warnings) :warning))
          (should
           (string-match-p
            "Ghostel native module unavailable: download failed"
            (cadar warnings))))
      (setq alita-ghostel--ensured nil))))

(ert-deftest herdr-test-lifecycle-font-config-splits-latin-and-cjk ()
  "Font families are defined once and referenced by face/fontset policy."
  (let ((source
         (with-temp-buffer
           (insert-file-contents (herdr-test-lifecycle--font-config))
           (buffer-string))))
    (should (string-match-p
             "defconst font-config-latin-family"
             source))
    (should (string-match-p
             "defconst font-config-cjk-family"
             source))
    (should (string-match-p
             ":family font-config-latin-family"
             source))
    (should (string-match-p "(han cjk-misc)" source))
    (should (string-match-p
             ":family font-config-cjk-family"
             source))))

(ert-deftest herdr-test-lifecycle-config-load-does-not-check-version ()
  "Loading the emacs.d integration performs no compatibility or frontend check."
  (let ((calls 0))
    (unwind-protect
        (cl-letf
            (((symbol-function
               'herdr-terminal-engine-ghostel-compatibility)
              (lambda ()
                (cl-incf calls)
                (ert-fail "alita-integrations-herdr checked compatibility at load time"))))
          (when (featurep 'alita-integrations-herdr)
            (unload-feature 'alita-integrations-herdr t))
          (load (herdr-test-lifecycle--herdr-config) nil t)
          (should (featurep 'alita-integrations-herdr))
          (should (= calls 0)))
      (unless (featurep 'alita-integrations-herdr)
        (load (herdr-test-lifecycle--herdr-config) nil t)))))

(ert-deftest herdr-test-lifecycle-public-command-integration-surface ()
  "Dashboard and public command names use the unified entry points."
  (let* ((dashboard
          (with-temp-buffer
            (insert-file-contents
             (expand-file-name
              "ui/dashboard/alita-ui-dashboard-render.el"
              (herdr-test-lifecycle--emacs-d)))
            (buffer-string)))
         (ui
          (with-temp-buffer
            (insert-file-contents
             (expand-file-name
              "ui/alita-ui.el" (herdr-test-lifecycle--emacs-d)))
            (buffer-string))))
    (should (string-match-p "alita-herdr-start" dashboard))
    (should-not (string-match-p "herdr-config-start" dashboard))
    (should (string-match-p "alita-herdr-file-tree-toggle" ui))
    (should-not (string-match-p "herdr-toggle-file-tree" ui))))

;;; herdr-ghostel-lifecycle-tests.el ends here
