;;; herdr-package-vc-reinstall.el --- Local package-vc acceptance helper -*- lexical-binding: t; -*-

;;; Commentary:

;; Run in a fresh Emacs process with HERDR_PACKAGE_REPO,
;; HERDR_PACKAGE_USER_DIR and HERDR_PACKAGE_ACTION set.

;;; Code:

(require 'package)
(require 'package-vc)
(require 'project)

(defvar ghostel-keymap-exceptions)
(defvar ghostel-module-directory)
(defvar ghostel-module-auto-install)
(defvar herdr-layout-view-state-file)

(let* ((repo (getenv "HERDR_PACKAGE_REPO"))
       (package-dir (getenv "HERDR_PACKAGE_USER_DIR"))
       (action (getenv "HERDR_PACKAGE_ACTION"))
       (spec
        (cons 'herdr-emacs
              (list :url (concat "file://" repo)
                    :lisp-dir "src")))
       (project-list-file
        (expand-file-name "projects.eld" package-dir))
       (project--list nil)
       desc installed-dir)
  (unless (and repo package-dir action)
    (error "Package-vc fixture environment is incomplete"))
  (setq package-user-dir (file-name-as-directory package-dir)
        package-vc-selected-packages nil
        package-archives nil
        package-vc--archive-data-alist '((offline)))
  (make-directory package-user-dir t)
  (package-initialize)
  (pcase action
    ("install"
     (setq desc (package-vc-install spec))
     (unless (package-installed-p 'herdr-emacs)
       (error "Local package-vc install was not registered")))
    ("delete"
     (setq desc (car (alist-get 'herdr-emacs package-alist)))
     (unless desc
       (error "Local package-vc install is missing"))
     (setq installed-dir (package-desc-dir desc))
     (package-delete desc 'force 'nosave)
     (when (and installed-dir (file-directory-p installed-dir))
       (error "Package directory survived deletion: %s" installed-dir))
     (when (package-installed-p 'herdr-emacs)
       (error "Package remained installed after deletion")))
    ("reinstall"
     (setq desc (package-vc-install spec))
     (unless (package-installed-p 'herdr-emacs)
       (error "Local package-vc reinstall was not registered")))
    ("smoke"
     (let ((ghostel-lisp
            (getenv "HERDR_PACKAGE_GHOSTEL_LISP_DIR"))
           (ghostel-module
            (getenv "HERDR_PACKAGE_GHOSTEL_MODULE_DIR")))
       (when (and ghostel-lisp (file-directory-p ghostel-lisp))
         (add-to-list 'load-path ghostel-lisp))
       (when ghostel-module
         (setq ghostel-module-directory ghostel-module
               ghostel-module-auto-install 'download)))
     (setq herdr-layout-view-state-file
           (expand-file-name "view.eld" package-dir))
     (unless (commandp 'alita-herdr-start)
       (error "M-x alita-herdr-start autoload is missing"))
     (unless (commandp 'alita-herdr-stop)
       (error "M-x alita-herdr-stop autoload is missing"))
     (call-interactively #'alita-herdr-start)
     (unless (herdr-app-active-p)
       (error "M-x alita-herdr-start did not activate the app"))
     (let ((app (herdr-app-active))
           (transport nil))
       (unless app
         (error "M-x alita-herdr-start did not create an app"))
       (setq transport (herdr-app-transport app))
       (unless (memq (herdr-transport-state transport)
                     '(connecting connected))
         (error "M-x alita-herdr-start did not connect: %S"
                (herdr-transport-state transport)))
       (unless (member "M-k" ghostel-keymap-exceptions)
         (error "M-x alita-herdr-start did not reserve M-k")))
     ;; Repeating start is safe and keeps one live app.
     (call-interactively #'alita-herdr-start)
     (unless (herdr-app-active-p)
       (error "Repeated M-x alita-herdr-start lost the app"))
     (call-interactively #'alita-herdr-stop)
     (when (herdr-app-active-p)
       (error "M-x alita-herdr-stop did not stop the app"))
     (when (member "M-k" ghostel-keymap-exceptions)
       (error "M-x alita-herdr-stop did not restore M-k"))
     ;; Repeated stop is idempotent; a later start reconnects cleanly.
     (call-interactively #'alita-herdr-stop)
     (call-interactively #'alita-herdr-start)
     (unless (herdr-app-active-p)
       (error "Restart after stop did not activate the app"))
     (call-interactively #'alita-herdr-stop)
     (when (herdr-app-active-p)
       (error "Final stop did not deactivate the app")))
    (_
     (error "Unknown package-vc action: %s" action)))
  (princ (format "HERDR PACKAGE %s PASS\n" (upcase action))))

;;; herdr-package-vc-reinstall.el ends here
