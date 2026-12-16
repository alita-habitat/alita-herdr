;;; herdr-app-lifecycle-tests.el --- Public lifecycle tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the package-owned public lifecycle: argument forwarding from
;; the interactive commands, dependency/compatibility/M-k ordering, retry
;; and idempotence, and one real isolated-Core start through the actual
;; local emacs.d integration.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-emacs)
(require 'herdr-test-helper)
(require 'herdr-ghostel-test-env)
(require 'herdr-core-test-env)

(defun herdr-test-lifecycle-dir ()
  "Return the personal configuration checkout supplied for integration tests."
  (herdr-test--external-path "HERDR_TEST_EMACS_CONFIG"))

(defun herdr-test-lifecycle--make-app (state)
  "Return a test app with a transport in STATE."
  (let* ((transport (herdr-transport-create 'lifecycle-test))
         (app (herdr-app--make :transport transport)))
    (setf (herdr-transport-state transport) state)
    app))

(ert-deftest herdr-test-lifecycle-public-entry-forwarding ()
  "Public start/stop commands forward arguments and the stop lifecycle."
  (require 'herdr-commands-public)
  (let (start-calls stop-calls)
    (cl-letf (((symbol-function 'herdr-emacs-start)
               (lambda (&optional session-id layout-id)
                 (push (list session-id layout-id) start-calls)))
              ((symbol-function 'herdr-emacs-stop)
               (lambda ()
                 (push t stop-calls))))
      (alita-herdr-start 'session-a 'layout-a)
      (call-interactively #'alita-herdr-start)
      (should (equal (nreverse start-calls)
                     '((session-a layout-a) (nil nil))))
      (call-interactively #'alita-herdr-stop)
      (alita-herdr-stop)
      (should (= 2 (length stop-calls))))))

(ert-deftest herdr-test-lifecycle-start-orders-gates-and-connects ()
  "Start runs dependency, compatibility, M-k, app and connect in order."
  (let (events app prefix-added)
    (cl-letf
        (((symbol-function 'herdr-app--ensure-ghostel-runtime)
          (lambda () (push 'ghostel events)))
         ((symbol-function 'herdr-terminal-engine-ghostel-compatibility)
          (lambda ()
            (push 'compatibility events)
            '(:compatible t)))
         ((symbol-function 'herdr-app--enable-ghostel-command-prefix)
          (lambda ()
            (push 'reserve-m-k events)
            (setq prefix-added t)
            t))
         ((symbol-function 'herdr-app--restore-ghostel-command-prefix)
          (lambda () (push 'restore-m-k events)))
         ((symbol-function 'herdr-app-active-p)
          (lambda () (and app (eq app herdr-app--instance) t)))
         ((symbol-function 'herdr-app-start)
          (lambda (&optional session-id layout-id)
            (push (list 'app-start session-id layout-id) events)
            (setq app (herdr-test-lifecycle--make-app 'disconnected)
                  herdr-app--instance app)
            app))
         ((symbol-function 'herdr-app-connect)
          (lambda (current-app &rest _options)
            (push 'connect events)
            (setf (herdr-transport-state
                   (herdr-app-transport current-app))
                  'connected))))
      (let ((herdr-app--instance nil)
            (result nil))
        (setq result (herdr-app-lifecycle-start 'session-x 'layout-x))
        (should (eq result app))
        (should (equal (nreverse events)
                       '(ghostel compatibility reserve-m-k
                         (app-start session-x layout-x) connect)))
        (should prefix-added)))))

(ert-deftest herdr-test-lifecycle-start-gates-before-app-creation ()
  "Incompatible Ghostel fails before app, connect and M-k changes."
  (let (events)
    (cl-letf
        (((symbol-function 'herdr-app--ensure-ghostel-runtime)
          (lambda () (push 'ghostel events)))
         ((symbol-function 'herdr-terminal-engine-ghostel-compatibility)
          (lambda ()
            (push 'compatibility events)
            '(:compatible nil :message "revision mismatch")))
         ((symbol-function 'herdr-app--enable-ghostel-command-prefix)
          (lambda () (push 'reserve-m-k events)))
         ((symbol-function 'herdr-app--restore-ghostel-command-prefix)
          (lambda () (push 'restore-m-k events)))
         ((symbol-function 'herdr-app-start)
          (lambda (&rest _arguments)
            (push 'app-start events)
            (ert-fail "App startup ran after compatibility failure")))
         ((symbol-function 'herdr-app-connect)
          (lambda (&rest _arguments)
            (push 'connect events)
            (ert-fail "Connect ran after compatibility failure"))))
      (should-error (herdr-app-lifecycle-start)
                    :type 'user-error))
    (should (equal (nreverse events) '(ghostel compatibility)))))

(ert-deftest herdr-test-lifecycle-repeat-start-reuses-active-app ()
  "Repeated start reuses a connected app without recreating it."
  (let* ((app (herdr-test-lifecycle--make-app 'connected))
         (events nil))
    (let ((herdr-app--instance app))
      (cl-letf
          (((symbol-function 'herdr-app--ensure-ghostel-runtime)
            (lambda () (push 'ghostel events)))
           ((symbol-function 'herdr-terminal-engine-ghostel-compatibility)
            (lambda ()
              (push 'compatibility events)
              '(:compatible t)))
           ((symbol-function 'herdr-app--enable-ghostel-command-prefix)
            (lambda () (push 'reserve-m-k events) nil))
           ((symbol-function 'herdr-app-active-p)
            (lambda () t))
           ((symbol-function 'herdr-app-start)
            (lambda (&rest _arguments)
              (push 'app-start events)
              (ert-fail "Repeated start recreated the app")))
           ((symbol-function 'herdr-app-connect)
            (lambda (&rest _arguments)
              (push 'connect events)
              (ert-fail "Connected app should not reconnect"))))
        (should (eq (herdr-app-lifecycle-start) app))
        (should (equal (nreverse events)
                       '(ghostel compatibility reserve-m-k)))))))

(ert-deftest herdr-test-lifecycle-connect-failure-restores-and-retries ()
  "Connection failure restores newly added M-k and retry succeeds."
  (let (events app (connect-attempts 0))
    (let ((herdr-app--instance nil))
      (cl-letf
          (((symbol-function 'herdr-app--ensure-ghostel-runtime)
            (lambda () (push 'ghostel events)))
           ((symbol-function 'herdr-terminal-engine-ghostel-compatibility)
            (lambda ()
              (push 'compatibility events)
              '(:compatible t)))
           ((symbol-function 'herdr-app--enable-ghostel-command-prefix)
            (lambda ()
              (push 'reserve-m-k events)
              t))
           ((symbol-function 'herdr-app--restore-ghostel-command-prefix)
            (lambda () (push 'restore-m-k events)))
           ((symbol-function 'herdr-app-active-p)
            (lambda () (and app (eq app herdr-app--instance) t)))
           ((symbol-function 'herdr-app-start)
            (lambda (&optional _session-id _layout-id)
              (push 'app-start events)
              (setq app (herdr-test-lifecycle--make-app 'disconnected)
                    herdr-app--instance app)
              app))
           ((symbol-function 'herdr-app-connect)
            (lambda (current-app &rest _options)
              (push 'connect events)
              (setq connect-attempts (1+ connect-attempts))
              (if (= connect-attempts 1)
                  (signal 'herdr-app-connection-error
                          '("first connect failed"))
                (setf (herdr-transport-state
                       (herdr-app-transport current-app))
                      'connected)))))
        (should-error (herdr-app-lifecycle-start)
                      :type 'herdr-app-connection-error)
        (should app)
        (should (memq 'restore-m-k events))
        ;; Retry reuses the active app and reconnects without recreating it.
        (should (eq (herdr-app-lifecycle-start) app))
        (should (eq (herdr-transport-state (herdr-app-transport app))
                    'connected))
        (should (= 1 (cl-count 'app-start events :test #'eq)))
        (should (= connect-attempts 2))))))

(ert-deftest herdr-test-lifecycle-connect-failure-keeps-user-m-k ()
  "Failure does not restore M-k when this call did not add it."
  (let* ((app (herdr-test-lifecycle--make-app 'disconnected))
         (events nil)
         (prefix-added nil))
    (let ((herdr-app--instance app))
      (cl-letf
          (((symbol-function 'herdr-app--ensure-ghostel-runtime)
            (lambda () nil))
           ((symbol-function 'herdr-terminal-engine-ghostel-compatibility)
            (lambda () '(:compatible t)))
           ((symbol-function 'herdr-app--enable-ghostel-command-prefix)
            (lambda () (setq prefix-added nil) nil))
           ((symbol-function 'herdr-app--restore-ghostel-command-prefix)
            (lambda () (push 'restore-m-k events)))
           ((symbol-function 'herdr-app-active-p)
            (lambda () t))
           ((symbol-function 'herdr-app-start)
            (lambda (&rest _arguments)
              (ert-fail "Active app should not be recreated")))
           ((symbol-function 'herdr-app-connect)
            (lambda (&rest _arguments)
              (signal 'herdr-app-connection-error '("failed")))))
        (should-error (herdr-app-lifecycle-start)
                      :type 'herdr-app-connection-error)
        (should-not prefix-added)
        (should-not events)))))

(ert-deftest herdr-test-lifecycle-stop-order-and-idempotence ()
  "Stop releases the app and restores M-k; repeating stop is safe."
  (let (events)
    (cl-letf
        (((symbol-function 'herdr-app-stop)
          (lambda () (push 'app-stop events)))
         ((symbol-function 'herdr-app--restore-ghostel-command-prefix)
          (lambda () (push 'restore-m-k events))))
      (should-not (herdr-app-lifecycle-stop))
      (should-not (herdr-app-lifecycle-stop))
      (should (equal (nreverse events)
                     '(app-stop restore-m-k app-stop restore-m-k))))))

(ert-deftest herdr-test-lifecycle-runtime-provisioning-warns ()
  "Ghostel provisioning failure only warns and startup still checks revision."
  (skip-unless
   (condition-case nil
       (progn (herdr-ghostel-test-prepare-environment) t)
     (error nil)))
  (let (warnings)
    (cl-letf
        (((symbol-function 'ghostel-ensure-module)
          (lambda () (error "download failed")))
         ((symbol-function 'display-warning)
          (lambda (type message &optional level _buffer)
            (push (list type message level) warnings))))
      (let ((herdr-app--ghostel-module-ready nil))
        (herdr-app--ensure-ghostel-runtime)))
    (should (equal (caar warnings) 'ghostel))
    (should (eq (caddar warnings) :warning))
    (should (string-match-p
             "Ghostel native module unavailable: download failed"
             (cadar warnings)))))

(defun herdr-test-lifecycle--write-script (path module-directory view-file)
  "Write the isolated local-config lifecycle child script to PATH."
  (with-temp-file path
    (insert
     (format
      "(progn
         (setq ghostel-module-directory %S
               ghostel-module-auto-install 'download
               herdr-layout-view-state-file %S)
         (when (or (featurep 'herdr-emacs)
                   (featurep 'herdr-app)
                   (featurep 'ghostel)
                   (featurep 'herdr-terminal-engine))
           (error \"Frontend or Ghostel loaded before public start\"))
         (unless (and (commandp 'alita-herdr-start)
                      (commandp 'alita-herdr-stop))
           (error \"Public commands missing after local integration load\"))
         (call-interactively #'alita-herdr-start)
         (unless (herdr-app-active-p)
           (error \"Public start did not activate the app\"))
         (unless (herdr-layout-frame-mode-active-p)
           (error \"Public start did not activate Layout\"))
         (unless (featurep 'ghostel)
           (error \"Ghostel was not loaded by public start\"))
         (unless (featurep 'ghostel-module)
           (error \"Ghostel native module was not loaded\"))
         (unless (member \"M-k\" ghostel-keymap-exceptions)
           (error \"Public start did not reserve M-k\"))
         (unless herdr-ghostel-compat--command-prefix-added
           (error \"Herdr did not record its M-k exception\"))
         (let ((state (herdr-transport-state
                       (herdr-app-transport (herdr-app-active)))))
           (unless (memq state '(connecting connected))
             (error \"Public start did not connect: %%S\" state)))
         (call-interactively #'alita-herdr-start)
         (unless (herdr-app-active-p)
           (error \"Repeated public start lost the app\"))
         (let ((count 0))
           (dolist (key ghostel-keymap-exceptions)
             (when (equal key \"M-k\")
               (setq count (1+ count))))
           (unless (= count 1)
             (error \"M-k exception duplicated: %%S\" ghostel-keymap-exceptions)))
         (call-interactively #'alita-herdr-stop)
         (when (herdr-app-active-p)
           (error \"Public stop left the app active\"))
         (when (herdr-layout-frame-mode-active-p)
           (error \"Public stop left Layout active\"))
         (when (member \"M-k\" ghostel-keymap-exceptions)
           (error \"Public stop did not restore M-k\"))
         (when herdr-ghostel-compat--command-prefix-added
           (error \"Public stop did not clear M-k ownership\"))
         (call-interactively #'alita-herdr-stop)
         (call-interactively #'alita-herdr-start)
         (unless (herdr-app-active-p)
           (error \"Restart after stop did not activate the app\"))
         (call-interactively #'alita-herdr-stop)
         (when (herdr-app-active-p)
           (error \"Final stop left the app active\"))
         (princ \"LOCAL CONFIG PUBLIC START PASS\\n\"))"
      module-directory view-file))))

(ert-deftest herdr-test-lifecycle-real-local-config-public-start ()
  "The real local integration starts/stops/restarts through M-x entry."
  (skip-unless
   (and (executable-find "hc")
        (file-directory-p herdr-ghostel-test-ghostel-lisp-directory)
        (file-directory-p herdr-ghostel-test-native-directory)))
  (let* ((hc (executable-find "hc"))
         (root (make-temp-file "herdr-local-start-" t))
         (core (herdr-core-test-prepare-environment
                :root root
                :session (format "local-start-%d-%d"
                                 (emacs-pid) (random 1000000))
                :socket (format "/tmp/herdr-local-start-%d-%d.sock"
                                (emacs-pid) (random 1000000))))
         (home (expand-file-name "home" root))
         (symlink (expand-file-name ".emacs.d" home))
         (config (expand-file-name
                  "integrations/herdr/alita-integrations-herdr.el"
                  symlink))
         (script (expand-file-name "child.el" root))
         (view-file (expand-file-name "view.eld" root))
         (emacs (expand-file-name invocation-name invocation-directory))
         (output (generate-new-buffer " *Herdr local start*"))
         (environment
          (append
           (list (concat "HERDR_HC=" hc))
           (plist-get core :variables)
           process-environment)))
    (unwind-protect
        (progn
          (make-directory home t)
          (make-symbolic-link
           (directory-file-name (herdr-test-lifecycle-dir))
           symlink)
          (herdr-test-lifecycle--write-script
           script herdr-ghostel-test-native-directory view-file)
          (let ((process-environment environment))
            (unless
                (zerop
                 (call-process
                  emacs nil output nil
                  "-Q" "--batch"
                  "-L" herdr-ghostel-test-ghostel-lisp-directory
                  "-l" config
                  "-l" script))
              (ert-fail
               (format "Real local public start failed:\n%s"
                       (with-current-buffer output
                         (buffer-string))))))
          (with-current-buffer output
            (goto-char (point-min))
            (should
             (search-forward "LOCAL CONFIG PUBLIC START PASS" nil t))))
      (when (file-symlink-p symlink)
        (delete-file symlink))
      (let ((process-environment
             (herdr-core-test-apply-environment
              (plist-get core :variables) process-environment)))
        (herdr-core-test-stop-core hc (plist-get core :socket)))
      (when (file-directory-p root)
        (delete-directory root t))
      (when (buffer-live-p output)
        (kill-buffer output)))))

(provide 'herdr-app-lifecycle-tests)
;;; herdr-app-lifecycle-tests.el ends here
