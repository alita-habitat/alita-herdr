;;; herdr-gui-side-window-probe.el --- Real GUI Side Window acceptance probe -*- lexical-binding: t; -*-

;;; Commentary:

;; Child probe for `make gui-acceptance'.  It loads the real Alita Emacs
;; configuration, connects to an isolated Core, creates one Space, and checks
;; that the three right Side Windows are live and render their expected text.
;; It writes a small key=value report for the parent batch test.

;;; Code:

(require 'cl-lib)

(defvar herdr-app--instance)
(defvar herdr-layout-view-state-file)
(defvar herdr-layout-side-window-buffer-name)
(defvar herdr-layout-side-window-agents-buffer-name)
(defvar herdr-layout-side-window-settings-buffer-name)
(declare-function alita-herdr-start "herdr-commands-public" (&optional session-id layout-id))
(declare-function herdr-commands-submit "herdr-commands"
                  (command &optional arguments correlation-id context))
(declare-function herdr-app-session "herdr-app" (app))
(declare-function herdr-app-layout "herdr-app" (app))
(declare-function herdr-app-last-error "herdr-app" (app))
(declare-function herdr-app-runtime "herdr-app" (app))
(declare-function herdr-runtime-errors "herdr-runtime" (runtime))
(declare-function herdr-session-document "herdr-session"
                  (session machine name))
(declare-function herdr-session-app-document-status "herdr-session-app-document"
                  (slot))
(declare-function herdr-layout--state "herdr-layout" (layout))
(declare-function herdr-layout-ui-pane-projection "herdr-layout" (state))

(defvar herdr-gui-probe--root (or (getenv "HERDR_GUI_ROOT") "/tmp/"))
(defvar herdr-gui-probe--report
  (expand-file-name "report.txt" herdr-gui-probe--root))

(defun herdr-gui-probe--write (format-string &rest arguments)
  "Append a formatted report line to the probe report file."
  (with-temp-buffer
    (insert (apply #'format format-string arguments))
    (append-to-file (point-min) (point-max) herdr-gui-probe--report)))

(defun herdr-gui-probe--poll (predicate timeout)
  "Wait up to TIMEOUT seconds for PREDICATE."
  (let ((deadline (+ (float-time) timeout)))
    (while (and (not (funcall predicate))
                (< (float-time) deadline))
      (accept-process-output nil 0.1))
    (funcall predicate)))

(defun herdr-gui-probe--side-windows ()
  "Return the selected frame's right Side Windows."
  (cl-remove-if-not
   (lambda (window)
     (eq (window-parameter window 'window-side) 'right))
   (window-list (selected-frame) 'no-minibuf)))

(defun herdr-gui-probe--buffer-text (name)
  "Return buffer NAME's text, or nil."
  (let ((buffer (get-buffer name)))
    (and buffer
         (buffer-live-p buffer)
         (with-current-buffer buffer
           (buffer-substring-no-properties (point-min) (point-max))))))

(defun herdr-gui-probe--runtime-errors ()
  "Return the active app's Runtime effect errors."
  (and (boundp 'herdr-app--instance)
       herdr-app--instance
       (herdr-runtime-errors
        (herdr-app-runtime herdr-app--instance))))

(defun herdr-gui-probe--fail (reason)
  "Write REASON as a failure and exit."
  (herdr-gui-probe--write "status=FAIL\nreason=%s\n" reason)
  (kill-emacs 1))

(defun herdr-gui-probe--run ()
  "Run the GUI Side Window acceptance probe."
  (condition-case err
      (progn
        (herdr-gui-probe--write
         "graphic=%S frame-visible=%S\n"
         (display-graphic-p)
         (frame-visible-p (selected-frame)))
        (require 'alita-integrations-herdr)
        (setq herdr-layout-view-state-file
              (expand-file-name "view.eld" herdr-gui-probe--root))
        (alita-herdr-start)
        (unless (herdr-gui-probe--poll
                 (lambda ()
                   (and (boundp 'herdr-app--instance)
                        herdr-app--instance
                        (herdr-session-document
                         (herdr-app-session herdr-app--instance)
                         nil "herdr-app")
                        (eq (herdr-session-app-document-status
                             (herdr-session-document
                              (herdr-app-session herdr-app--instance)
                              nil "herdr-app"))
                            'ready)))
                 15)
          (herdr-gui-probe--fail "initial document not ready"))
        (when (zerop
               (or (length
                    (plist-get
                     (ignore-errors
                       (herdr-layout-ui-pane-projection
                        (herdr-layout--state
                         (herdr-app-layout herdr-app--instance))))
                     :spaces))
                   0))
          (herdr-commands-submit
           'herdr-space-new
           (list :name "GUI Acceptance"
                 :folder herdr-gui-probe--root)))
        (unless (herdr-gui-probe--poll
                 (lambda ()
                   (>= (length (herdr-gui-probe--side-windows)) 3))
                 15)
          (herdr-gui-probe--fail "Side Window zones not visible"))
        (let* ((windows (herdr-gui-probe--side-windows))
               (slots (sort (mapcar (lambda (window)
                                      (window-parameter window 'window-slot))
                                    windows)
                            #'<))
               (buffers (mapcar #'window-buffer windows))
               (spaces (herdr-gui-probe--buffer-text
                        herdr-layout-side-window-buffer-name))
               (agents (herdr-gui-probe--buffer-text
                        herdr-layout-side-window-agents-buffer-name))
               (settings (herdr-gui-probe--buffer-text
                          herdr-layout-side-window-settings-buffer-name))
               (errors (herdr-gui-probe--runtime-errors))
               (app-error (herdr-app-last-error herdr-app--instance)))
          (herdr-gui-probe--write
           "side-window-count=%d\nslots=%S\nbuffers=%S\n"
           (length windows) slots
           (mapcar #'buffer-name buffers))
          (herdr-gui-probe--write "runtime-errors=%S\napp-error=%S\n"
                                  errors app-error)
          (herdr-gui-probe--write "spaces=%S\nagents=%S\nsettings=%S\n"
                                  spaces agents settings)
          (unless (eq t (frame-visible-p (selected-frame)))
            (herdr-gui-probe--fail "frame not visible"))
          (unless (= 3 (length windows))
            (herdr-gui-probe--fail "expected three Side Window zones"))
          (unless (equal '(0 1 2) slots)
            (herdr-gui-probe--fail "Side Window slots are not 0,1,2"))
          (unless (cl-every #'window-live-p windows)
            (herdr-gui-probe--fail "dead Side Window"))
          (unless (cl-every (lambda (window)
                              (and (>= (window-body-width window) 20)
                                   (>= (window-body-height window) 1)))
                            windows)
            (herdr-gui-probe--fail "Side Window has no visible body"))
          (unless (and spaces
                       (string-match-p "Spaces" spaces)
                       (string-match-p "GUI Acceptance" spaces)
                       (string-match-p "Shell" spaces))
            (herdr-gui-probe--fail "Spaces content is incomplete"))
          (unless (and agents
                       (string-match-p "Agents" agents))
            (herdr-gui-probe--fail "Agents content is incomplete"))
          (unless (and settings
                       (string-match-p "Settings" settings))
            (herdr-gui-probe--fail "Settings content is incomplete"))
          (when errors
            (herdr-gui-probe--fail
             (format "runtime errors: %S" errors)))
          (when app-error
            (herdr-gui-probe--fail
             (format "app error: %S" app-error)))
          (herdr-gui-probe--write "status=PASS\n")))
    (error
     (herdr-gui-probe--fail (format "%S" err))))
  (kill-emacs 0))

(run-at-time 0.5 nil #'herdr-gui-probe--run)
(run-at-time 35 nil
             (lambda ()
               (herdr-gui-probe--write "status=FAIL\nreason=timeout\n")
               (kill-emacs 1)))

;;; herdr-gui-side-window-probe.el ends here
