;;; herdr-gui-side-window-acceptance-tests.el --- GUI acceptance entry -*- lexical-binding: t; -*-

;;; Commentary:

;; Opt-in real-GUI acceptance test for the Alita Emacs configuration.
;; It lives under `test/' so the regular ERT tree can discover it, but it
;; skips unless `HERDR_GUI_ACCEPTANCE=1'.  `make gui-acceptance' is the
;; intended entry point; ordinary `make test' never requires the Alita
;; configuration or a GUI.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-core-test-env)
(require 'herdr-test-helper)

(defun herdr-gui-acceptance--project-root ()
  "Return the Herdr Emacs project root."
  (let ((library (locate-library "herdr-emacs")))
    (unless library
      (error "Cannot locate herdr-emacs"))
    (file-name-directory
     (directory-file-name
      (file-name-directory library)))))

(defun herdr-gui-acceptance--alita-directory ()
  "Return the Alita Emacs init directory used by this Vault."
  (or (let ((value (getenv "HERDR_ALITA_INIT_DIRECTORY")))
        (and value (not (string-empty-p value))
             (expand-file-name value)))
      (expand-file-name "../../emacs.d/code"
                        (herdr-gui-acceptance--project-root))))

(defun herdr-gui-acceptance--cache-directory ()
  "Return the Alita package cache directory."
  (or (let ((value (getenv "HERDR_ALITA_CACHE")))
        (and value (not (string-empty-p value))
             (expand-file-name value)))
      (expand-file-name "~/.emacs.cache")))

(defun herdr-gui-acceptance--emacs-binary ()
  "Return a GUI Emacs binary for the acceptance probe."
  (let ((override (getenv "HERDR_GUI_EMACS")))
    (cond
     ((and override (file-executable-p override)) override)
     ((file-executable-p
       "/Applications/Emacs.app/Contents/MacOS/Emacs")
      "/Applications/Emacs.app/Contents/MacOS/Emacs")
     (t nil))))

(defun herdr-gui-acceptance--copy-file (source destination)
  "Copy SOURCE to DESTINATION when SOURCE exists."
  (when (file-readable-p source)
    (copy-file source destination t)))

(defun herdr-gui-acceptance--prepare-cache (cache-directory source-cache)
  "Create an isolated writable CACHE-DIRECTORY from SOURCE-CACHE.
Package trees are symlinked read-only; volatile project/recentf state is
fresh so the acceptance run never mutates the user's cache."
  (make-directory cache-directory t)
  (dolist (directory '("elpa" "native-modules" "eln-cache"))
    (let ((source (expand-file-name directory source-cache))
          (destination (expand-file-name directory cache-directory)))
      (when (file-directory-p source)
        (make-symbolic-link source destination t))))
  (dolist (name '("custom.el"
                  "package-quickstart.el"
                  "package-quickstart.elc"
                  "package-quickstart-31.1.el"
                  "package-quickstart-31.1.elc"))
    (herdr-gui-acceptance--copy-file
     (expand-file-name name source-cache)
     (expand-file-name name cache-directory)))
  (make-directory (expand-file-name "projects" cache-directory) t)
  (make-directory (expand-file-name "auto-save-list" cache-directory) t)
  cache-directory)

(defun herdr-gui-acceptance--environment (root core)
  "Return child `process-environment' for ROOT and isolated CORE."
  (let ((variables (copy-sequence (plist-get core :variables))))
    (let ((home (assoc "HOME" variables)))
      (if home
          (setcdr home (expand-file-name "home" root))
        (push (cons "HOME" (expand-file-name "home" root)) variables)))
    (herdr-core-test-apply-environment
     (append
      variables
      (list (cons "HERDR_GUI_ROOT" root)
            (cons "HERDR_GUI_REPORT"
                  (expand-file-name "report.txt" root))))
     process-environment)))

(defun herdr-gui-acceptance--wait (process timeout)
  "Wait for PROCESS up to TIMEOUT seconds."
  (let ((deadline (+ (float-time) timeout)))
    (while (and (process-live-p process)
                (< (float-time) deadline))
      (accept-process-output process 0.1))
    (not (process-live-p process))))

(ert-deftest herdr-test-gui-side-window-alita-acceptance ()
  "Create and render three Side Windows in real Alita GUI."
  (unless (getenv "HERDR_GUI_ACCEPTANCE")
    (herdr-test--skip-environment 'gui "Use make gui-acceptance"))
  (skip-unless (executable-find "hc"))
  (let* ((project-root (herdr-gui-acceptance--project-root))
         (alita-directory (herdr-gui-acceptance--alita-directory))
         (source-cache (herdr-gui-acceptance--cache-directory))
         (emacs (herdr-gui-acceptance--emacs-binary))
         (probe (expand-file-name
                 "test/fixtures/herdr-gui-side-window-probe.el"
                 project-root))
         (root (make-temp-file "herdr-gui-acceptance-" t))
         (home (expand-file-name "home" root))
         (cache (expand-file-name ".emacs.cache" home))
         (core-root (expand-file-name "core" root))
         (session (format "gui-acceptance-%d-%d" (emacs-pid) (random 1000000)))
         (socket (expand-file-name "herdr.sock" root))
         core process buffer report)
    (skip-unless (file-directory-p alita-directory))
    (skip-unless (file-directory-p source-cache))
    (skip-unless emacs)
    (unwind-protect
        (progn
          (make-directory home t)
          (herdr-gui-acceptance--prepare-cache cache source-cache)
          (setq core
                (herdr-core-test-prepare-environment
                 :root core-root :session session :socket socket))
          (setq buffer (generate-new-buffer " *herdr GUI acceptance*"))
          (let ((process-environment
                 (herdr-gui-acceptance--environment root core))
                (default-directory (file-name-as-directory root)))
            (setq process
                  (make-process
                   :name "herdr-gui-acceptance"
                   :buffer buffer
                   :command (list emacs
                                  "--init-directory" alita-directory
                                  "-l" probe)
                   :connection-type 'pipe
                   :noquery t)))
          (unless (herdr-gui-acceptance--wait process 60)
            (delete-process process)
            (ert-fail
             (format "GUI acceptance timed out\n%s"
                     (with-current-buffer buffer (buffer-string)))))
          (setq report (expand-file-name "report.txt" root))
          (if (file-readable-p report)
              (let ((text (with-temp-buffer
                            (insert-file-contents report)
                            (buffer-string))))
                (should (string-match-p "^status=PASS$" text))
                (should (string-match-p "^side-window-count=3$" text))
                (should (string-match-p "^slots=(0 1 2)$" text))
                (should (string-match-p "runtime-errors=nil" text))
                (should (string-match-p "app-error=nil" text))
                (should (string-match-p "Spaces" text))
                (should (string-match-p "GUI Acceptance" text))
                (should (string-match-p "Shell" text))
                (should (string-match-p "Settings" text)))
            (ert-fail
             (format "GUI acceptance produced no report\n%s"
                     (with-current-buffer buffer (buffer-string))))))
      (when (process-live-p process)
        (delete-process process))
      (when buffer
        (kill-buffer buffer))
      (let ((process-environment
             (herdr-core-test-apply-environment
              (plist-get core :variables) process-environment)))
        (herdr-core-test-stop-core (executable-find "hc") socket))
      ;; The macOS Core holder can outlive `server stop'; terminate only
      ;; the holder whose command line names this test's isolated socket.
      (when socket
        (let ((pattern (regexp-quote (file-name-directory socket))))
          (dolist (line (ignore-errors
                          (process-lines "ps" "-axo" "pid=,command=")))
            (when (and (string-match-p pattern line)
                       (string-match "\\`[[:space:]]*\\([0-9]+\\)" line))
              (ignore-errors
                (signal-process (string-to-number (match-string 1 line))
                                'SIGTERM))))))
      (when (file-directory-p root)
        (ignore-errors (delete-directory root t))))))

;;; herdr-gui-side-window-acceptance-tests.el ends here
