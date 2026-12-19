;;; herdr-core-test-env.el --- Isolated real Core test environment -*- lexical-binding: t; -*-

;;; Commentary:

;; Shared harness for tests that need a *real* Herdr Core without touching
;; the user's Core, socket, HOME or XDG directories.  Every path lives under
;; a throwaway ROOT; `hc connect' is pointed at it through HC_SESSION /
;; HC_SOCKET / XDG_* variables.
;;
;; The helpers cover the parts every such test repeats:
;;
;;   `herdr-core-test-prepare-environment'  directories, config and variables
;;   `herdr-core-test-apply-environment'    install the variables
;;   `herdr-core-test-set-env'              set one variable in a list
;;   `herdr-core-test-wait'                 poll until a predicate holds
;;   `herdr-core-test-log-matches-p'        assert on the probe's JSONL log
;;   `herdr-core-test-stop-core'            stop the isolated Core and socket
;;
;; `herdr-core-test-probe-script' is the deterministic PTY program the
;; terminal tests run inside the isolated Core.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'json)

(defconst herdr-core-test--fixture-directory
  (file-name-directory
   (expand-file-name (or load-file-name buffer-file-name)))
  "Directory holding this fixture and the shared probe program.")

(defconst herdr-core-test-probe-script
  (expand-file-name "herdr-terminal-probe.py"
                    herdr-core-test--fixture-directory)
  "Deterministic PTY probe run inside an isolated Core.")

(defconst herdr-core-test-config-file
  (expand-file-name "hc-config.toml" herdr-core-test--fixture-directory)
  "Core config copied into the isolated XDG config directory.")

(defconst herdr-refresh-source
  (expand-file-name "herdr-refresh-source.py" herdr-core-test--fixture-directory))

(defun herdr-core-test-pane-addresses ()
  "Return current Pane Host addresses."
  (mapcar (lambda (window)
            (plist-get (herdr-layout-pane-host-window-terminal-key window) :address))
          (herdr-layout-pane-host-windows)))

(defun herdr-core-test-start-pulses (app main &optional mark-live)
  "Start continuous numbered output on APP's MAIN terminal.
MARK-LIVE prefixes each live pulse with a nonprinting NUL."
  (herdr-app-send-terminal-input
   app main (format "stty -echo; %s %s echo%s; stty echo\r"
                    (shell-quote-argument (executable-find "python3"))
                    (shell-quote-argument herdr-refresh-source)
                    (if mark-live " mark-live" ""))
   'user))

(defun herdr-core-test-check-pulse-feed (before after)
  "Verify main Engine bytes BEFORE loss and AFTER reattach, if any.
Return the probe total.  Only the first paint may overlap BEFORE.
The first marked live pulse ends the paint regardless of cursor encoding."
  (cl-labels ((numbers (text)
                (let ((pos 0) result)
                  (while (string-match "pulse\\([0-9]+\\)" text pos)
                    (push (string-to-number (match-string 1 text)) result)
                    (setq pos (match-end 0)))
                  (nreverse result))))
    (let* ((first (numbers before))
           (count (length first))
           (stream (or after before)))
      (should (> count 0))
      (should (equal first (number-sequence 1 count)))
      (should (string-match "total\\([0-9]+\\)!" stream))
      (let ((total (string-to-number (match-string 1 stream))))
        (if (not after)
            (should (= total count))
          (should (string-match "\0pulse" after))
          (let* ((boundary (match-beginning 0))
                 (screen (numbers (substring after 0 boundary)))
                 (live (numbers (substring after boundary)))
                 (last-painted (car (last screen))))
            (should screen)
            (should (<= 1 (car screen) (1+ count)))
            (should (>= last-painted count))
            (should (equal screen (number-sequence (car screen) last-painted)))
            (should live)
            (should (equal live (number-sequence (1+ last-painted) total)))
            (message "Engine pulses before=%s snapshot=%S live=%S" count screen live)))
        total))))

(defun herdr-core-test-finish-pulses (app main read-output)
  "Stop APP's MAIN probe and check READ-OUTPUT against its final count."
  (herdr-app-send-terminal-input app main "stop\r" 'user)
  (herdr-core-test-wait
   (lambda () (string-match-p "total[0-9]+!" (funcall read-output)))
   5 "main output count")
  (let ((text (funcall read-output)))
    (with-temp-buffer
      (insert text)
      (should (re-search-backward "total\\([0-9]+\\)!" nil t))
      (let ((total (string-to-number (match-string 1))))
        (should (> total 0))
        (should (re-search-backward "pulse\\([0-9]+\\)" nil t))
        (should (= total (string-to-number (match-string 1))))
        total))))

(defun herdr-core-test-set-env (environment name value)
  "Return ENVIRONMENT with NAME set to VALUE."
  (cons (concat name "=" value)
        (cl-delete-if
         (lambda (entry)
           (string-prefix-p (concat name "=") entry))
         environment)))

(defun herdr-core-test-apply-environment (variables &optional environment)
  "Return ENVIRONMENT with every (NAME . VALUE) in VARIABLES applied."
  (let ((result (or environment process-environment)))
    (dolist (variable variables result)
      (setq result
            (herdr-core-test-set-env
             result (car variable) (cdr variable))))))

(defun herdr-core-test-wait (predicate timeout description)
  "Wait for PREDICATE for TIMEOUT seconds, then assert DESCRIPTION."
  (let ((deadline (+ (float-time) timeout)))
    (while (and (not (funcall predicate))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (unless (funcall predicate)
      (ert-fail (format "Timed out: %s" description)))))

(cl-defun herdr-core-test-prepare-environment
    (&key root session socket log)
  "Create an isolated Core environment under ROOT for SESSION and SOCKET.
LOG defaults to `program.jsonl' under ROOT.  Return a plist with
`:root', `:session', `:socket', `:log', `:directories' and `:variables'.
`:variables' is an alist suitable for `herdr-core-test-apply-environment'."
  (let* ((root (file-name-as-directory (expand-file-name root)))
         (log (or log (expand-file-name "program.jsonl" root)))
         (home (expand-file-name "home" root))
         (xdg-config (expand-file-name "xdg/config" root))
         (xdg-data (expand-file-name "xdg/data" root))
         (xdg-state (expand-file-name "xdg/state" root))
         (xdg-cache (expand-file-name "xdg/cache" root))
         (xdg-runtime (expand-file-name "xdg/runtime" root))
         (config-directory (expand-file-name "herdr-core" xdg-config))
         (directories (list home xdg-config xdg-data xdg-state
                            xdg-cache xdg-runtime config-directory)))
    (dolist (directory directories)
      (make-directory directory t))
    (set-file-modes xdg-runtime #o700)
    (copy-file herdr-core-test-config-file
               (expand-file-name "config.toml" config-directory)
               t)
    (list :root root
          :session session
          :socket socket
          :log log
          :directories directories
          :config-directory config-directory
          :variables
          `(("HC_SESSION" . ,session)
            ("HC_SOCKET" . ,socket)
            ("HOME" . ,home)
            ("XDG_CONFIG_HOME" . ,xdg-config)
            ("XDG_DATA_HOME" . ,xdg-data)
            ("XDG_STATE_HOME" . ,xdg-state)
            ("XDG_CACHE_HOME" . ,xdg-cache)
            ("XDG_RUNTIME_DIR" . ,xdg-runtime)
            ("HC_LAUNCHD_DIRECT" . "1")
            ("SHELL" . "/bin/sh")
            ("HERDR_E2E_LOG" . ,log)))))

(defun herdr-core-test-log-text (log-path)
  "Return the text of the probe LOG-PATH, or nil when it does not exist."
  (when (file-readable-p log-path)
    (with-temp-buffer
      (insert-file-contents log-path)
      (buffer-substring-no-properties (point-min) (point-max)))))

(defun herdr-core-test-log-matches-p (log-path regexp)
  "Return non-nil when the probe log at LOG-PATH matches REGEXP."
  (let ((text (herdr-core-test-log-text log-path)))
    (and text (string-match-p regexp text))))

(defun herdr-core-test-log-input-matches-p (log-path text)
  "Return non-nil when the probe log at LOG-PATH records input TEXT.
TEXT is matched as a JSON string body, so callers pass plain text."
  (herdr-core-test-log-matches-p
   log-path
   (concat "\"event\": \"input\"[^}]*\"text\": "
           (regexp-quote (json-encode text)))))

(defun herdr-core-test-stop-core (hc socket)
  "Stop the isolated Core started through HC and remove SOCKET.
Missing executables and already-dead Core instances are ignored: this runs
in cleanup paths where the original test failure matters more."
  (when (and hc (executable-find hc))
    (ignore-errors (call-process hc nil nil nil "server" "stop" "--json")))
  (when (and socket (file-exists-p socket))
    (ignore-errors (delete-file socket))))

(provide 'herdr-core-test-env)

;;; herdr-core-test-env.el ends here
