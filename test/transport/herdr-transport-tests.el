;;; herdr-transport-tests.el --- Transport codec and process tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the authoritative frame layout, Channel isolation, HELLO
;; compatibility, a real isolated Core and reader EOF cleanup.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-transport)
(require 'herdr-test-helper)

(defun herdr-test-transport--framed ()
  "Return a transport prepared to consume framed bytes without a process."
  (let ((transport (herdr-transport-create 'framed-test)))
    (setf (herdr-transport-state transport) 'connected
          (herdr-transport-phase transport) 'framed
          (herdr-transport-connection-generation transport) 1)
    transport))

(defun herdr-test-transport--hello
    (generation version methods)
  "Return a JSON HELLO result for GENERATION, VERSION and METHODS."
  `(("framed" . t)
    ("generation" . ,generation)
    ("version" . ,version)
    ("methods" . ,(vconcat methods))))

(defun herdr-test-transport--project-root ()
  "Return the project root inferred from the transport feature."
  (file-name-directory
   (directory-file-name
    (file-name-directory
     (directory-file-name
      (file-name-directory
       (locate-library "herdr-transport")))))))

(defun herdr-test-transport--set-env (environment name value)
  "Return ENVIRONMENT with variable NAME set to VALUE."
  (cons (concat name "=" value)
        (cl-delete-if
         (lambda (entry)
           (string-prefix-p (concat name "=") entry))
         environment)))

(defun herdr-test-transport--wait-for
    (predicate timeout description)
  "Wait for PREDICATE for TIMEOUT seconds or fail with DESCRIPTION."
  (let ((deadline (+ (float-time) timeout)))
    (while (and (not (funcall predicate))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall predicate))
    (message "%s" description)))

(ert-deftest herdr-test-transport-frame-fragments-merge-and-isolate ()
  "Split headers, merged frames and interleaved channels stay isolated."
  (let* ((transport (herdr-test-transport--framed))
         (frames-7 nil)
         (frames-9 nil)
         (frame-a (herdr-transport-frame-encode 7 0 "alpha"))
         (frame-b (herdr-transport-frame-encode 9 0 "bravo"))
         (frame-c (herdr-transport-frame-encode 7 1 (herdr-transport-u32le-bytes 5)))
         (wire (concat frame-a frame-b frame-c)))
    (herdr-transport-register-channel
     transport 9
     (lambda (_transport frame) (push frame frames-9))
     t)
    ;; Deliver Channel 7 before it has a handler.
    (herdr-transport-feed transport (substring wire 0 4))
    (herdr-transport-feed transport (substring wire 4 9))
    (herdr-transport-feed transport (substring wire 9 11))
    (herdr-transport-feed transport (substring wire 11 18))
    (should (= (herdr-transport-early-frame-count transport 7) 1))
    (should-not frames-7)
    ;; Finish several frames in one filter callback.
    (herdr-transport-feed transport (substring wire 18))
    (should (= 1 (length frames-9)))
    (should (equal "bravo" (plist-get (car frames-9) :payload)))
    (should (= (herdr-transport-early-frame-count transport 7) 2))
    (herdr-transport-register-channel
     transport 7
     (lambda (_transport frame) (push frame frames-7))
     t)
    (setq frames-7 (nreverse frames-7))
    (should (= 2 (length frames-7)))
    (should (equal '("alpha")
                   (mapcar (lambda (frame) (plist-get frame :payload))
                           (list (car frames-7)))))
    (should (equal '(0 1)
                   (mapcar (lambda (frame) (plist-get frame :kind))
                           frames-7)))
    (should (= 0 (herdr-transport-early-frame-count transport 7)))
    (should (= 9 (plist-get (car frames-9) :channel)))))

(ert-deftest herdr-test-transport-reentrant-feed-preserves-wire-order ()
  "A third pane callback can receive more bytes before it returns."
  (let* ((split (herdr-transport-frame-encode 7 0 "pane-3"))
         (output (herdr-transport-frame-encode 9 0 "main"))
         (tail (herdr-transport-frame-encode 7 0 "continued"))
         (wire (concat split output tail))
         (expected '((7 "pane-3") (9 "main") (7 "continued"))))
    (dolist (mode '(whole segmented nested))
      (dolist (cut (if (eq mode 'whole) (list (length tail))
                     (cons (1- (length tail)) (number-sequence 0 (- (length tail) 2)))))
        (ert-info ((format "delivery=%s tail bytes=%d" mode cut))
          (let* ((transport (herdr-test-transport--framed))
                 (prefix (substring tail 0 cut))
                 (nested (eq mode 'nested))
                 (seen nil)
                 (handler
                  (lambda (source frame)
                    (push (list (plist-get frame :channel)
                                (plist-get frame :payload)) seen)
                    (when nested
                      (setq nested nil)
                      (herdr-transport-feed source prefix)))))
            (dolist (channel '(7 9))
              (herdr-transport-register-channel transport channel handler t))
            (if (eq mode 'whole)
                (herdr-transport-feed transport wire)
              (herdr-transport-feed transport (concat split output))
              (when (eq mode 'segmented)
                (herdr-transport-feed transport prefix))
              (should (equal prefix (herdr-transport-receive-buffer transport)))
              (should (equal (reverse seen) (butlast expected)))
              (herdr-transport-feed transport (substring tail cut)))
            (should (equal (reverse seen) expected))
            (should (equal "" (herdr-transport-receive-buffer transport)))))))))

(ert-deftest herdr-test-transport-codec-validates-header-and-kinds ()
  "Codec stores the exact little-endian header and exposes every kind."
  (let* ((payload "hello\e[31m")
         (frame (herdr-transport-frame-encode 42 6 payload))
         (header
          (herdr-transport-frame-decode-header (substring frame 0 9))))
    (should (= 42 (nth 0 header)))
    (should (= 6 (nth 1 header)))
    (should (= (length payload) (nth 2 header)))
    (should (equal payload (substring frame 9)))
    (should (equal '(0 1 2 3 4 5 6 7)
                   (mapcar
                    (lambda (name)
                      (symbol-value name))
                    '(herdr-transport-frame-data
                      herdr-transport-frame-credit
                      herdr-transport-frame-close
                      herdr-transport-frame-resize
                      herdr-transport-frame-focus
                      herdr-transport-frame-facts
                      herdr-transport-frame-automatic-input
                      herdr-transport-frame-size-control))))
    (should-error
     (herdr-transport-frame-decode-header "short")
     :type 'herdr-transport-frame-error)))

(ert-deftest herdr-test-transport-hello-compatibility ()
  "HELLO enforces generation, minimum Core version and required methods."
  (let ((methods herdr-transport-required-methods))
    (should
     (equal
      (herdr-test-transport--hello 1 "hc 0.1.23" methods)
      (herdr-transport-validate-hello
       (herdr-test-transport--hello 1 "hc 0.1.23" methods))))
    (should-error
     (herdr-transport-validate-hello
      (herdr-test-transport--hello 2 "hc 9.0.0" methods))
     :type 'herdr-transport-newer-generation)
    (should-error
     (herdr-transport-validate-hello
      (herdr-test-transport--hello 1 "0.1.10" methods))
     :type 'herdr-transport-too-old)
    (should-error
     (herdr-transport-validate-hello
      (herdr-test-transport--hello
       1 "0.1.23" (butlast methods)))
     :type 'herdr-transport-missing-methods)))

(ert-deftest herdr-test-transport-local-port-seam-and-reconnect-generation ()
  "The injected port seam remains usable and increments generations."
  (let* ((transport (herdr-transport-create 'transport-1))
         (requests nil)
         (sent nil)
         (delivered nil)
         (request-port
          (lambda (_transport request) (setq requests request)))
         (send-port
          (lambda (_transport message) (setq sent message))))
    (should-error (herdr-transport-request transport 'early)
                  :type 'herdr-transport-state-error)
    (should (= (herdr-transport-connect
                transport request-port send-port)
               1))
    (herdr-transport-connected transport)
    (herdr-transport-request transport '(:method ping))
    (herdr-transport-send transport '(:frame hello))
    (herdr-transport-set-callback
     transport 'message
     (lambda (_transport value) (setq delivered value)))
    (herdr-transport-deliver transport 'message '(:event payload))
    (should (equal requests '(:method ping)))
    (should (equal sent '(:frame hello)))
    (should (equal delivered '(:event payload)))
    (herdr-transport-lost transport 'reader-eof)
    (should (eq (herdr-transport-state transport) 'lost))
    (should (= (herdr-transport-connect
                transport request-port send-port)
               2))
    (should (equal '(1 1)
                   (list (herdr-transport-retry-delay 100)
                         (herdr-transport-retry-delay 0 t))))
    (should (= 5 (herdr-transport-retry-delay 100 t)))))

(ert-deftest herdr-test-transport-rpc-error-and-timeout-cleanup ()
  "Channel 0 errors are associated by id and timeout leaves no pending entry."
  (let ((transport (herdr-transport-create 'rpc-error)))
    (setf (herdr-transport-state transport) 'connected
          (herdr-transport-connection-generation transport) 1)
    (let ((request
           (herdr-transport--request-make
            :id 1 :status 'pending)))
      (puthash 1 request
               (herdr-transport-pending-requests transport))
      (herdr-transport--handle-channel-zero
       transport
       "{\"jsonrpc\":\"2.0\",\"id\":1,\"error\":{\"message\":\"boom\"}}")
      (should (eq (herdr-transport-request-status request) 'error))
      (should-error
       (herdr-transport-await-request transport request 0.1)
       :type 'herdr-transport-rpc-error)
      (should (= 0 (herdr-transport-pending-count transport))))
    (let ((request
           (herdr-transport--request-make
            :id 2 :status 'pending)))
      (puthash 2 request
               (herdr-transport-pending-requests transport))
      (should-error
       (herdr-transport-await-request transport request 0.01)
       :type 'herdr-transport-request-timeout)
      (should (eq (herdr-transport-request-status request) 'timeout))
      (should (= 0 (herdr-transport-pending-count transport))))))

(defun herdr-test-transport--fake-hc ()
  "Return the platform-specific fake hc executable."
  (expand-file-name
   (if (eq system-type 'windows-nt)
       "test/fixtures/fake-hc-connect.cmd"
     "test/fixtures/fake-hc-connect.sh")
   (herdr-test-transport--project-root)))

(ert-deftest herdr-test-transport-sync-stall-retired-process ()
  "Late data and EOF from a retired process cannot affect the new stream."
  (let ((fake (herdr-test-transport--fake-hc))
        (transport (herdr-transport-create 'retired)))
    (unwind-protect
        (progn
          (herdr-transport-start transport :hc-path fake :timeout 3)
          (let* ((old (herdr-transport-process transport))
                 (filter (process-filter old))
                 (sentinel (process-sentinel old)))
            (herdr-transport-stop transport)
            (herdr-transport-start transport :hc-path fake :timeout 3)
            (funcall filter old "late")
            (should (string-empty-p (herdr-transport-receive-buffer transport)))
            (funcall sentinel old "finished\n")
            (should (eq 'connected (herdr-transport-state transport)))))
      (herdr-transport-stop transport))))

(ert-deftest herdr-test-transport-reader-eof-fails-request-and-streams ()
  "Reader EOF fails pending requests, marks loss and notifies every stream."
  (let* ((fake (herdr-test-transport--fake-hc))
         (transport (herdr-transport-create 'eof-test))
         (closed-events nil)
         (lost-frames nil)
         (request nil))
    (unwind-protect
        (progn
          (herdr-transport-set-callback
           transport 'closed
           (lambda (_transport value) (push value closed-events)))
          ;; Emacs may abbreviate a directory below HOME as "~/...".
          ;; `make-process' requires the working directory to be expanded.
          (let ((default-directory "~/"))
            (herdr-transport-start transport :hc-path fake :timeout 3))
          (should (eq (herdr-transport-phase transport) 'framed))
          (should (= 1 (herdr-transport-core-generation transport)))
          (should (memq transport
                        herdr-transport--live-transports))
          (should (memq #'herdr-transport--cleanup-all
                        kill-emacs-hook))
          (herdr-transport-register-channel
           transport 7
           (lambda (_transport frame)
             (when (eq (plist-get frame :kind-name) 'lost)
               (push frame lost-frames)))
           t)
          (setq request
                (herdr-transport-request-async
                 transport "server.status" nil))
          (should (eq (herdr-transport-request-status request) 'pending))
          (herdr-test-transport--wait-for
           (lambda () (eq (herdr-transport-state transport) 'lost))
           3 "fake reader reached EOF")
          (should (eq (herdr-transport-request-status request) 'error))
          (should (= 1 (length lost-frames)))
          (should (= 1 (length closed-events)))
          (should-error
           (herdr-transport-await-request transport request 0.1)
           :type 'herdr-transport-lost)
          (should (= 0 (herdr-transport-pending-count transport)))
          (herdr-transport-reconnect transport)
          (should (eq (herdr-transport-state transport) 'connected))
          (should (= 2 (herdr-transport-connection-generation transport)))
          (herdr-transport-stop transport)
          (should (eq (herdr-transport-state transport) 'disconnected))
          (should-not (herdr-transport-process transport))
          (should-not (memq transport
                            herdr-transport--live-transports)))
      (herdr-transport-stop transport))))

(ert-deftest herdr-test-transport-real-isolated-core-status ()
  "Connect to an isolated Core, negotiate framing and call server.status."
  (skip-unless (executable-find "hc"))
  (let* ((hc (executable-find "hc"))
         (root (make-temp-file "herdr-m1-transport-" t))
         (session (format "test-transport-%d-%d"
                          (emacs-pid)
                          (random 1000000)))
         (socket
          (format "/tmp/herdr-m1-transport-%d-%d.sock"
                  (emacs-pid)
                  (random 1000000)))
         (home (expand-file-name "home" root))
         (xdg-config (expand-file-name "xdg/config" root))
         (xdg-data (expand-file-name "xdg/data" root))
         (xdg-state (expand-file-name "xdg/state" root))
         (xdg-cache (expand-file-name "xdg/cache" root))
         (xdg-runtime (expand-file-name "xdg/runtime" root))
         (config-dir
          (expand-file-name "herdr-core" xdg-config))
         (fixture-config
          (expand-file-name
           "test/fixtures/hc-config.toml"
           (herdr-test-transport--project-root)))
         (environment process-environment)
         (transport (herdr-transport-create 'real-core)))
    (dolist (directory
             (list home xdg-config xdg-data xdg-state
                   xdg-cache xdg-runtime config-dir))
      (make-directory directory t))
    (set-file-modes xdg-runtime #o700)
    (copy-file fixture-config
               (expand-file-name "config.toml" config-dir))
    (setq environment
          (herdr-test-transport--set-env
           environment "HC_SESSION" session))
    (setq environment
          (herdr-test-transport--set-env
           environment "HC_SOCKET" socket))
    (setq environment
          (herdr-test-transport--set-env
           environment "HOME" home))
    (setq environment
          (herdr-test-transport--set-env
           environment "XDG_CONFIG_HOME" xdg-config))
    (setq environment
          (herdr-test-transport--set-env
           environment "XDG_DATA_HOME" xdg-data))
    (setq environment
          (herdr-test-transport--set-env
           environment "XDG_STATE_HOME" xdg-state))
    (setq environment
          (herdr-test-transport--set-env
           environment "XDG_CACHE_HOME" xdg-cache))
    (setq environment
          (herdr-test-transport--set-env
           environment "XDG_RUNTIME_DIR" xdg-runtime))
    (setq environment
          (herdr-test-transport--set-env
           environment "HC_LAUNCHD_DIRECT" "1"))
    (setq environment
          (herdr-test-transport--set-env
           environment "SHELL" "/bin/sh"))
    (let ((process-environment environment))
      (unwind-protect
          (progn
            (herdr-transport-start transport :hc-path hc :timeout 20)
            (should (eq (herdr-transport-phase transport) 'framed))
            (should (eq (herdr-transport-state transport) 'connected))
            (should (= 1 (herdr-transport-core-generation transport)))
            (should (equal herdr-transport-api-generation
                           (herdr-transport-json-get
                            (herdr-transport-hello transport)
                            "generation")))
            (let* ((status
                    (herdr-transport-call
                     transport "server.status" nil 10))
                   (version
                    (herdr-transport-json-get status "version"))
                   (pid (herdr-transport-json-get status "pid")))
              (should (stringp version))
              (should (integerp pid))
              (should (> pid 0))
              (message "isolated Core %s pid=%s socket=%s"
                       version pid socket))
            (ignore-errors
              (herdr-transport-call
               transport "server.stop" nil 5)))
        (herdr-transport-stop transport)
        (ignore-errors
          (call-process
           hc nil nil nil "server" "stop" "--json"))
        (when (file-exists-p socket)
          (ignore-errors (delete-file socket)))
        (when (file-directory-p root)
          (ignore-errors (delete-directory root t)))))))

;;; herdr-transport-tests.el ends here
