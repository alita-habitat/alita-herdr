;;; herdr-app-integration-tests.el --- Composition-root integration tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Wire Transport, Session, Bridge and terminal data plane through the app.
;; The final test uses an isolated real Core and the fixed Ghostel module.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'herdr-app)
(require 'herdr-ghostel-compat)
(require 'herdr-test-helper)
(require 'herdr-ghostel-test-env)
(require 'herdr-core-test-env)
(require 'herdr-refresh-benchmark)

(declare-function ghostel--commit-frame "ghostel" (buffer))
(declare-function herdr-ghostel-display-configured-p
                  "herdr-ghostel-display" (&optional buffer-or-name))
(declare-function herdr-ghostel-display-buffer-state
                  "herdr-ghostel-display" (&optional buffer-or-name))

(defun herdr-test-app--set-connected-transport (app)
  "Prepare APP's local transport record as connected generation 1."
  (let ((transport (herdr-app-transport app)))
    (setf (herdr-transport-state transport) 'connected
          (herdr-transport-phase transport) 'framed
          (herdr-transport-connection-generation transport) 1
          (herdr-transport-hello transport)
          '(("features" . ["automatic_input" "resize_notifications"])))
    transport))

(defun herdr-test-app--terminal-snapshot ()
  "Return a Session snapshot containing terminal t1."
  '(("seq" . 1)
    ("terminals" . [(
      ("address" . "t1")
      ("identity" . "t1")
      ("state" . "live")
      ("cwd" . "/tmp")
      ("cols" . 80)
      ("rows" . 24))])))

(defun herdr-test-app--set-session-core (session &optional id)
  "Set SESSION to an isolated stable Core identity ID."
  (herdr-session-set-core
   session (or id "core-app-test") "app-test"))

(defun herdr-test-app--ready-app (app &optional terminal-address)
  "Prepare APP as a ready generation-1 Session with optional terminal."
  (let* ((transport (herdr-test-app--set-connected-transport app))
         (session (herdr-app-session app)))
    (herdr-session-set-core session "core-app-test" "app-test")
    (setf (herdr-session-state session) 'ready
          (herdr-session-subscribed session) t
          (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1
          (herdr-session-snapshot-count session) 1)
    (when terminal-address
      (let* ((snapshot
              `(("address" . ,terminal-address)
                ("state" . "live")
                ("pid" . 4242)
                ("cwd" . "/tmp")
                ("title" . "initial")
                ("created_ms" . 1)))
             (terminal
              (herdr-session--snapshot-terminal
               session snapshot 1)))
        (herdr-session--index-terminal session terminal)
        (herdr-session--refresh-model session)))
    transport))

(defun herdr-test-app--engine-adapter ()
  "Return a lightweight live Terminal Engine adapter."
  (list
   :create (lambda (_engine) '(:buffer nil))
   :feed (lambda (&rest _arguments) nil)
   :send (lambda (&rest _arguments) nil)
   :resize (lambda (&rest _arguments) nil)
   :close (lambda (&rest _arguments) nil)))

(defun herdr-test-app--lost-attachment (app terminal-id)
  "Create and return APP's lost attachment for TERMINAL-ID."
  (cl-letf
      (((symbol-function 'herdr-transport-call)
        (lambda (&rest _arguments)
          '(("channel" . 17)
            ("automatic_input" . t)
            ("resize_notifications" . t))))
       ((symbol-function 'herdr-transport-register-channel)
        (lambda (&rest _arguments) nil))
       ((symbol-function 'herdr-transport-unregister-channel)
        (lambda (&rest _arguments) nil)))
    (let* ((attachment
            (herdr-app-attach-terminal
             app terminal-id
             :engine-adapter
             (herdr-test-app--engine-adapter)))
           (bridge
            (herdr-app-attachment-bridge attachment)))
      (herdr-terminal-bridge-lost
       bridge
       (herdr-app-attachment-epoch attachment)
       "test loss")
      (setf (herdr-app-attachment-channel attachment) nil)
      (herdr-app-unbind-binding
       (herdr-app-runtime app)
       'bridge-lifecycle terminal-id)
      attachment)))

(defun herdr-test-app--wait (predicate timeout description)
  "Wait for PREDICATE for TIMEOUT seconds, then assert DESCRIPTION."
  (herdr-core-test-wait predicate timeout description))

(defun herdr-test-app--set-env (environment name value)
  "Return ENVIRONMENT with NAME set to VALUE."
  (herdr-core-test-set-env environment name value))

(defun herdr-test-app--screen (engine)
  "Return ENGINE's committed terminal screen text."
  (let ((buffer (herdr-terminal-engine-owned-buffer engine)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (fboundp 'ghostel--commit-frame)
          (ignore-errors (ghostel--commit-frame (current-buffer))))
        (buffer-substring-no-properties (point-min) (point-max))))))

(defun herdr-test-app--write-bytes (file bytes)
  "Write BYTES to FILE without any text conversion."
  (let ((coding-system-for-write 'binary))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert bytes)
      (write-region (point-min) (point-max) file nil 'silent))))

(defun herdr-test-app--read-bytes (file)
  "Return FILE's bytes without any text conversion."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(ert-deftest herdr-test-app-session-notification-binding ()
  "Session descriptors are completed and routed through Runtime to Layout."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (session (herdr-app-session app))
             (layout (herdr-app-layout app)))
        (herdr-session-apply-snapshot
         session
         (progn
           (herdr-test-app--set-session-core session)
           (herdr-test-app--terminal-snapshot)))
        (should (> (herdr-app-notification-count app) 0))
        (should (eq (plist-get (herdr-layout-last-event layout) :type)
                    'session/notification))
        (should (herdr-layout-effects-enabled-p layout))
        (should (eq (herdr-layout-terminal-state layout "t1") 'live))
        (should (equal (herdr-layout-terminal-cwd layout "t1")
                       (expand-file-name "/tmp/")))
        (herdr-session-apply-snapshot
         session
         '(("seq" . 2)
           ("terminals" . [(
             ("address" . "t2")
             ("identity" . "t2")
             ("state" . "live")
             ("cwd" . "/var/tmp")
             ("cols" . 90)
             ("rows" . 30))]))
         t)
        (should (eq (herdr-layout-terminal-state layout "t2") 'live))
        (should-not (herdr-layout-terminal-state layout "t1"))
        (should-not (herdr-runtime-errors
                     (herdr-app-runtime app))))
    (herdr-app-stop)))

(ert-deftest herdr-test-app-document-request-reply-wiring ()
  "App sends typed doc.get and routes its Runtime reply into Session."
  (unwind-protect
      (let* ((app (herdr-app-start 'doc-session 'doc-layout))
             (session (herdr-app-session app))
             (layout (herdr-app-layout app))
             (runtime (herdr-app-runtime app))
             (transport (herdr-app-transport app))
             (requests nil))
        (herdr-test-app--set-connected-transport app)
        (setf (herdr-transport-hello transport)
              '(("generation" . 1)
                ("core" . (("id" . "core-app-test")
                           ("name" . "app-test")))))
        (herdr-session-set-core
         session "core-app-test" "app-test")
        (herdr-app-install-binding
         runtime 'transport-message 1 1)
        (cl-letf
            (((symbol-function
               'herdr-transport-request-async)
              (lambda (_transport method params)
                (push (list method params) requests)
                '(:id 42))))
          (herdr-session-apply-snapshot
           session (herdr-test-app--terminal-snapshot))
          (should (= 1 (length requests)))
          (should (equal "doc.get"
                         (car (car requests))))
          (herdr-app--transport-callback
           app 'transport-message transport
           (list
            :generation 1
            :reply
            '((jsonrpc . "2.0")
              (id . 42)
              (result
               ("value" . (("spaces" . [])))
               ("version" . 3)))))
          (herdr-runtime-drain runtime))
        (let ((slot
               (herdr-session-document
                session nil "herdr-app")))
          (should (eq (herdr-session-app-document-status slot)
                      'ready))
          (should (= 3
                     (herdr-session-app-document-version slot)))
          (should
           (herdr-session--document-shared-model
            session slot))
          (should (= 1
                     (length
                      (plist-get
                       (herdr-layout-ui-projection
                        (herdr-layout--state layout))
                       :documents))))
          (let ((document
                 (car
                  (plist-get
                   (herdr-layout-ui-projection
                    (herdr-layout--state layout))
                   :documents))))
            (should (= 3 (plist-get document :version)))
            (should (eq (plist-get document :status)
                        'ready))
            (should (plist-get document :shared-model)))
          (should-not
           (herdr-runtime-errors runtime))))
    (herdr-app-stop)))

(ert-deftest herdr-test-app-unknown-event-resync-port ()
  "App converts Session degradation into immediate resubscribe without a timer."
  (unwind-protect
      (let* ((app (herdr-app-start 'resync-session 'resync-layout))
             (session (herdr-app-session app))
             (transport (herdr-app-transport app))
             (lifecycle-timer
              (herdr-app-lifecycle-timer app))
             (reconnects nil))
        (herdr-test-app--set-connected-transport app)
        (setf (herdr-session-connection-generation session) 1
              (herdr-session-subscription-epoch session) 1
              (herdr-session-subscription-params session) nil
              (herdr-session-subscription-timeout session) 5
              (herdr-session-snapshot-count session) 1)
        (cl-letf
            (((symbol-function 'herdr-session-reconnect)
              (lambda (_session current-transport params timeout)
                (push
                 (list current-transport params timeout)
                 reconnects)
                (signal
                 'herdr-transport-rpc-error
                 '((("message" . "simulated resync failure")))))))
          (herdr-session-handle-notification
           session
           '(("method" . "event")
             ("params" . (("seq" . 1)
                          ("type" . "future-event")
                          ("terminal" . "t1")
                          ("data" . (("future" . t))))))
           '(:connection-generation 1
             :subscription-epoch 1)))
        (should (= 1 (length reconnects)))
        (should (eq (nth 0 (car reconnects)) transport))
        (should (eq (herdr-session-state session) 'degraded))
        (should (herdr-session-resync-pending session))
        (should
         (eq lifecycle-timer
             (herdr-app-lifecycle-timer app)))
        (should-not (herdr-runtime-errors
                     (herdr-app-runtime app))))
    (herdr-app-stop)))

(ert-deftest herdr-test-app-missed-queued-events-in-one-runtime-drain ()
  "A missed replacement invalidates queued older events in the same drain."
  (unwind-protect
      (let* ((app (herdr-app-start 'drain-session 'drain-layout))
             (session (herdr-app-session app))
             (layout (herdr-app-layout app))
             (runtime (herdr-app-runtime app))
             (events
              (list
               (herdr-event-create
                :event-id
                (herdr-runtime-allocate-event-id runtime)
                :type 'transport/message
                :source 'transport
                :session-id 'drain-session
                :payload
                '((method . "missed")
                  (params
                   ("seq" . 10)
                   ("terminals" . [(("address" . "t9")
                                    ("state" . "live")
                                    ("pid" . 9)
                                    ("cwd" . "/nine")
                                    ("created_ms" . 9))])))
                :context '(:connection-generation 1
                           :subscription-epoch 1))
               (herdr-event-create
                :event-id
                (herdr-runtime-allocate-event-id runtime)
                :type 'transport/message
                :source 'transport
                :session-id 'drain-session
                :payload
                '((method . "event")
                  (params
                   ("seq" . 9)
                   ("type" . "title")
                   ("terminal" . "t9")
                   ("data" . (("title" . "old")))))
                :context '(:connection-generation 1
                           :subscription-epoch 1)))))
        (herdr-test-app--set-connected-transport app)
        (herdr-session-set-core session "core-app-test" "app-test")
        (setf (herdr-session-connection-generation session) 1
              (herdr-session-subscription-epoch session) 1)
        (herdr-app-install-binding runtime 'transport-message 1 1)
        (cl-letf
            (((symbol-function 'herdr-transport-request-async)
              (lambda (&rest _arguments) nil)))
          (dolist (event events)
            (herdr-app-dispatch-binding
             runtime 'transport-message event 1 1))
          (herdr-runtime-drain runtime))
        (should (= 10 (herdr-session-seq session)))
        (should (herdr-session-terminal session "t9"))
        (should (= 1 (herdr-session-stale-count session)))
        (should (eq (herdr-layout-terminal-state layout "t9")
                    'live))
        (should-not (herdr-runtime-errors runtime)))
    (herdr-app-stop)))

(ert-deftest herdr-test-app-layout-watch-and-mode-lifecycle ()
  "App shows the existing file tree and releases only its Layout state."
  :tags '(file-tree)
  (herdr-test--require-file-tree)
  (let* ((root (make-temp-file "herdr-app-layout-" t))
         (file (expand-file-name "user-file.txt" root))
         (frame (selected-frame))
         app
         file-buffer
         tree-window
         stopped)
    (with-temp-file file
      (insert "user-owned"))
    (unwind-protect
        (progn
          (setq app (herdr-app-start 'layout-session 'layout-app)
                file-buffer (find-file-noselect file))
          (should (herdr-layout-frame-mode-active-p frame))
          (should (eq (plist-get (herdr-layout-last-event
                                  (herdr-app-layout app))
                                :type)
                      'layout/focus))
          (let ((tree-buffer (herdr-app-show-tree app root)))
            (should (buffer-live-p tree-buffer))
            (setq tree-window (get-buffer-window tree-buffer frame)))
          (should (window-live-p tree-window))
          (should (eq (selected-window) tree-window))
          (should
           (equal "*File Tree*"
                  (buffer-name (window-buffer tree-window))))
          (should-not
           (herdr-app--active-bindings-for-id
            (herdr-app-runtime app) 'layout-file-notify
            (herdr-app--layout-watch-scope app)))
          (herdr-app-hide-tree app)
          (should-not (window-live-p tree-window))
          (should-not
           (herdr-app--active-bindings-for-id
            (herdr-app-runtime app) 'layout-file-notify
            (herdr-app--layout-watch-scope app)))
          (herdr-app-close-tree app)
          (herdr-app-stop)
          (setq stopped t)
          (should (buffer-live-p file-buffer))
          (should-not (herdr-layout-frame-mode-active-p frame))
          (should-not alita-herdr-layout-mode))
      (unless stopped
        (ignore-errors (herdr-app-stop)))
      (when (buffer-live-p file-buffer)
        (kill-buffer file-buffer))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest herdr-test-app-all-command-local-effects ()
  "Commands submit typed intents and App executes all seven local effects."
  :tags '(file-tree)
  (herdr-test--require-file-tree)
  (let* ((root (make-temp-file "herdr-command-effects-" t))
         (file (expand-file-name "command.md" root))
         (frame (selected-frame))
         app
         layout
         terminal-buffer
         opened-buffer)
    (with-temp-file file
      (insert "# command"))
    (unwind-protect
        (progn
          (setq app (herdr-app-start 'command-session 'command-layout)
                layout (herdr-app-layout app)
                terminal-buffer
                (get-buffer-create " *Herdr command terminal*"))
          (with-current-buffer terminal-buffer
            (fundamental-mode))
          (herdr-layout-bind-terminal-buffer
           layout "command-t1" terminal-buffer)
          (switch-to-buffer terminal-buffer)
          (herdr-layout-register-window layout (selected-window) frame)
          (should (member "command-t1"
                          (herdr-app-terminal-candidates app)))

          (herdr-commands-submit 'herdr-toggle-file-tree)
          (should (herdr-app--layout-visible-p app))
          (herdr-commands-submit 'herdr-pin)
          (should (eq (herdr-layout-tree-follow-mode layout) 'pinned))
          (herdr-commands-submit 'herdr-follow)
          (should (eq (herdr-layout-tree-follow-mode layout) 'follow))
          (alita-herdr-select-terminal)
          (should-not (herdr-runtime-errors
                       (herdr-app-runtime app)))

          (herdr-commands-submit
           'herdr-open-file-at-point
           (list :path file :kind 'file)
           nil '(:source file :origin path))
          (setq opened-buffer (get-file-buffer file))
          (should (buffer-live-p opened-buffer))

          (herdr-commands-submit 'herdr-disable-layout-mode)
          (should-not (herdr-layout-frame-mode-active-p frame))
          (herdr-commands-submit 'herdr-enable-layout-mode)
          (should (herdr-layout-frame-mode-active-p frame))
          (should-not (herdr-runtime-errors
                       (herdr-app-runtime app))))
      (herdr-app-stop)
      (should-not herdr-commands-terminal-candidates-function)
      (when (buffer-live-p opened-buffer)
        (kill-buffer opened-buffer))
      (when (buffer-live-p terminal-buffer)
        (kill-buffer terminal-buffer))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest herdr-test-app-owns-one-lifecycle-timer ()
  "App start schedules exactly one repeating supervisor timer."
  (let ((scheduled nil)
        (app nil))
    (unwind-protect
        (cl-letf
            (((symbol-function 'run-at-time)
              (lambda (delay repeat function &rest arguments)
                (push
                 (list delay repeat function arguments)
                 scheduled)
                nil)))
          (setq app
                (herdr-app-start
                 'lifecycle-session 'lifecycle-layout))
          (herdr-app--start-lifecycle-supervisor app)
          (should (= 1 (length scheduled)))
          (should
           (= herdr-app-lifecycle-interval
              (nth 0 (car scheduled))))
          (should
           (= herdr-app-lifecycle-interval
              (nth 1 (car scheduled))))
          (should
           (eq #'herdr-app-lifecycle-tick
               (nth 2 (car scheduled))))
          (should (eq app
                      (car (nth 3 (car scheduled))))))
      (when (and app (herdr-app-active-p))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-subscription-single-flight ()
  "Reentrant subscription requests share one in-flight execution."
  (let ((app (herdr-app-start
              'single-flight-session
              'single-flight-layout)))
    (unwind-protect
        (let* ((transport
                (herdr-test-app--set-connected-transport app))
               (calls 0)
               (overlap nil))
          (cl-letf
              (((symbol-function 'herdr-session-subscribe)
                (lambda (current-session _transport _params _timeout)
                  (setq calls (1+ calls))
                  (when (> calls 1)
                    (setq overlap t))
                  (should
                   (herdr-app-subscription-in-flight app))
                  (herdr-app-subscribe-if-needed
                   app :force t)
                  (setf
                   (herdr-session-subscribed current-session) t
                   (herdr-session-state current-session) 'ready)
                  '(:channel 1))))
            (should
             (herdr-app-subscribe-if-needed app :force t))
            (should (= 1 calls))
            (should-not overlap)
            (should-not
             (herdr-app-subscription-in-flight app)))
          (should (eq (herdr-transport-state transport) 'connected)))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-subscription-failure-delegates-session-owner ()
  "App records its error and delegates all Session cleanup to one entry."
  (let ((app (herdr-app-start
              'owner-failure-session
              'owner-failure-layout))
        (owner-calls 0))
    (unwind-protect
        (let* ((session (herdr-app-session app))
               (owner-entry
                (symbol-function
                 'herdr-session-mark-subscription-failure)))
          (herdr-test-app--set-connected-transport app)
          (setf (herdr-session-snapshot-count session) 1
                (herdr-session-state session) 'ready
                (herdr-session-subscribed session) t
                (herdr-session-event-channel session) 77
                (herdr-session-event-buffer session) "stale")
          (cl-letf
              (((symbol-function 'herdr-session-reconnect)
                (lambda (&rest _arguments)
                  (signal
                   'herdr-transport-rpc-error
                   '((("message"
                       . "simulated subscription failure"))))))
               ((symbol-function
                 'herdr-session-mark-subscription-failure)
                (lambda (current-session err)
                  (setq owner-calls (1+ owner-calls))
                  (funcall owner-entry current-session err))))
            (should-not
             (herdr-app-subscribe-if-needed app :force t)))
          (should (= 1 owner-calls))
          (should (herdr-app-last-error app))
          (should (herdr-app-last-reconnect-error app))
          (should (eq (herdr-session-state session) 'degraded))
          (should (herdr-session-resync-pending session))
          (should-not (herdr-session-subscribed session))
          (should-not (herdr-session-event-channel session))
          (should (equal "" (herdr-session-event-buffer session))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-reconnect-failure-reschedules-once ()
  "A failed supervisor reconnect waits for one due tick and retries once."
  (let ((app nil)
        (scheduled 0))
    (unwind-protect
        (cl-letf
            (((symbol-function 'run-at-time)
              (lambda (&rest _arguments)
                (setq scheduled (1+ scheduled))
                nil))
             ((symbol-function 'herdr-app--wsl-p)
              (lambda () nil))
             ((symbol-function 'herdr-app-connect)
              (lambda (&rest _arguments)
                (signal
                 'herdr-app-connection-error
                 '("simulated reconnect failure")))))
          (setq app
                (herdr-app-start
                 'retry-session 'retry-layout))
          (setf (herdr-app-ever-connected-p app) t
                (herdr-app-disconnect-requested-p app) nil)
          (should
           (= 1 (herdr-app--request-auto-reconnect app)))
          (setf (herdr-app-reconnect-not-before app) 0)
          (herdr-app-lifecycle-tick app)
          (should (= 1 (herdr-app-reconnect-failures app)))
          (should (herdr-app-reconnect-pending-p app))
          (should-not (herdr-app-reconnect-in-flight app))
          (herdr-app-lifecycle-tick app)
          (should (= 1 (herdr-app-reconnect-failures app)))
          (setf (herdr-app-reconnect-not-before app) 0)
          (herdr-app-lifecycle-tick app)
          (should (= 2 (herdr-app-reconnect-failures app)))
          (should (= 1 scheduled)))
      (when (and app (herdr-app-active-p))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-reconnect-success-resubscribes ()
  "A successful supervisor retry restores bindings and the subscription."
  (let ((app (herdr-app-start
              'retry-success-session
              'retry-success-layout))
        (subscriptions 0)
        (lifecycle-timer nil))
    (unwind-protect
        (let* ((session (herdr-app-session app))
               (runtime (herdr-app-runtime app)))
          (herdr-test-app--set-connected-transport app)
          (setq lifecycle-timer
                (herdr-app-lifecycle-timer app))
          (setf (herdr-app-ever-connected-p app) t
                (herdr-session-snapshot-count session) 1)
          (cl-letf
              (((symbol-function 'herdr-session-reconnect)
                (lambda (current-session
                         _transport _params _timeout)
                  (setq subscriptions (1+ subscriptions))
                  (setf
                   (herdr-session-subscribed current-session) t
                   (herdr-session-state current-session) 'ready
                   (herdr-session-resync-pending current-session) nil)
                  '(:channel 1))))
            (herdr-app--request-auto-reconnect app)
            (setf (herdr-app-reconnect-not-before app) 0)
            (herdr-app-lifecycle-tick app))
          (should (= 1 subscriptions))
          (should (herdr-session-subscribed session))
          (should (eq (herdr-session-state session) 'ready))
          (should-not (herdr-app-reconnect-pending-p app))
          (should (= 0 (herdr-app-reconnect-failures app)))
          (should
           (memq
            'transport-message
            (mapcar
             (lambda (binding)
               (plist-get binding :id))
             (herdr-runtime-bindings runtime))))
          (should
           (eq lifecycle-timer
               (herdr-app-lifecycle-timer app)))
          (should-not (herdr-app-subscription-in-flight app))
          (should-not (herdr-app-reconnect-in-flight app)))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-resync-failure-retries-on-tick ()
  "A failed resubscribe stays degraded until a later tick succeeds."
  (let ((app (herdr-app-start
              'retry-resync-session
              'retry-resync-layout))
        (subscription-calls 0)
        (lifecycle-timer nil))
    (unwind-protect
        (let ((session (herdr-app-session app)))
          (herdr-test-app--set-connected-transport app)
          (setq lifecycle-timer
                (herdr-app-lifecycle-timer app))
          (setf (herdr-session-snapshot-count session) 1
                (herdr-session-resync-pending session) t
                (herdr-session-state session) 'degraded)
          (cl-letf
              (((symbol-function 'herdr-session-reconnect)
                (lambda (current-session
                         _transport _params _timeout)
                  (setq subscription-calls
                        (1+ subscription-calls))
                  (if (= subscription-calls 1)
                      (signal
                       'herdr-transport-rpc-error
                       '((("message"
                           . "simulated resubscribe failure"))))
                    (setf
                     (herdr-session-subscribed current-session) t
                     (herdr-session-state current-session) 'ready
                     (herdr-session-resync-pending current-session)
                     nil))
                  '(:channel 1))))
            (herdr-app-lifecycle-tick app)
            (should (= 1 subscription-calls))
            (should (eq (herdr-session-state session) 'degraded))
            (should (herdr-session-resync-pending session))
            (herdr-app-lifecycle-tick app))
          (should (= 2 subscription-calls))
          (should (herdr-session-subscribed session))
          (should (eq (herdr-session-state session) 'ready))
          (should-not (herdr-session-resync-pending session))
          (should
           (eq lifecycle-timer
               (herdr-app-lifecycle-timer app)))
          (should-not (herdr-app-subscription-in-flight app)))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-wsl-supervisor-backoff-is-capped ()
  "Supervisor due times retain WSL 1..5 second backoff without timers."
  (let ((app (herdr-app-start 'wsl-session 'wsl-layout)))
    (unwind-protect
        (cl-letf
            (((symbol-function 'herdr-app--wsl-p)
              (lambda () t)))
          (setf (herdr-app-ever-connected-p app) t
                (herdr-app-disconnect-requested-p app) nil)
          (dolist (case '((0 . 1) (1 . 2) (3 . 4)
                          (4 . 5) (20 . 5)))
            (setf (herdr-app-reconnect-failures app) (car case))
            (should
             (= (cdr case)
                (herdr-app--request-auto-reconnect app)))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-disconnect-and-stop-clear-supervisor ()
  "Disconnect and stop cancel the supervisor and every in-flight flag."
  (let ((app (herdr-app-start
              'disconnect-session
              'disconnect-layout)))
    (unwind-protect
        (progn
          (setf (herdr-app-subscription-in-flight app) t
                (herdr-app-reconnect-in-flight app) t
                (herdr-app-reconnect-pending-p app) t)
          (herdr-app-disconnect app)
          (should-not (herdr-app-lifecycle-timer app))
          (should-not (herdr-app-lifecycle-running-p app))
          (should-not (herdr-app-subscription-in-flight app))
          (should-not (herdr-app-reconnect-in-flight app))
          (should-not (herdr-app-reconnect-pending-p app))
          (should-not (herdr-app-reconnect-not-before app))
          (herdr-app--start-lifecycle-supervisor app)
          (setf (herdr-app-subscription-in-flight app) t
                (herdr-app-reconnect-in-flight app) t)
          (herdr-app-stop)
          (should-not (herdr-app-lifecycle-timer app))
          (should-not (herdr-app-lifecycle-running-p app))
          (should-not (herdr-app-subscription-in-flight app))
          (should-not (herdr-app-reconnect-in-flight app)))
      (when (herdr-app-active-p)
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-terminal-data-plane-wiring ()
  "Attach frames move through Bridge/Engine and lifecycle bindings."
  (unwind-protect
      (let ((app (herdr-app-start 's1 'l1))
            (operations nil)
            (credits nil)
            (resizes nil)
            (transport-frames nil)
            (frame-handler nil)
            (unregistered nil)
            adapter)
        (herdr-session-apply-snapshot
         (herdr-app-session app)
         (progn
           (herdr-test-app--set-session-core
            (herdr-app-session app))
           (herdr-test-app--terminal-snapshot)))
        (setq adapter
              (list
               :create (lambda (_engine) '(:buffer nil))
               :feed
               (lambda (_engine _backend bytes _source)
                 (push (list :feed bytes) operations))
               :send
               (lambda (engine _backend bytes source)
                 (push (list :send bytes source) operations)
                 (herdr-terminal-engine--emit engine bytes source))
               :resize
               (lambda (_engine _backend columns rows)
                 (push (list :resize columns rows) operations))
               :close
               (lambda (_engine _backend)
                 (push '(:close) operations))))
        (herdr-test-app--set-connected-transport app)
        (cl-letf
            (((symbol-function 'herdr-transport-call)
              (lambda (_transport method _params _timeout)
                (should (equal method "terminal.attach"))
                '(("channel" . 7)
                  ("automatic_input" . t)
                  ("resize_notifications" . t))))
             ((symbol-function 'herdr-transport-register-channel)
              (lambda (_transport _channel handler _replay)
                (setq frame-handler handler)))
             ((symbol-function 'herdr-transport-unregister-channel)
              (lambda (_transport channel)
                (setq unregistered channel)))
             ((symbol-function 'herdr-transport-send-credit)
              (lambda (_transport channel bytes)
                (push (list channel bytes) credits)))
             ((symbol-function 'herdr-transport-send-resize)
              (lambda (_transport _channel columns rows)
                (push (cons columns rows) resizes)))
             ((symbol-function 'herdr-transport-send-frame)
              (lambda (_transport channel kind payload)
                (push (list :frame channel kind payload)
                      transport-frames)))
             ((symbol-function 'herdr-transport-send-automatic-input)
              (lambda (_transport channel payload)
                (push (list :automatic channel payload)
                      transport-frames))))
          (let* ((attachment
                  (herdr-app-attach-terminal
                   app "t1" :engine-adapter adapter))
                 (bridge
                  (herdr-app-attachment-bridge attachment))
                 (transport (herdr-app-transport app)))
            (should (= (herdr-app-attachment-channel attachment) 7))
            (should (eq (herdr-terminal-bridge-state bridge) 'attached))
            (funcall frame-handler
                     transport
                     '(:connection-generation 1
                       :kind-name data
                       :payload "abc"))
            (should (equal credits '((7 3))))
            (funcall frame-handler
                     transport
                     '(:connection-generation 1
                       :kind-name resize
                       :payload "d\0\36\0"))
            (should (member '(:resize 100 30) operations))
            (herdr-app-resize-terminal app "t1" 98 28)
            (should (member '(98 . 28) resizes))
            (herdr-app-send-terminal-input app "t1" "x" 'user)
            (should (member (list :frame 7 0 "x")
                            transport-frames))
            (funcall frame-handler
                     transport
                     '(:connection-generation 1
                       :kind-name close
                       :payload "{\"reason\":\"killed\"}"))
            (should (eq (herdr-terminal-bridge-state bridge) 'ended))
            (should (member '(:close) operations))
            (should (= unregistered 7)))))
    (herdr-app-stop)))

(ert-deftest herdr-test-app-window-resize-request-uses-one-port ()
  "An Engine window request reaches the Core resize port exactly once."
  (unwind-protect
      (let ((app (herdr-app-start 's1 'l1))
            (operations nil)
            (resizes nil)
            (frame-handler nil)
            adapter)
        (herdr-session-apply-snapshot
         (herdr-app-session app)
         (progn
           (herdr-test-app--set-session-core
            (herdr-app-session app))
           (herdr-test-app--terminal-snapshot)))
        (setq adapter
              (list
               :create (lambda (_engine) '(:buffer nil))
               :feed (lambda (&rest _arguments) nil)
               :send (lambda (&rest _arguments) nil)
               :resize
               (lambda (_engine _backend columns rows)
                 (push (list :resize columns rows) operations))
               :close (lambda (&rest _arguments) nil)))
        (herdr-test-app--set-connected-transport app)
        (cl-letf
            (((symbol-function 'herdr-transport-call)
              (lambda (_transport _method _params _timeout)
                '(("channel" . 7)
                  ("automatic_input" . t)
                  ("resize_notifications" . t))))
             ((symbol-function 'herdr-transport-register-channel)
              (lambda (_transport _channel handler _replay)
                (setq frame-handler handler)))
             ((symbol-function 'herdr-transport-unregister-channel)
              (lambda (&rest _arguments) nil))
             ((symbol-function 'herdr-transport-send-resize)
              (lambda (_transport _channel columns rows)
                (push (cons columns rows) resizes)))
             ((symbol-function 'herdr-transport-send-credit)
              (lambda (&rest _arguments) nil))
             ((symbol-function 'herdr-transport-send-frame)
              (lambda (&rest _arguments) nil)))
          (let* ((attachment
                  (herdr-app-attach-terminal
                   app "t1" :engine-adapter adapter))
                 (bridge
                  (herdr-app-attachment-bridge attachment))
                 (engine
                  (herdr-terminal-bridge-engine bridge))
                 (transport (herdr-app-transport app)))
            ;; Ignore whatever attach itself wrote.
            (setq operations nil
                  resizes nil)
            (should (equal (herdr-terminal-engine-request-resize
                            engine 96 26)
                           '(96 . 26)))
            (should-not (herdr-terminal-engine-request-resize engine 96 26))
            (should (equal resizes '((96 . 26))))
            (should-not (member '(:resize 96 26) operations))
            (should (equal (herdr-terminal-engine-columns engine) 80))
            (funcall frame-handler
                     transport
                     '(:connection-generation 1
                       :kind-name resize
                       :payload "`\0\32\0"))
            (should (equal operations '((:resize 96 26))))
            (should (equal resizes '((96 . 26))))
            (should-not (herdr-terminal-engine-request-resize engine 96 26))
            (should (equal resizes '((96 . 26))))
            (herdr-app-detach-terminal app "t1")
            (herdr-terminal-engine-request-resize engine 97 27)
            (should (equal resizes '((96 . 26)))))))
    (herdr-app-stop)))

(ert-deftest herdr-test-app-stop-disables-ghostel-compatibility ()
  "Stopping the App always releases lifecycle-scoped Ghostel bindings."
  (let ((disabled 0))
    (herdr-app-start 'stop-compat-session 'stop-compat-layout)
    (unwind-protect
        (cl-letf (((symbol-function 'herdr-ghostel-compat-disable)
                   (lambda ()
                     (cl-incf disabled)
                     t)))
          (herdr-app-stop)
          (should (= disabled 1)))
      (when (herdr-app-active-p)
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-terminal-attach-skips-ghostel-lifecycle-checks ()
  "Terminal attach neither checks compatibility nor provisions Ghostel."
  (unwind-protect
      (let ((app (herdr-app-start 's1 'l1))
            adapter)
        (herdr-session-apply-snapshot
         (herdr-app-session app)
         (progn
           (herdr-test-app--set-session-core
            (herdr-app-session app))
           (herdr-test-app--terminal-snapshot)))
        (setq adapter
              (list
               :create (lambda (_engine) '(:buffer nil))
               :feed (lambda (&rest _arguments) nil)
               :send (lambda (&rest _arguments) nil)
               :resize (lambda (&rest _arguments) nil)
               :close (lambda (&rest _arguments) nil)))
        (herdr-test-app--set-connected-transport app)
        (cl-letf
            (((symbol-function
               'herdr-terminal-engine-ghostel-compatibility)
              (lambda ()
                (ert-fail "Terminal attach checked Ghostel compatibility")))
             ((symbol-function 'ghostel-ensure-module)
              (lambda ()
                (ert-fail "Terminal attach provisioned the native module")))
             ((symbol-function 'package-vc-install)
              (lambda (&rest _arguments)
                (ert-fail "Terminal attach installed Ghostel source")))
             ((symbol-function 'herdr-transport-call)
              (lambda (&rest _arguments)
                '(("channel" . 7)
                  ("automatic_input" . t)
                  ("resize_notifications" . t))))
             ((symbol-function 'herdr-transport-register-channel)
              (lambda (&rest _arguments) nil)))
          (let ((attachment
                 (herdr-app-attach-terminal
                  app "t1" :engine-adapter adapter)))
            (should (= (herdr-app-attachment-channel attachment) 7))
            (should
             (eq (herdr-terminal-bridge-state
                  (herdr-app-attachment-bridge attachment))
                 'attached)))))
    (herdr-app-stop)))

(ert-deftest herdr-test-app-real-core-ghostel-terminal-e2e ()
  "Run the app's real isolated Core + Ghostel terminal smoke."
  (skip-unless (executable-find "hc"))
  (let* ((hc (executable-find "hc"))
         (python (or (executable-find "python3") "/usr/bin/python3"))
         (root (make-temp-file "herdr-m1-app-e2e-" t))
         (session-name
          (format "test-app-e2e-%d-%d" (emacs-pid) (random 1000000)))
         (socket
          (format "/tmp/herdr-m1-app-e2e-%d-%d.sock"
                  (emacs-pid) (random 1000000)))
         (core (herdr-core-test-prepare-environment
                :root root :session session-name :socket socket))
         (log-path (plist-get core :log))
         (probe herdr-core-test-probe-script)
         (environment
          (herdr-core-test-apply-environment
           (plist-get core :variables) process-environment))
         app
         terminal-id
         attachment
         engine)
    (let ((process-environment environment))
      (unwind-protect
          (progn
            (herdr-ghostel-test-prepare-environment)
            (setq app (herdr-app-start 'app-e2e 'layout-e2e))
            (herdr-app-connect app :hc-path hc :timeout 20)
            (herdr-test-app--wait
             (lambda ()
               (eq
                (herdr-session-app-document-status
                 (herdr-session-document
                  (herdr-app-session app) nil "herdr-app"))
                'ready))
             10 "initial herdr-app document read")
            (let ((slot
                   (herdr-session-document
                    (herdr-app-session app) nil "herdr-app")))
              (should (= 0
                         (herdr-session-app-document-version
                          slot)))
              (should
               (herdr-session--document-shared-model
                (herdr-app-session app) slot)))
            (herdr-session-request-document-set
             (herdr-app-session app)
             nil "herdr-app" '(("spaces" . [])))
            (herdr-test-app--wait
             (lambda ()
               (let ((slot
                      (herdr-session-document
                       (herdr-app-session app)
                       nil "herdr-app")))
                 (and
                  (eq
                   (herdr-session-app-document-status slot)
                   'ready)
                  (= 1
                     (herdr-session-app-document-version
                      slot)))))
             10 "document CAS write")
            (let* ((transport (herdr-app-transport app))
                   (run
                    (herdr-transport-call
                     transport "terminal.run"
                     `(("argv" . [,python ,probe])
                       ("cwd" . ,root)
                       ("name" . "m1-app-e2e")
                       ("size" . (("cols" . 80) ("rows" . 24)))
                       ("env" .
                        (("HERDR_E2E_LOG" . ,log-path)
                         ("PYTHONUNBUFFERED" . "1")))
                       ("display" . ,(herdr-app--terminal-display))
                       ("keep" . t)
                       ("no_parent" . t))
                     10)))
              (setq terminal-id
                    (herdr-transport-json-get run "address"))
              (should terminal-id)
              (herdr-test-app--wait
               (lambda ()
                 (herdr-session-terminal
                  (herdr-app-session app) terminal-id))
               10 "Session terminal created event")
              (setq attachment
                    (herdr-app-attach-terminal
                     app terminal-id
                     :columns 80 :rows 24))
              (setq engine
                    (herdr-terminal-bridge-engine
                     (herdr-app-attachment-bridge attachment)))
              (should (herdr-app-attachment-automatic-input-p attachment))
              (should
               (eq (herdr-layout-terminal-buffer
                    (herdr-app-layout app) terminal-id)
                   (herdr-terminal-engine-owned-buffer engine)))
              (should (buffer-live-p
                       (herdr-terminal-engine-owned-buffer engine)))
              (herdr-test-app--wait
               (lambda ()
                 (string-match-p
                  "FIRST_RED"
                  (or (herdr-test-app--screen engine) "")))
               10 "Ghostel first paint")
              (let* ((buffer
                      (herdr-terminal-engine-owned-buffer engine))
                     (display (herdr-ghostel-display-buffer-state buffer)))
                (should (herdr-ghostel-display-configured-p buffer))
                (should (eql (plist-get display :line-spacing) 0)))
              (let* ((slot
                      (herdr-session-document
                       (herdr-app-session app) nil "herdr-app"))
                     (version
                      (herdr-session-app-document-version slot))
                     (raw
                      (herdr-session-app-document-raw-value slot)))
                (herdr-session-request-document-set
                 (herdr-app-session app)
                 nil "herdr-app"
                 (herdr-app--document-with-space
                  raw
                  "space-b3b4-e2e" "B3B4 E2E" root
                  "tab-b3b4-e2e" "main"
                  "pane-b3b4-e2e" terminal-id)
                 version)
                (herdr-test-app--wait
                 (lambda ()
                   (and
                    (eq
                     (herdr-session-app-document-status slot)
                     'ready)
                    (> (herdr-session-app-document-version slot)
                       version)))
                 10 "M3-B3/B4 document projection")
                (should-not
                 (herdr-layout-space-tab-entries
                  (selected-frame)))
                (let ((side-model
                       (herdr-layout--side-window-model
                        (herdr-app-layout app)
                        (selected-frame))))
                  (should (= 1
                             (length
                              (plist-get side-model :spaces))))
                  (should
                   (plist-get
                    (car (plist-get side-model :spaces))
                    :current)))
                (herdr-test-app--wait
                 (lambda ()
                   (let ((window
                          (car
                           (herdr-layout-pane-host-windows
                            (selected-frame)))))
                     (and window
                          (eq
                           (window-buffer window)
                           (herdr-terminal-engine-owned-buffer
                            engine)))))
                 10 "real Terminal mounted in Pane Host")
                (let* ((view
                        (herdr-layout-frame-view
                         (herdr-app-layout app)
                         (selected-frame)))
                       (space-key
                        (herdr-layout-frame-view-active-space view)))
                  (should
                   (equal "space-b3b4-e2e"
                          (plist-get space-key :space-id)))
                  (should
                   (equal
                    "tab-b3b4-e2e"
                    (plist-get
                     (herdr-layout-frame-view-active-tab-key
                      view space-key)
                     :tab-id)))))
              (herdr-app-send-terminal-input
               app terminal-id "ping\r" 'user)
              (herdr-test-app--wait
               (lambda ()
                 (and (file-exists-p log-path)
                      (with-temp-buffer
                        (insert-file-contents log-path)
                        (string-match-p
                         "\"event\": \"input\".*\"text\": \"ping\""
                         (buffer-string)))))
               10 "program receives user input")
              (herdr-test-app--wait
               (lambda ()
                 (string-match-p
                  "INPUT ping"
                  (or (herdr-test-app--screen engine) "")))
               10 "input response rendered")
              (herdr-app-resize-terminal app terminal-id 100 30)
              (herdr-test-app--wait
               (lambda ()
                 (with-temp-buffer
                   (insert-file-contents log-path)
                   (let ((text (buffer-string)))
                     (and (string-match-p "\"event\": \"resize\"" text)
                          (string-match-p "\"cols\": 100" text)))))
               10 "program observes resize")
              (herdr-test-app--wait
               (lambda ()
                 (> (herdr-terminal-bridge-credited-bytes
                     (herdr-app-terminal-bridge app terminal-id))
                    0))
               10 "Bridge credits consumed output")
              (let ((old-generation
                     (herdr-transport-connection-generation transport)))
                ;; Stop only the relay.  The isolated Core and terminal stay alive.
                (herdr-transport-stop transport)
                (herdr-test-app--wait
                 (lambda ()
                   (let ((current (herdr-app-transport app)))
                     (and (eq (herdr-transport-state current) 'connected)
                          (> (herdr-transport-connection-generation current)
                             old-generation)
                          (eq (herdr-terminal-bridge-state
                               (herdr-app-terminal-bridge app terminal-id))
                              'attached))))
                 15 "automatic reconnect and terminal reattach")
                (should (eq (herdr-terminal-engine-owned-buffer engine)
                            (herdr-layout-terminal-buffer
                             (herdr-app-layout app) terminal-id)))
                (herdr-app-send-terminal-input
                 app terminal-id "again\r" 'user)
                (herdr-test-app--wait
                 (lambda ()
                   (with-temp-buffer
                     (insert-file-contents log-path)
                     (string-match-p
                      "\"event\": \"input\".*\"text\": \"again\""
                      (buffer-string))))
                 10 "program receives input after automatic reconnect"))
              (herdr-transport-call
               (herdr-app-transport app) "terminal.kill"
               `(("terminal" . ,terminal-id)) 10)
              (herdr-test-app--wait
               (lambda ()
                 (eq (herdr-terminal-bridge-state
                      (herdr-app-terminal-bridge app terminal-id))
                     'ended))
               10 "Core terminal close mapped to ended")
              (ignore-errors
                (herdr-transport-call
                 (herdr-app-transport app) "terminal.rm"
                 `(("terminal" . ,terminal-id)) 5))
              (message
               "app E2E passed core=%s generation=%s ghostel=%s terminal=%s credited=%d"
               (herdr-transport-core-version
                (herdr-app-transport app))
               (herdr-transport-core-generation
                (herdr-app-transport app))
               (and (featurep 'ghostel) "loaded")
               terminal-id
               (herdr-terminal-bridge-credited-bytes
                (herdr-app-terminal-bridge app terminal-id))))
            (ignore-errors
              (herdr-transport-call
               (herdr-app-transport app)
               "server.stop" nil 5))
            nil)
        (when app
          (ignore-errors (herdr-app-stop)))
        (herdr-core-test-stop-core hc socket)
        (when (file-directory-p root)
          (ignore-errors (delete-directory root t)))))))

(ert-deftest herdr-test-app-real-core-visible-reattach-keeps-input ()
  "A visible detached Terminal reattaches once and stays usable.
This is the real-Core regression for the leave→return defect: leaving the
visible set detaches the Bridge, coming back must reattach it exactly once
and real input must reach the Core again."
  (skip-unless (executable-find "hc"))
  (let* ((hc (executable-find "hc"))
         (python (or (executable-find "python3") "/usr/bin/python3"))
         (root (make-temp-file "herdr-real-reattach-" t))
         (session-name
          (format "test-reattach-%d-%d" (emacs-pid) (random 1000000)))
         (socket
          (format "/tmp/herdr-real-reattach-%d-%d.sock"
                  (emacs-pid) (random 1000000)))
         (core (herdr-core-test-prepare-environment
                :root root :session session-name :socket socket))
         (log-path (plist-get core :log))
         (environment
          (herdr-core-test-apply-environment
           (plist-get core :variables) process-environment))
         app
         terminal-id
         attachment
         bridge
         engine)
    (let ((process-environment environment))
      (unwind-protect
          (progn
            (herdr-ghostel-test-prepare-environment)
            (setq app (herdr-app-start 'app-reattach 'layout-reattach))
            (herdr-app-connect app :hc-path hc :timeout 20)
            (herdr-test-app--wait
             (lambda ()
               (eq (herdr-session-app-document-status
                    (herdr-session-document
                     (herdr-app-session app) nil "herdr-app"))
                   'ready))
             10 "initial herdr-app document read")
            (let* ((run
                    (herdr-transport-call
                     (herdr-app-transport app) "terminal.run"
                     `(("argv" . [,python ,herdr-core-test-probe-script])
                       ("cwd" . ,root)
                       ("name" . "real-reattach")
                       ("size" . (("cols" . 80) ("rows" . 24)))
                       ("env" . (("HERDR_E2E_LOG" . ,log-path)
                                 ("PYTHONUNBUFFERED" . "1")))
                       ("display" . ,(herdr-app--terminal-display))
                       ("keep" . t)
                       ("no_parent" . t))
                     10)))
              (setq terminal-id (herdr-transport-json-get run "address"))
              (should terminal-id)
              (herdr-test-app--wait
               (lambda ()
                 (herdr-session-terminal
                  (herdr-app-session app) terminal-id))
               10 "Session terminal created event")
              (setq attachment
                    (herdr-app-attach-terminal
                     app terminal-id :columns 80 :rows 24)
                    bridge (herdr-app-attachment-bridge attachment)
                    engine (herdr-terminal-bridge-engine bridge))
              (herdr-test-app--wait
               (lambda ()
                 (string-match-p
                  "FIRST_RED" (or (herdr-test-app--screen engine) "")))
               10 "Ghostel first paint"))
            (let* ((terminal
                    (herdr-session-terminal
                     (herdr-app-session app) terminal-id))
                   (key (plist-get terminal :key))
                   (host (herdr-app-terminal-host app))
                   (attaches
                    (plist-get (herdr-terminal-host-stats host)
                               :attach-count))
                   (batch
                    (list :frame (selected-frame)
                          :tab-key
                          (herdr-layout-tab-key
                           (plist-get key :core-id)
                           "space-real-reattach" "tab-real-reattach")
                          :requests nil
                          :visible-terminal-keys
                          (list (copy-tree key t)))))
              ;; Leave the visible set: the Bridge detaches, view and
              ;; Engine stay alive.
              (herdr-terminal-host-detach-terminal host key)
              (should (eq (herdr-terminal-bridge-state bridge) 'detached))
              ;; Coming back with no attach request must reattach once.
              (should (= 1 (herdr-app--sync-visible-pane-host-terminals
                            app (list batch))))
              (herdr-test-app--wait
               (lambda ()
                 (eq (herdr-terminal-bridge-state bridge) 'attached))
               10 "visible Terminal reattached")
              (should (= (1+ attaches)
                         (plist-get (herdr-terminal-host-stats host)
                                    :attach-count)))
              ;; A repeated pass must not attach a second time and must
              ;; keep the Engine and Ghostel buffer identity.
              (herdr-app--sync-visible-pane-host-terminals app (list batch))
              (should (= (1+ attaches)
                         (plist-get (herdr-terminal-host-stats host)
                                    :attach-count)))
              (should (eq engine (herdr-terminal-bridge-engine bridge)))
              (should (eq (herdr-terminal-engine-owned-buffer engine)
                          (herdr-layout-terminal-buffer
                           (herdr-app-layout app) terminal-id)))
              ;; Input works again after the reattach.
              (herdr-app-send-terminal-input
               app terminal-id "reattached\r" 'user)
              (herdr-test-app--wait
               (lambda ()
                 (herdr-core-test-log-input-matches-p
                  log-path "reattached"))
               10 "program receives input after visible reattach"))
            (herdr-transport-call
             (herdr-app-transport app) "terminal.kill"
             `(("terminal" . ,terminal-id)) 10)
            (ignore-errors
              (herdr-transport-call
               (herdr-app-transport app) "terminal.rm"
               `(("terminal" . ,terminal-id)) 5))
            nil)
        (when app
          (ignore-errors (herdr-app-stop)))
        (herdr-core-test-stop-core hc socket)
        (when (file-directory-p root)
          (ignore-errors (delete-directory root t)))))))

(defun herdr-test-app--stall-and-collect (app hc value children)
  "Freeze APP ingress while a second HC client restores VALUE and kills CHILDREN."
  (let* ((transport (herdr-app-transport app))
         (old (herdr-transport-process transport))
         (filter (process-filter old))
         (sentinel (process-sentinel old))
         (peer (herdr-transport-create 'peer))
         (session (herdr-app-session app))
         (now (float-time))
         (native-comp-enable-subr-trampolines nil)
         chunks)
    (set-process-filter old (lambda (_ bytes) (push bytes chunks)))
    (unwind-protect
        (progn
          (herdr-transport-start peer :hc-path hc)
          (let ((doc (herdr-transport-call peer "doc.get" '(("name" . "herdr-app")))))
            (herdr-transport-call peer "doc.set"
                                  `(("name" . "herdr-app") ("value" . ,value)
                                    ("version" . ,(alist-get 'version doc)))))
          (dolist (child children)
            (herdr-transport-call peer "terminal.kill" `(("terminal" . ,child))))
          (herdr-test-app--wait
           (lambda () (= 1 (length (alist-get 'terminals
                                               (herdr-transport-call peer "terminal.list" nil)))))
           5 "peer collected children"))
      (herdr-transport-stop peer))
    (herdr-core-test-wait
     (lambda () (string-match-p "pulse[0-9]+" (apply #'concat (reverse chunks))))
     3 "main output while ingress is frozen")
    (should (process-live-p old))
    (should (= 3 (length (herdr-layout-pane-host-windows))))
    (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now)))
      (dotimes (_ 5) (herdr-app-lifecycle-tick app))
      (dotimes (_ 2)
        (cl-incf now 11)
        (herdr-app-lifecycle-tick app)))
    (should (eq 'lost (herdr-session-state session)))
    (should (herdr-app-reconnect-pending-p app))
    (with-current-buffer herdr-layout-side-window-buffer-name
      (should (equal header-line-format " Herdr: stale")))
    (setf (herdr-app-reconnect-not-before app) 0)
    (herdr-app-lifecycle-tick app)
    (herdr-test-app--wait
     (lambda () (and (eq 'ready (herdr-session-state session))
                     (= 1 (length (herdr-layout-pane-host-windows)))))
     10 "resubscribed main pane")
    (should chunks)
    (dolist (chunk (nreverse chunks)) (funcall filter old chunk))
    (funcall sentinel old "finished\n")
    (should (eq 'connected (herdr-transport-state transport)))
    (should (eq 'ready (herdr-session-state session)))
    (with-current-buffer herdr-layout-side-window-buffer-name
      (should-not header-line-format))
    ;; Unlike terminal.list, events.subscribe can include finished history.
    (dolist (child children)
      (let ((record (herdr-session-terminal session child)))
        (message "Collected %s state=%s" child (plist-get record :state))
        (when record (should (eq 'finished (plist-get record :state))))))))

(ert-deftest herdr-test-app-sync-stall-pulse-overlap ()
  "Only the reattach screen may replay an already delivered prefix."
  (let ((before "pulse1\r\npulse2\r\n")
        (live "\0pulse4\r\ntotal4!"))
    (dolist (snapshot '("pulse2\npulse3\n" "\e[2Jpulse2\r\npulse3\e[4;1H"
                        "pulse2\e[K\r\npulse3\r\n"))
      (should (= 4 (herdr-core-test-check-pulse-feed before (concat snapshot live)))))
    (dolist (bad '("pulse2\npulse3\n\0pulse3\n\0pulse4\ntotal4!"
                   "pulse2\npulse3\n\0pulse5\ntotal5!"
                   "pulse2\npulse3\ntotal3!"
                   "pulse4\n\0pulse5\ntotal5!"
                   "pulse2\npulse3\n\0pulse4\ntotal5!"))
      (should-error (herdr-core-test-check-pulse-feed before bad)
                    :type 'ert-test-failed))))

(ert-deftest herdr-test-app-sync-stall-pulse-benchmark ()
  "The benchmark retains the entire feed even when the screen scrolls."
  (cl-letf (((symbol-function 'herdr-app-send-terminal-input) #'ignore))
    (cl-labels ((finish (text)
                  (herdr-refresh-finish-pulses nil nil (lambda () text))))
      (should (= 4 (finish "pulse1\npulse2\npulse3\npulse4\ntotal4!")))
      (dolist (bad '("pulse1\npulse3\npulse4\ntotal4!"
                     "pulse1\npulse2\npulse2\npulse3\npulse4\ntotal4!"
                     "pulse1\npulse3\npulse2\npulse4\ntotal4!"
                     "pulse1\npulse3\npulse3\npulse4\ntotal4!"))
        (should-error (finish bad) :type 'ert-test-failed)))))

(ert-deftest herdr-test-app-sync-stall-pulse-screen-tail ()
  "Scrollback may be incomplete, but the final pulse must match the total."
  (cl-letf (((symbol-function 'herdr-app-send-terminal-input) #'ignore))
    (cl-labels ((finish (text)
                  (herdr-core-test-finish-pulses nil nil (lambda () text))))
      (should (= 4 (finish "pulse2\npulse3\npulse4\ntotal4!")))
      (should-error (finish "pulse3\ntotal4!") :type 'ert-test-failed)
      (should-error (finish "pulse4\npulse3\ntotal4!") :type 'ert-test-failed))))

(ert-deftest herdr-test-app-real-core-sync-stall ()
  "A new baseline replaces stale panes and ignores late process callbacks."
  (skip-unless (executable-find "hc"))
  (herdr-test-app--split-and-collect t))

(ert-deftest herdr-test-app-real-core-split-and-collect ()
  "Splitting and collecting two children keeps the live main PTY and editor."
  (skip-unless (executable-find "hc"))
  (herdr-test-app--split-and-collect nil))

(defun herdr-test-app--split-and-collect (stall)
  "Collect two panes normally or across a simulated STALL."
  (let* ((hc (executable-find "hc"))
         (root (make-temp-file "herdr-split-" t))
         (socket (format "/tmp/%s.sock" (file-name-nondirectory root)))
         (core (herdr-core-test-prepare-environment
                :root root :session (file-name-nondirectory root) :socket socket))
         (process-environment
          (herdr-core-test-apply-environment (plist-get core :variables)))
         (default-directory root)
         (herdr-layout-view-state-file (expand-file-name "view.eld" root))
         (editor (find-file-noselect (expand-file-name "draft.txt" root)))
         (width (frame-width)) (height (frame-height))
         app main-engine original-generation before after
         (observe
          (lambda (engine bytes)
            (when (eq engine main-engine)
              (if (= original-generation
                     (herdr-transport-connection-generation (herdr-app-transport app)))
                  (push bytes before)
                (push bytes after))))))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (set-frame-size nil 180 48)
          (switch-to-buffer editor)
          (insert "unsaved draft")
          (goto-char 4)
          (herdr-ghostel-test-prepare-environment)
          (setq app (herdr-app-start 'split-test 'split-test))
          (herdr-app-connect app :hc-path hc :timeout 20)
          (let* ((transport (herdr-app-transport app))
                 (generation (herdr-transport-connection-generation transport))
                 (document (herdr-session-document (herdr-app-session app)
                                                   nil "herdr-app"))
                 (file-window (get-buffer-window editor))
                 main children initial-value)
            (cl-labels
                ((main-output ()
                   (herdr-test-app--screen
                    (herdr-terminal-bridge-engine
                     (herdr-app-attachment-bridge
                      (herdr-app-terminal-attachment app main)))))
                 (wait-output ()
                   (let ((previous (main-output)))
                     (herdr-core-test-wait
                      (lambda ()
                        (let ((screen (main-output)))
                          (and (string-match-p "pulse[0-9]+" screen)
                               (not (equal screen previous)))))
                      3 "numbered main output")))
                 (wait-panes (count)
                   (herdr-test-app--wait
                    (lambda ()
                      (and (= count (length (herdr-core-test-pane-addresses)))
                           (cl-every
                            (lambda (address)
                              (when-let* ((a (herdr-app-terminal-attachment app address)))
                                (eq 'attached (herdr-terminal-bridge-state
                                               (herdr-app-attachment-bridge a)))))
                            (herdr-core-test-pane-addresses))))
                    10 (format "%d attached panes" count))
                   (should (eq file-window (selected-window)))
                   (should (= generation (herdr-transport-connection-generation
                                          transport)))
                   (let ((keys nil))
                     (should (get-buffer-window herdr-layout-side-window-buffer-name))
                     (with-current-buffer herdr-layout-side-window-buffer-name
                       (dotimes (offset (buffer-size))
                         (let ((hit (herdr-layout-side-window-hit-at-pos (1+ offset))))
                           (when (eq (plist-get hit :kind) 'pane)
                             (cl-pushnew (plist-get hit :pane-key) keys :test #'equal)))))
                     (should (= count (length keys)))
                     (dolist (window (herdr-layout-pane-host-windows))
                       (should (member (herdr-layout-pane-host-window-pane-key window)
                                       keys))))
                   (message "Split v%s panes=%S generation=%d"
                            (herdr-session-app-document-version document)
                            (herdr-core-test-pane-addresses) generation)))
              (herdr-test-app--wait
               (lambda () (eq (herdr-session-app-document-status document) 'ready))
               10 "initial document")
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Split")))
                (call-interactively #'alita-herdr-space-new))
              (select-window file-window)
              (wait-panes 1)
              (setq main (car (herdr-core-test-pane-addresses))
                    initial-value (herdr-session-app-document-raw-value document))
              (setq main-engine (herdr-terminal-bridge-engine
                                 (herdr-app-attachment-bridge
                                  (herdr-app-terminal-attachment app main)))
                    original-generation generation)
              (advice-add #'herdr-terminal-engine-feed :after observe)
              (herdr-core-test-start-pulses app main stall)
              (wait-output)
              (dolist (count '(2 3))
                (with-selected-window (car (herdr-layout-pane-host-windows))
                  (herdr-commands-submit 'herdr-pane-split '(:direction "right")))
                (wait-panes count)
                (wait-output))
              (setq children (remove main (herdr-core-test-pane-addresses)))
              (should (= 2 (length children)))
              (if stall
                  (progn
                    (herdr-test-app--stall-and-collect app hc initial-value children)
                    (cl-incf generation)
                    (setq document (herdr-session-document (herdr-app-session app)
                                                          nil "herdr-app"))
                    (wait-panes 1)
                    (wait-output))
                (dolist (child children)
                  (let ((count (length (herdr-core-test-pane-addresses))))
                    (herdr-app-send-terminal-input app child "exit\n" 'user)
                    (wait-panes (1- count))
                    (wait-output))
                  (should (eq file-window (selected-window)))))
              (let ((displayed (herdr-core-test-finish-pulses app main #'main-output)))
                (should (eq stall (and after t)))
                (should (= displayed
                           (herdr-core-test-check-pulse-feed
                            (apply #'concat (reverse before))
                            (and after (apply #'concat (reverse after)))))))
              (should (equal (herdr-core-test-pane-addresses) (list main)))
              (should (eq 'live (plist-get (herdr-session-terminal
                                            (herdr-app-session app) main) :state)))
              (let* ((doc (herdr-transport-call transport "doc.get"
                                                '(("name" . "herdr-app"))))
                     (live (herdr-transport-call transport "terminal.list" nil)))
                (should (equal (alist-get 'version doc)
                               (herdr-session-app-document-version document)))
                (should (equal (alist-get 'value doc)
                               (herdr-session-app-document-raw-value document)))
                (should (equal (mapcar (lambda (term) (alist-get 'address term))
                                        (alist-get 'terminals live))
                               (list main))))
              (let* ((attachment (herdr-app-terminal-attachment app main))
                     (engine (herdr-terminal-bridge-engine
                              (herdr-app-attachment-bridge attachment))))
                (herdr-app-send-terminal-input app main "echo MAIN-$((6*7))\n" 'user)
                (herdr-test-app--wait
                 (lambda () (string-match-p "MAIN-42" (herdr-test-app--screen engine)))
                 10 "fresh main output"))
              (should (= generation (herdr-transport-connection-generation transport)))
              (should (eq file-window (selected-window)))
              (should (eq editor (window-buffer file-window)))
              (should (= 4 (window-point file-window)))
              (with-current-buffer editor
                (should (buffer-modified-p))
                (should (equal "unsaved draft" (buffer-string)))))))
      (advice-remove #'herdr-terminal-engine-feed observe)
      (when app (herdr-app-stop))
      (set-frame-size nil width height)
      (when (buffer-live-p editor) (kill-buffer editor))
      (herdr-core-test-stop-core hc socket)
      (delete-directory root t))))

(defun herdr-test-app--last-terminal-exit (with-editor)
  "Exercise last-Terminal exit and Space recovery, optionally WITH-EDITOR."
  (let* ((hc (executable-find "hc"))
         (root (make-temp-file "herdr-last-exit-" t))
         (socket (format "/tmp/herdr-exit-%d-%d.sock"
                         (emacs-pid) (random 1000000)))
         (core (herdr-core-test-prepare-environment
                :root root :session (file-name-nondirectory root)
                :socket socket))
         (process-environment
          (herdr-core-test-apply-environment (plist-get core :variables)))
         (default-directory root)
         (herdr-layout-view-state-file (expand-file-name "view.eld" root))
         (blank-name " *Herdr Empty Workspace*")
         (previous (get-buffer blank-name))
         app editor editor-point editor-start same-name)
    (unwind-protect
        (save-window-excursion
          ;; A preceding real-Core test can leave its own blank buffer alive.
          (when previous
            (with-current-buffer previous
              (rename-buffer blank-name t)))
          (setq same-name (generate-new-buffer blank-name))
          (with-current-buffer same-name
            (insert "Unsaved user text")
            (goto-char 5))
          (delete-other-windows)
          (when with-editor
            (setq editor (find-file-noselect
                          (expand-file-name "editor.txt" root)))
            (with-current-buffer editor
              (dotimes (line 40) (insert (format "User text %d\n" line)))
              (goto-char (point-min))
              (forward-line 10)))
          (set-window-buffer (selected-window)
                             (or editor (get-buffer-create "*scratch*")))
          (herdr-ghostel-test-prepare-environment)
          (setq app (herdr-app-start 'last-terminal-exit 'last-terminal-exit))
          (herdr-app-connect app :hc-path hc :timeout 20)
          (let* ((session (herdr-app-session app))
                 (document (herdr-session-document session nil "herdr-app"))
                 (file-window (and editor (get-buffer-window editor)))
                 (sidebar (lambda ()
                            (get-buffer-window
                             herdr-layout-side-window-buffer-name))))
            (herdr-test-app--wait
             (lambda ()
               (eq (herdr-session-app-document-status document) 'ready))
             10 "initial herdr-app document")
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) "Exit test")))
              (call-interactively #'alita-herdr-space-new))
            (herdr-test-app--wait
             (lambda ()
               (and (herdr-layout-current-space-key)
                    (let* ((window (car (herdr-layout-pane-host-windows)))
                           (address
                            (and window
                                 (plist-get
                                  (herdr-layout-pane-host-window-terminal-key
                                   window)
                                  :address)))
                           (attachment
                            (and address
                                 (herdr-app-terminal-attachment app address))))
                      (and attachment
                           (eq (herdr-terminal-bridge-state
                                (herdr-app-attachment-bridge attachment))
                               'attached)))))
             10 "Space open with an attached Terminal in the Pane Host")
            (let* ((window (car (herdr-layout-pane-host-windows)))
                   (terminal-buffer (window-buffer window))
                   (address (plist-get
                             (herdr-layout-pane-host-window-terminal-key window)
                             :address)))
              (when editor
                (with-current-buffer editor
                  (setq editor-point (point))
                  (setq editor-start (save-excursion
                                       (forward-line -3)
                                       (point))))
                (set-window-point file-window editor-point)
                (set-window-start file-window editor-start))
              (should (funcall sidebar))
              (should (window-dedicated-p window))
              (herdr-app-send-terminal-input app address "exit
" 'user)
              (herdr-test-app--wait
               (lambda ()
                 (and (eq (herdr-session-app-document-status document) 'ready)
                      (equal
                       (herdr-transport-json-get
                        (herdr-session-app-document-raw-value document) "spaces")
                       [])))
               10 "natural exit prunes the last Space")
              (should-not (buffer-live-p terminal-buffer))
              (should (buffer-live-p same-name))
              (with-current-buffer same-name
                (should (equal (buffer-string) "Unsaved user text"))
                (should (= (point) 5))
                (should-not buffer-read-only))
              (should (funcall sidebar))
              (cl-labels
                  ((check-central ()
                     (let ((central
                            (cl-remove-if
                             (lambda (window) (window-parameter window 'window-side))
                             (window-list))))
                       (should (= (length central) 1))
                       (if editor
                           (progn
                             (should (eq (car central) file-window))
                             (should (eq (window-buffer file-window) editor))
                             (should (= (window-point file-window) editor-point))
                             (should (= (window-start file-window) editor-start)))
                         (with-current-buffer (window-buffer (car central))
                           (should (string-match-p "Herdr" (buffer-name)))
                           (should (= (buffer-size) 0))
                           (should buffer-read-only)
                           (should-not cursor-type)
                           (should-not mode-line-format))))))
                (check-central)
                (alita-herdr-layout-mode 0)
                (should-not (funcall sidebar))
                (alita-herdr-layout-mode 1)
                (should (funcall sidebar))
                (should-not (herdr-layout-current-space-key))
                (check-central))
              (call-interactively #'alita-herdr-sidebar-toggle)
              (should-not (funcall sidebar))
              (call-interactively #'alita-herdr-sidebar-toggle)
              (should (funcall sidebar))
              (with-current-buffer (window-buffer (funcall sidebar))
                (save-excursion
                  (goto-char (point-min))
                  (should (search-forward "Spaces" (line-end-position) t))
                  (should (search-forward "+" (line-end-position) t))
                  (cl-letf (((symbol-function 'read-string)
                             (lambda (&rest _) "Recovered")))
                    (herdr-layout-side-window-activate-at-point (1- (point))))))
              (herdr-test-app--wait
               (lambda ()
                 (and (herdr-layout-current-space-key)
                      (cl-some
                       (lambda (window)
                         (and (herdr-layout-pane-host-window-terminal-key window)
                              (not (eq (window-buffer window) terminal-buffer))
                              (eq (buffer-local-value
                                   'herdr-layout-buffer-role (window-buffer window))
                                  'terminal)))
                       (herdr-layout-pane-host-windows))))
               10 "a new Space and Terminal from the sidebar +")
              (when editor
                (should (eq (window-buffer file-window) editor)))
              (let* ((window (car (herdr-layout-pane-host-windows)))
                     (recovered-buffer (window-buffer window)))
                (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                  (call-interactively #'alita-herdr-space-close))
                (herdr-test-app--wait
                 (lambda ()
                   (and (equal
                         (herdr-transport-json-get
                          (herdr-session-app-document-raw-value document) "spaces")
                         [])
                        (not (buffer-live-p recovered-buffer))))
                 10 "explicitly closing the recovered Space reclaims its Terminal")
                (should (funcall sidebar))))))
      (when app (herdr-app-stop))
      (when (buffer-live-p same-name) (kill-buffer same-name))
      (when (and (buffer-live-p previous) (not (get-buffer blank-name)))
        (with-current-buffer previous
          (rename-buffer blank-name)))
      (when (buffer-live-p editor) (kill-buffer editor))
      (herdr-core-test-stop-core hc socket)
      (delete-directory root t))))

(ert-deftest herdr-test-app-real-core-last-terminal-exit-keeps-editor ()
  "The Side Window stays recoverable alongside an ordinary editor."
  (skip-unless (executable-find "hc"))
  (herdr-test-app--last-terminal-exit t))

(ert-deftest herdr-test-app-real-core-last-terminal-exit-shows-blank-buffer ()
  "The Side Window stays recoverable with a blank central buffer."
  (skip-unless (executable-find "hc"))
  (herdr-test-app--last-terminal-exit nil))

(ert-deftest herdr-test-app-sync-stall-unchanged-baseline ()
  "A quiet Core returns exactly the same sequence and document on reconnect."
  (save-window-excursion
    (let* ((app (herdr-app-start 'quiet 'quiet))
           (transport (herdr-test-app--ready-app app))
           (session (herdr-app-session app))
           (slot (herdr-session-document session nil "herdr-app"))
           (snapshot (herdr-test-app--terminal-snapshot))
           (doc '(("version" . 1) ("value" . (("spaces" . []))))))
      (unwind-protect
          (progn
            (herdr-session-set-document-request-port session (lambda (&rest _) 42))
            (herdr-session-apply-snapshot session snapshot)
            (herdr-session-document-get-result session slot doc)
            (herdr-session-transport-lost session "stall")
            (setf (herdr-transport-connection-generation transport) 2)
            (cl-letf (((symbol-function 'herdr-transport-call)
                       (lambda (_ method &rest _)
                         (pcase method
                           ("events.subscribe" (cons '("channel" . 9) snapshot))
                           ("machine.list" '(("machines" . [])))))))
              (herdr-session-reconnect session transport))
            (with-current-buffer herdr-layout-side-window-buffer-name
              (should (equal header-line-format " Herdr: stale")))
            (herdr-session-document-get-result session slot doc)
            (with-current-buffer herdr-layout-side-window-buffer-name
              (should-not header-line-format))
            (should (eq 'ready (herdr-layout-ui-connection-state
                                (herdr-layout-ui-state (herdr-app-layout app)))))
            (should-not (herdr-runtime-errors (herdr-app-runtime app))))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-sync-stall-alias-rebinding ()
  "A reused alias starts with empty state, even with identical uptime."
  (herdr-test-app--alias-rebinding 50))

(ert-deftest herdr-test-app-sync-stall-alias-equal-version ()
  "A delayed write cannot cross an alias change even at the same version."
  (herdr-test-app--alias-rebinding 1))

(defun herdr-test-app--alias-rebinding (old-version)
  "Replace a remote Core at OLD-VERSION with another at version one."
  (save-window-excursion
    (let* ((app (herdr-app-start 'remote 'remote))
           (session (herdr-app-session app))
           (old "{\"spaces\":[{\"id\":\"s\",\"name\":\"Old\",\"tabs\":[]}]}")
           retired requests)
      (unwind-protect
          (cl-labels
              ((route (id)
                 (herdr-session-machine-list-result
                  session `(("machines" . [(("name" . "box") ("id" . ,id)
                                            ("state" . "connected") ("since_ms" . 42))]))))
               (reply (id version value)
                 (herdr-session-submit-event
                  session (list :type 'transport/message :source 'transport :session-id 'remote
                                :context '(:connection-generation 1 :subscription-epoch 1)
                                :payload (list :reply `(("id" . ,id)
                                                        ("result" . (("version" . ,version)
                                                                     ("value" . ,value))))))))
               (projected ()
                 (cl-find "box" (plist-get (herdr-layout-ui-projection
                                            (herdr-layout-ui-state (herdr-app-layout app)))
                                           :documents)
                          :key (lambda (doc) (plist-get doc :machine)) :test #'equal)))
            (herdr-test-app--ready-app app)
            (herdr-session-apply-snapshot session '(("seq" . 1) ("terminals" . [])))
            (herdr-session-set-document-request-port
             session (lambda (_ request) (push request requests) (length requests)))
            (route "core-a")
            (reply 1 old-version old)
            (setq retired (herdr-session-document session "box"))
            (should (= old-version (plist-get (projected) :version)))
            (herdr-session-request-document-get session "box")
            (herdr-session-request-document-set session "box" "herdr-app" old old-version)
            (route "core-b")
            (should (equal "core-b" (plist-get (car requests) :machine-id)))
            (should-not (plist-get (projected) :shared-model))
            (should-not (herdr-session-app-document-raw-value
                         (herdr-session-document session "box")))
            (should-error (herdr-session-request-document-set session "box" "herdr-app" old old-version)
                          :type 'herdr-session-document-error)
            (reply 4 1 (if (= old-version 1)
                           '(("spaces" . [(("id" . "new") ("name" . "New") ("tabs" . []))]))
                         "{\"spaces\":[]}"))
            (reply 2 51 old)
            (reply 3 52 old)
            (herdr-session-document-get-result
             session retired `(("version" . 53) ("value" . ,old)))
            (herdr-session-document-set-result session retired '(("version" . 54)))
            (should (= 4 (length requests)))
            (when (= old-version 1)
              (should-error (herdr-session-request-document-set
                             session "box" "herdr-app" old old-version)
                            :type 'herdr-session-document-error)
              (route "core-b")
              (should-error (herdr-session-request-document-set
                             session "box" "herdr-app" old old-version "core-a")
                            :type 'herdr-session-document-error)
              (should (= 4 (length requests)))
              (herdr-commands-submit
               'herdr-space-rename
               '(:space-key (:machine-id "core-b" :space-id "new") :name "Renamed"))
              (should (= 5 (length requests)))
              (should (equal "box" (cdr (assoc "on" (plist-get (car requests) :params)))))
              (should (equal "core-b" (plist-get (car requests) :machine-id))))
            (should (equal "core-b" (plist-get (projected) :machine-id)))
            (should (= 1 (plist-get (projected) :version)))
            (should (= 1 (herdr-session-app-document-version
                          (herdr-session-document session "box")))))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-sync-stall-document-timeout ()
  "Successful machine polls cannot mask an unanswered recovery read."
  (herdr-test-app--document-recovery 'timeout))

(ert-deftest herdr-test-app-sync-stall-document-timeout-exhaustion ()
  "Exhaust the read budget without replaying or retiring a concurrent write."
  (herdr-test-app--document-recovery 'exhaustion))

(ert-deftest herdr-test-app-sync-stall-notification-before-write-reply ()
  "An invalidation after exhaustion must survive a later CAS acknowledgement."
  (herdr-test-app--document-recovery 'pending-write))

(ert-deftest herdr-test-app-sync-stall-write-after-fresh-read ()
  "A delayed acknowledgement cannot replace a newer recovered layout."
  (herdr-test-app--document-recovery 'late-write))

(ert-deftest herdr-test-app-sync-stall-growing-recovery-frame ()
  "A single growing reply outlives the entire read retry budget."
  (herdr-test-app--document-recovery 'slow-read))

(ert-deftest herdr-test-app-sync-stall-unrelated-partial-frames ()
  "Repeated short bursts of unrelated traffic cannot hide a lost read."
  (herdr-test-app--document-recovery 'bursts))

(ert-deftest herdr-test-app-sync-stall-document-recovery ()
  (herdr-test-app--document-recovery 'retry))

(ert-deftest herdr-test-app-sync-stall-document-catch-up ()
  (herdr-test-app--document-recovery 'catch-up))

(ert-deftest herdr-test-app-sync-stall-document-catch-up-error ()
  (herdr-test-app--document-recovery 'catch-up-error))

(ert-deftest herdr-test-app-sync-stall-document-catch-up-behind ()
  (herdr-test-app--document-recovery 'catch-up-behind))

(ert-deftest herdr-test-app-sync-stall-document-regression ()
  (herdr-test-app--document-recovery 'regression))

(ert-deftest herdr-test-app-sync-stall-document-missed-denied ()
  (herdr-test-app--document-recovery 'missed-denied))

(ert-deftest herdr-test-app-sync-stall-document-missed-late-success ()
  (herdr-test-app--document-recovery 'missed-late-success))

(ert-deftest herdr-test-app-sync-stall-document-missed-late-error ()
  (herdr-test-app--document-recovery 'missed-late-error))

(ert-deftest herdr-test-app-sync-stall-document-missed-send-error ()
  (herdr-test-app--document-recovery 'missed-send-error))

(ert-deftest herdr-test-app-sync-stall-document-missed-no-id ()
  (herdr-test-app--document-recovery 'missed-no-id))

(ert-deftest herdr-test-app-sync-stall-document-initial-send-error ()
  (herdr-test-app--document-recovery 'initial-send-error))

(ert-deftest herdr-test-app-sync-stall-core-change-handshake ()
  "Neither explicit startup nor automatic retry may publish a foreign relay."
  (let* ((app (herdr-app-start 'identity 'identity))
         (session (herdr-app-session app))
         (transport (herdr-app-transport app))
         (native-comp-enable-subr-trampolines nil)
         (id "replacement")
         (starts 0) sent states)
    (unwind-protect
        (progn
          (herdr-test-app--set-session-core session)
          (setf (herdr-app-ever-connected-p app) t)
          (cl-letf (((symbol-function 'make-process)
                     (lambda (&rest _)
                       (make-pipe-process :name "identity-test" :noquery t)))
                    ((symbol-function 'process-send-string)
                     (lambda (process bytes)
                       (if (string-prefix-p "{" bytes)
                           (progn
                             (cl-incf starts)
                             (herdr-transport--process-filter
                              process
                              (concat
                               (json-encode
                                `(("id" . 0)
                                  ("result" .
                                   (("framed" . t)
                                    ("core" . (("id" . ,id)))
                                    ("generation" . ,herdr-transport-api-generation)
                                    ("version" . ,herdr-transport-minimum-core-version)
                                    ("methods" . ,(vconcat herdr-transport-required-methods))))))
                               "\n"))
                             ;; Reenter before transport-start returns to App.
                             (push (herdr-transport-state transport) states)
                             (unless (equal id "core-app-test")
                               (ignore-errors
                                 (herdr-transport-request-async transport "terminal.run" nil))))
                         (push bytes sent))))
                    ((symbol-function 'herdr-transport-call)
                     (lambda (_ method &rest _)
                       (push method sent)
                       (pcase method
                         ("events.subscribe" '(("channel" . 9) ("seq" . 1) ("terminals" . [])))
                         ("machine.list" '(("machines" . [])))))))
            (should-error (herdr-app-connect app :hc-path "/bin/sh")
                          :type 'herdr-transport-protocol-error)
            (should (= starts 1))
            (should-not sent)
            (should (string-match-p "Core identity changed"
                                    (format "%s" (herdr-app-last-error app))))
            (herdr-app--request-auto-reconnect app)
            (dotimes (_ 2)
              (setf (herdr-app-reconnect-not-before app) nil)
              (herdr-app-lifecycle-tick app)
              (should (herdr-app-reconnect-pending-p app))
              (should-not sent))
            (should (= starts 3))
            (should-not (memq 'connected states))
            (setq id "core-app-test")
            (setf (herdr-app-reconnect-not-before app) nil)
            (herdr-app-lifecycle-tick app)
            (should (herdr-session-subscribed session))
            (should (member "events.subscribe" sent))
            (should-not (herdr-app-reconnect-pending-p app))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-sync-stall-document-core-change ()
  (herdr-test-app--document-recovery 'core-change))

(cl-defun herdr-test-app--document-recovery (scenario)
  "Exercise SCENARIO with a same-sequence reconnect and cached layout."
  (save-window-excursion
    (let* ((app (herdr-app-start 'recovery 'recovery))
           (transport (herdr-test-app--ready-app app))
           (session (herdr-app-session app))
           (slot (herdr-session-document session nil "herdr-app"))
           (snapshot '(("seq" . 7) ("terminals" . []) ("channel" . 9)))
           (now (float-time))
           (native-comp-enable-subr-trampolines nil)
           (ticket 0))
      (unwind-protect
          (cl-labels
              ((reply (generation epoch body &optional retired id)
                 (let ((event
                        (list :type 'transport/message :source 'transport
                              :session-id 'recovery
                              :context (list :connection-generation generation
                                             :subscription-epoch epoch)
                              :payload (list :reply (cons (cons "id" (or id ticket)) body)))))
                   (if retired
                       (herdr-session-submit-event session event)
                     (herdr-app-dispatch-descriptor
                      (herdr-app-runtime app) 'transport-message event generation generation))))
               (notify-newer ()
                  (herdr-session-handle-notification
                   session '(("method" . "event")
                             ("params" . (("seq" . 8) ("type" . "doc")
                                          ("data" . (("name" . "herdr-app") ("version" . 3))))))
                   '(:connection-generation 2 :subscription-epoch 2)))
               (check-stale ()
                 (with-current-buffer herdr-layout-side-window-buffer-name
                   (should (equal " Herdr: stale" header-line-format))
                   (should (string-match-p "Cached" (buffer-string))))))
            (herdr-app-install-binding (herdr-app-runtime app) 'transport-message 1 1)
            (herdr-session-set-document-request-port
             session (lambda (_ _request)
                       (when (and (= ticket 1) (eq scenario 'initial-send-error))
                         (error "initial send failed"))
                       (cl-incf ticket)))
            (herdr-session-apply-snapshot session snapshot)
            (reply 1 1 `(("result" . (("version" . ,(if (eq scenario 'regression) 5 1))
                                      ("value" . "{\"spaces\":[{\"id\":\"a\",\"name\":\"Cached\",\"tabs\":[]}]}")))))
            (herdr-session-transport-lost session "stall")
            (check-stale)
            (herdr-app-unbind-lifecycle (herdr-app-runtime app) 'connection 1)
            (setf (herdr-transport-connection-generation transport) 2
                  (herdr-app-reconnect-pending-p app) t)
            (when (eq scenario 'core-change)
              (setf (herdr-transport-process transport)
                    (make-pipe-process :name "foreign" :noquery t)
                    (herdr-transport-hello transport)
                    '(("core" . (("id" . "replacement"))))))
            (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                      ((symbol-function 'herdr-transport-call)
                       (lambda (_ method &rest _)
                         (pcase method
                           ("events.subscribe" snapshot)
                           ("machine.list" '(("machines" . [])))))))
              (herdr-app-lifecycle-tick app))
            (when (eq scenario 'core-change)
              (check-stale)
              (should-not (herdr-session-subscribed session))
              (should (equal "core-app-test" (herdr-session-core-id session)))
              (should (equal "core-app-test" (herdr-session-app-document-core-id slot)))
              (should (= 1 ticket))
              (should (string-match-p "Core identity changed"
                                      (format "%s" (herdr-app-last-reconnect-error app))))
              (let ((native-comp-enable-subr-trampolines nil) sent)
                (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "New"))
                          ((symbol-function 'process-send-string)
                           (lambda (_ bytes)
                             (push bytes sent)
                             (error "Unexpected business RPC"))))
                  (should (herdr-layout-frame-mode-active-p (selected-frame)))
                  (ignore-errors (call-interactively #'alita-herdr-space-new))
                  (should-not sent)
                  (should-error
                   (herdr-transport-request-async transport "doc.set" nil)
                   :type 'herdr-transport-lost)
                  (should-not sent)
                  (should-not (eq 'connected (herdr-transport-state transport)))))
              (cl-return-from herdr-test-app--document-recovery nil))
            (should (herdr-session-subscribed session))
            (when (eq scenario 'initial-send-error)
              (check-stale)
              (should (string-match-p "initial send failed"
                                      (format "%s" (herdr-app-last-reconnect-error app))))
              (herdr-session-set-document-request-port session (lambda (&rest _) (cl-incf ticket)))
              (should (herdr-session-request-document-get session nil)))
            (should (= ticket 2))
            ;; Even a reused request id cannot validate a retired response.
            (dolist (scope '((1 1) (2 1)))
              (reply (car scope) (cadr scope)
                     '(("result" . (("version" . 99) ("value" . :null)))) t)
              (let ((context (list :connection-generation (car scope)
                                   :subscription-epoch (cadr scope))))
                (herdr-session-submit-event
                 session (list :type 'transport/closed :source 'transport
                               :session-id 'recovery :context context))
                (should (eq 'ready (herdr-session-state session)))
                (herdr-session-document-get-result
                 session slot '(("version" . 99) ("value" . :null)) context))
              (should (herdr-session-app-document-loading slot)))
            (check-stale)
            (when (memq scenario '(missed-denied missed-late-success missed-late-error
                                   missed-send-error missed-no-id))
              (let ((port (herdr-session-document-request-port session)))
                (pcase scenario
                  ('missed-send-error
                   (herdr-session-set-document-request-port
                    session (lambda (&rest _) (error "send failed"))))
                  ('missed-no-id
                   (herdr-session-set-document-request-port session #'ignore)))
                (herdr-session-handle-missed session snapshot)
                (herdr-session-set-document-request-port session port))
              (unless (memq scenario '(missed-late-success missed-late-error))
                (reply 2 2 '(("result" . (("version" . 2) ("value" . :null)))) nil 2)
                (check-stale)
                (should (= 1 (herdr-session-app-document-version slot)))
                (when (eq scenario 'missed-denied)
                  (should (herdr-session-app-document-loading slot))
                  (should-not (herdr-app-last-reconnect-error app))
                  (reply 2 2 '(("error" . (("message" . "denied-missed"))))))
                (check-stale)
                (should (herdr-app-last-reconnect-error app))
                (should-not (herdr-session-app-document-loading slot))
                (should (herdr-session-request-document-get session nil "herdr-app"))))
            (when (memq scenario '(timeout exhaustion pending-write late-write bursts))
              (unless (eq scenario 'timeout)
                (herdr-session-request-document-set
                 session nil "herdr-app" (herdr-session-app-document-raw-value slot)))
              (let ((poll 100)
                    (output (herdr-transport-frame-encode 7 herdr-transport-frame-data "output")))
                (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                          ((symbol-function 'herdr-transport-request-async)
                           (lambda (_ method &rest _)
                             (should (equal method "machine.list"))
                             (list :id (cl-incf poll)))))
                  (dotimes (n (if (eq scenario 'timeout) 16 90))
                    (when (eq scenario 'bursts)
                      (pcase (mod n 5)
                        (0 (herdr-transport-feed transport (substring output 0 1)))
                        (1 (herdr-transport-feed transport (substring output 1 3)))
                        (2 (herdr-transport-feed transport (substring output 3)))))
                    (cl-incf now)
                    (herdr-app-lifecycle-tick app)
                    (when (herdr-app-machine-list-in-flight app)
                      (herdr-transport-feed
                       transport (herdr-transport-frame-encode
                                  0 herdr-transport-frame-data
                                  (format "{\"id\":%d,\"result\":{\"machines\":[]}}" poll)))
                      (should-not (herdr-app-machine-list-in-flight app)))))
                (should (> poll 101)))
              (unless (eq scenario 'timeout)
                (should (= ticket 5))
                (should-not (herdr-session-app-document-loading slot))
                (should (string-match-p "exhausted" (format "%s" (herdr-app-last-reconnect-error app))))
                (check-stale)
                (when (memq scenario '(pending-write late-write))
                  (notify-newer)
                  (should (= ticket 6)))
                (unless (eq scenario 'late-write)
                  (reply 2 2 '(("result" . (("version" . 2)))) nil 3)
                  (should (= 2 (herdr-session-app-document-version slot))))
                (check-stale))
              (should (= ticket (pcase scenario ('timeout 3) ((or 'exhaustion 'bursts) 5) (_ 6))))
              (check-stale)
              (should (string-match-p "doc.get" (format "%s" (herdr-app-last-reconnect-error app))))
              (when (memq scenario '(timeout exhaustion bursts))
                (notify-newer))
              (let ((event (herdr-session-last-event session))
                    (transition (herdr-session-last-transition session)))
                (reply 2 2 '(("result" . (("version" . 99) ("value" . :null)))) nil 2)
                (should (eq event (herdr-session-last-event session)))
                (should (eq transition (herdr-session-last-transition session))))
              (when (eq scenario 'timeout)
                (reply 2 2 '(("result" . (("version" . 2) ("value" . :null))))))
              (should (= ticket (if (eq scenario 'timeout) 4 6)))
              (check-stale))
            (pcase scenario
              ('regression
               (reply 2 2 '(("result" . (("version" . 1) ("value" . :null)))))
               (check-stale)
               (should (eq 'error (herdr-session-app-document-status slot)))
               (should (= 5 (herdr-session-app-document-version slot)))
               (should (string-match-p "regress.*5.*1"
                                       (format "%s" (herdr-app-last-reconnect-error app))))
               (herdr-session-request-document-get session nil "herdr-app"))
              ((or 'catch-up 'catch-up-error 'catch-up-behind)
               (herdr-session-handle-notification
                session '(("method" . "event")
                          ("params" . (("seq" . 8) ("type" . "doc")
                                       ("data" . (("name" . "herdr-app") ("version" . 3))))))
                '(:connection-generation 2 :subscription-epoch 2))
               (reply 2 2 '(("result" . (("version" . 2) ("value" . :null)))))
               (should (= ticket 3))
               (check-stale)
               (should (herdr-session-app-document-loading slot))
               (should (= 1 (herdr-session-app-document-version slot)))
               (when (eq scenario 'catch-up-behind)
                 (reply 2 2 '(("result" . (("version" . 2) ("value" . :null)))))
                 (check-stale)
                 (should (= ticket 3))
                 (should (eq 'error (herdr-session-app-document-status slot)))
                 (should (herdr-app-last-reconnect-error app))
                 (herdr-session-request-document-get session nil "herdr-app"))
               (when (eq scenario 'catch-up-error)
                 (reply 2 2 '(("error" . (("message" . "catch-up-denied")))))
                 (check-stale)
                 (should (eq 'error (herdr-session-app-document-status slot)))
                 (should (string-match-p "catch-up-denied"
                                         (format "%s" (herdr-app-last-reconnect-error app))))
                 (herdr-session-request-document-get session nil "herdr-app")))
              ('retry
               (reply 2 2 '(("error" . (("message" . "denied-document")))))
               (should (eq 'error (herdr-session-app-document-status slot)))
               (check-stale)
               (with-current-buffer "*Messages*"
                 (should (string-match-p "stale.*denied-document" (buffer-string))))
               (herdr-session-request-document-get session nil "herdr-app")
               (reply 2 2 '(("result" . (("version" . 2) ("value" . "{")))))
               (should (eq 'error (herdr-session-app-document-status slot)))
               (check-stale)
               (should (herdr-app-last-reconnect-error app))
               (herdr-session-request-document-get session nil "herdr-app")))
            (if (eq scenario 'slow-read)
                (let ((frame (herdr-transport-frame-encode
                              0 herdr-transport-frame-data
                              "{\"id\":2,\"result\":{\"version\":3,\"value\":{\"spaces\":[{\"id\":\"a\",\"name\":\"Fresh\",\"tabs\":[]}]}}}")))
                  (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                            ((symbol-function 'herdr-transport-request-async)
                             (lambda (&rest _) '(:id 101))))
                    (dotimes (n 7)
                      (herdr-transport-feed transport (substring frame n (1+ n)))
                      (cl-incf now 10)
                      (herdr-app-lifecycle-tick app)
                      (check-stale))
                    (herdr-transport-feed transport (substring frame 7)))
                  (should (= 2 ticket))
                  (should (= 2 (herdr-transport-connection-generation transport))))
              (reply 2 2 `(("result" . (("version" . ,(if (eq scenario 'regression) 6 3))
                                        ("value" . "{\"spaces\":[{\"id\":\"a\",\"name\":\"Fresh\",\"tabs\":[]}]}"))))))
            (pcase scenario
              ('late-write (reply 2 2 '(("result" . (("version" . 2)))) nil 3))
              ('timeout (reply 2 2 '(("error" . (("message" . "late")))) nil 2))
              ('missed-late-success
               (reply 2 2 '(("result" . (("version" . 2) ("value" . :null)))) nil 2))
              ('missed-late-error
               (reply 2 2 '(("error" . (("message" . "obsolete")))) nil 2)))
            (should (eq 'ready (herdr-session-app-document-status slot)))
            (should (= (if (eq scenario 'regression) 6 3)
                       (herdr-session-app-document-version slot)))
            (should-not (herdr-app-last-reconnect-error app))
            (with-current-buffer herdr-layout-side-window-buffer-name
              (should-not header-line-format)
              (should (string-match-p "Fresh" (buffer-string))))
            (should-not (herdr-runtime-errors (herdr-app-runtime app))))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-sync-stall-retries-after-unanswered-poll ()
  "A live connection with no replies becomes visibly stale and retries."
  (let* ((app (herdr-app-start 'stall 'stall))
         (transport (herdr-test-app--ready-app app "t1"))
         (session (herdr-app-session app))
         (now 100.0)
         (native-comp-enable-subr-trampolines nil)
         requests)
    (unwind-protect
        (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                  ((symbol-function 'herdr-transport-request-async)
                   (lambda (_ method _params)
                     (push method requests)
                     '(:id 101))))
          (setf (herdr-app-ever-connected-p app) t)
          (dolist (binding '(transport-message transport-closed transport-error))
            (herdr-app-install-binding (herdr-app-runtime app) binding 1 1))
          (dotimes (_ 5) (herdr-app-lifecycle-tick app))
          (should (equal requests '("machine.list")))
          ;; Even a long pause in Emacs counts as only one observation.
          (setq now 200.0)
          (herdr-app-lifecycle-tick app)
          (should (eq 'ready (herdr-session-state session)))
          (setq now 211.0)
          (herdr-app-lifecycle-tick app)
          (should (eq 'lost (herdr-session-state session)))
          (should (string-match-p "machine.list" (herdr-session-last-error session)))
          (should (herdr-app-reconnect-pending-p app))
          (should-not (process-live-p (herdr-transport-process transport)))
          (setf (herdr-app-connection-options app)
                '(:hc-path "/nonexistent/t44-hc"))
          (with-temp-buffer
            (insert "unsaved")
            (goto-char 3)
            (setq now 213.0)
            (herdr-app-lifecycle-tick app)
            (should (= 1 (herdr-app-reconnect-failures app)))
            (should (herdr-app-reconnect-pending-p app))
            (should (herdr-session-terminal session "t1"))
            (should (equal (buffer-string) "unsaved"))
            (should (= (point) 3))
            (should (equal requests '("machine.list")))
            (with-current-buffer "*Messages*"
              (should (string-match-p "stale.*t44-hc" (buffer-string))))
            ;; The next handshake succeeds but Core refuses the subscription.
            (cl-letf (((symbol-function 'herdr-transport-start)
                       (lambda (current &rest _)
                         (herdr-transport-connect current #'ignore #'ignore)
                         (herdr-transport-connected current)))
                      ((symbol-function 'herdr-transport-call)
                       (lambda (_ method &rest _args)
                         (push method requests)
                         (signal 'herdr-transport-rpc-error '("denied-t44")))))
              (setq now 215.0)
              (herdr-app-lifecycle-tick app)
              (setq now 215.5)
              (herdr-app-lifecycle-tick app))
            (should (= 1 (cl-count "events.subscribe" requests :test #'equal)))
            (should (cl-every (lambda (method)
                                (member method '("machine.list" "events.subscribe")))
                              requests))
            (should (herdr-app-reconnect-pending-p app))
            (with-current-buffer "*Messages*"
              (should (string-match-p "stale.*denied-t44" (buffer-string))))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-sync-stall-slow-frames-and-idle ()
  "Slow partial frames, transient backlog and idle polls keep one generation."
  (let* ((app (herdr-app-start 'slow 'slow))
         (transport (herdr-test-app--ready-app app))
         (now 100.0)
         (native-comp-enable-subr-trampolines nil)
         (id 0)
         (frame (herdr-transport-frame-encode
                 7 herdr-transport-frame-data (make-string 1100000 ?x)))
         (start 0))
    (unwind-protect
        (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                  ((symbol-function 'herdr-transport-request-async)
                   (lambda (&rest _) (list :id (cl-incf id)))))
          (setf (herdr-app-ever-connected-p app) t)
          (dotimes (_ 5) (herdr-app-lifecycle-tick app))
          (dolist (end (list 1 3 100 1099999 (1- (length frame))))
            (herdr-transport-feed transport (substring frame start end))
            (setq start end now (+ now 11))
            (herdr-app-lifecycle-tick app)
            (should (eq 'connected (herdr-transport-state transport))))
          ;; Each sample sees the same prefix length, but of a new frame.
          (dotimes (_ 3)
            (herdr-transport-feed transport (concat (substring frame start)
                                                   (substring frame 0 start)))
            (cl-incf now 11)
            (herdr-app-lifecycle-tick app)
            (should (eq 'connected (herdr-transport-state transport))))
          ;; Cross twice more, then grow only this same frame.
          (dotimes (_ 2)
            (herdr-transport-feed transport (concat (substring frame start)
                                                   (substring frame 0 10)))
            (setq start 10)
            (cl-incf now 11)
            (herdr-app-lifecycle-tick app))
          (dotimes (_ 5)
            (herdr-transport-feed transport (substring frame start (1+ start)))
            (cl-incf start)
            (cl-incf now 11)
            (herdr-app-lifecycle-tick app)
            (should (eq 'connected (herdr-transport-state transport))))
          (herdr-transport-feed transport (substring frame start))
          ;; Briefly delayed reply after a large frame, then normal idle.
          (dotimes (_ 3)
            (cl-incf now 11)
            (herdr-app-lifecycle-tick app)
            (herdr-transport-feed
             transport (herdr-transport-frame-encode
                        0 herdr-transport-frame-data
                        (format "{\"id\":%d,\"result\":{\"machines\":[]}}" id)))
            (should-not (herdr-app-machine-list-in-flight app))
            (cl-incf now 120)
            (dotimes (_ 5) (herdr-app-lifecycle-tick app)))
          (should (= id 4))
          (should (= 1 (herdr-transport-connection-generation transport)))
          (should-not (herdr-app-reconnect-pending-p app)))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-sync-stall-unrelated-traffic ()
  "Even ongoing PTY traffic with partial tails cannot replace a poll reply."
  (dolist (prefix '(0 3 4))
    (let* ((app (herdr-app-start 'busy 'busy))
           (transport (herdr-test-app--ready-app app))
           (frame (herdr-transport-frame-encode 7 herdr-transport-frame-data "pty"))
           (now 100.0)
           (native-comp-enable-subr-trampolines nil))
      (unwind-protect
          (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                    ((symbol-function 'herdr-transport-request-async)
                     (lambda (&rest _) '(:id 42))))
            (setf (herdr-app-ever-connected-p app) t)
            (herdr-transport-feed transport (substring frame 0 prefix))
            (dotimes (_ 5) (herdr-app-lifecycle-tick app))
            (cl-loop for tick below (if (zerop prefix) 2 12)
                     while (eq 'connected (herdr-transport-state transport))
                     do (herdr-transport-feed
                         transport
                         (cond
                          ((/= prefix 4)
                           (concat (substring frame prefix) (substring frame 0 prefix)))
                          ((cl-evenp tick)
                           (concat (substring frame 4) (substring frame 0 3)))
                          (t (substring frame 3 4))))
                     (cl-incf now 11)
                     (herdr-app-lifecycle-tick app))
            (should (herdr-app-reconnect-pending-p app)))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-sync-stall-partial-frame-and-retired-close ()
  "An old close cannot cancel a current poll behind a stuck frame."
  (let* ((app (herdr-app-start 'partial 'partial))
         (transport (herdr-test-app--ready-app app))
         (now 100.0)
         (native-comp-enable-subr-trampolines nil))
    (unwind-protect
        (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                  ((symbol-function 'herdr-transport-request-async)
                   (lambda (&rest _) '(:id 42))))
          (setf (herdr-app-ever-connected-p app) t)
          (dotimes (_ 5) (herdr-app-lifecycle-tick app))
          (herdr-transport-feed transport (unibyte-string 0 0 0))
          (herdr-transport-deliver transport 'closed '(:generation 0 :reason "late"))
          (should-not (herdr-app-reconnect-pending-p app))
          (dotimes (_ 2)
            (cl-incf now 11)
            (herdr-app-lifecycle-tick app)
            (should (eq 'connected (herdr-transport-state transport))))
          (cl-incf now 11)
          (herdr-app-lifecycle-tick app)
          (should (herdr-app-reconnect-pending-p app)))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-machine-poll-cadence-and-single-flight ()
  "Machine polling runs every five ticks and never overlaps."
  (let ((app nil)
        (scheduled nil)
        (requests nil)
        (next-id 100))
    (unwind-protect
        (cl-letf
            (((symbol-function 'run-at-time)
              (lambda (delay repeat function &rest arguments)
                (push (list delay repeat function arguments) scheduled)
                nil))
             ((symbol-function 'herdr-transport-request-async)
              (lambda (_transport method _params)
                (push method requests)
                (prog1
                    (list :id next-id)
                  (setq next-id (1+ next-id))))))
          (setq app
                (herdr-app-start
                 'machine-poll-session
                 'machine-poll-layout))
          (let ((transport (herdr-test-app--ready-app app "t1")))
            (dotimes (_ 4)
              (herdr-app-lifecycle-tick app))
            (should-not (member "machine.list" requests))
            (herdr-app-lifecycle-tick app)
            (should (= 1
                       (cl-count
                        "machine.list" requests
                        :test #'equal)))
            (should (herdr-app-machine-list-in-flight app))
            (herdr-app--request-machine-list app)
            (dotimes (_ 4)
              (herdr-app-lifecycle-tick app))
            (herdr-app-lifecycle-tick app)
            (should (= 1
                       (cl-count
                        "machine.list" requests
                        :test #'equal)))
            (herdr-app--machine-list-response
             app transport
             (list
              :generation 1
              :reply
              '((id . 100)
                (result ("machines" . [])))))
            (should-not (herdr-app-machine-list-in-flight app))
            ;; A Terminal callback requests the same asynchronous check now.
            (herdr-app--session-notification-port
             app (herdr-app-session app)
             (herdr-session-publish-notification
              (herdr-app-session app)
              'session-terminal-transition
              '(:transition (:kind title :terminal "t1")
                :terminal "t1"
                :seq 2)
              nil '(:connection-generation 1
                    :subscription-epoch 1)))
            (should (= 2
                       (cl-count
                        "machine.list" requests
                        :test #'equal)))
            (should (= 1 (length scheduled)))))
      (when (and app (herdr-app-active-p))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-stale-machine-result-is-discarded ()
  "A machine result from an old connection generation changes no state."
  (let ((app nil)
        (next-id 200))
    (unwind-protect
        (cl-letf
            (((symbol-function 'run-at-time)
              (lambda (&rest _arguments) nil))
             ((symbol-function 'herdr-transport-request-async)
              (lambda (&rest _arguments)
                (prog1 (list :id next-id)
                  (setq next-id (1+ next-id))))))
          (setq app
                (herdr-app-start
                 'machine-stale-session
                 'machine-stale-layout))
          (let* ((transport
                  (herdr-test-app--ready-app app "t1"))
                 (session (herdr-app-session app))
                 (slot
                  (herdr-session-document
                   session nil "herdr-app")))
            (herdr-session-document-get-result
             session slot
             '(("value" . (("spaces" . [])))
               ("version" . 1)))
            (herdr-app--request-machine-list app)
            (should (herdr-app-machine-list-in-flight app))
            (herdr-app--machine-list-response
             app transport
             (list
              :generation 2
              :reply
              '((id . 200)
                (result
                 ("machines" .
                  [(("name" . "rohan")
                    ("id" . "core-rohan")
                    ("host" . "rohan-host")
                    ("state" . "unreachable")
                    ("since_ms" . 2))])))))
            (should-not (herdr-app-machine-list-in-flight app))
            (should-not (herdr-session-machine session "rohan"))
            (should (eq (herdr-session-app-document-status slot)
                        'ready))
            (should (equal "stale machine.list response"
                           (herdr-session-last-error session)))))
      (when (and app (herdr-app-active-p))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-reattach-candidates-merge-and-single-flight ()
  "Multiple triggers produce one candidate and one supervisor execution."
  (let ((app nil)
        (scheduled 0)
        (attach-calls 0))
    (unwind-protect
        (cl-letf
            (((symbol-function 'run-at-time)
              (lambda (&rest _arguments)
                (setq scheduled (1+ scheduled))
                nil)))
          (setq app
                (herdr-app-start
                 'reattach-merge-session
                 'reattach-merge-layout))
          (herdr-test-app--ready-app app "t1")
          (let* ((attachment
                  (herdr-test-app--lost-attachment app "t1"))
                 (bridge
                  (herdr-app-attachment-bridge attachment))
                 (key
                  (herdr-app--terminal-identity app "t1"))
                 (context '(:connection-generation 1
                            :subscription-epoch 1)))
            (herdr-app--queue-reattach-candidate
             app "t1" 'terminal-lost context)
            (herdr-app--queue-reattach-candidate
             app "t1" 'terminal-restarted context)
            (herdr-app--queue-reattach-candidate
             app "t1" 'machine-recovered context)
            (should (= 1
                       (hash-table-count
                        (herdr-app-reattach-candidates app))))
            (cl-letf
                (((symbol-function 'herdr-app-attach-terminal)
                  (lambda (&rest _arguments)
                    (setq attach-calls (1+ attach-calls))
                    (setf
                     (herdr-terminal-bridge-state bridge)
                     'attaching)
                    (herdr-app--queue-reattach-candidate
                     app "t1" 'duplicate context)
                    (setf
                     (herdr-terminal-bridge-state bridge)
                     'attached)
                    attachment)))
              (herdr-app--evaluate-reattach-candidates app)
              (should (= 1 attach-calls))
              (should-not
               (gethash key
                        (herdr-app-reattach-candidates app)))
              (should-not
               (gethash key
                        (herdr-app-reattach-in-flight app))))
            (should (= 1 scheduled))))
      (when (and app (herdr-app-active-p))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-reattach-machine-gate-and-failure-retry ()
  "Unavailable machines retain candidates; failed attach retries on later tick."
  (let ((app nil)
        (scheduled 0)
        (attach-calls 0))
    (unwind-protect
        (cl-letf
            (((symbol-function 'run-at-time)
              (lambda (&rest _arguments)
                (setq scheduled (1+ scheduled))
                nil)))
          (setq app
                (herdr-app-start
                 'reattach-gate-session
                 'reattach-gate-layout))
          (herdr-test-app--ready-app app "t1")
          (let* ((session (herdr-app-session app))
                 (attachment
                  (herdr-test-app--lost-attachment app "t1"))
                 (bridge
                  (herdr-app-attachment-bridge attachment))
                 (route
                  (herdr-session-machine session nil)))
            (setf (plist-get route :state) 'unavailable)
            (herdr-app--queue-reattach-candidate
             app "t1" 'machine-recovered)
            (herdr-app--evaluate-reattach-candidates app)
            (should (= 0 attach-calls))
            (should (= 1
                       (hash-table-count
                        (herdr-app-reattach-candidates app))))
            (setf (plist-get route :state) 'available)
            (cl-letf
                (((symbol-function 'herdr-app-attach-terminal)
                  (lambda (&rest _arguments)
                    (setq attach-calls (1+ attach-calls))
                    (if (= attach-calls 1)
                        (progn
                          (herdr-session-reserve-attach
                           session "t1")
                          (setf
                           (herdr-terminal-bridge-attach-epoch bridge)
                           (1+ (herdr-terminal-bridge-attach-epoch
                                bridge))
                           (herdr-terminal-bridge-state bridge)
                           'lost)
                          (signal
                           'herdr-app-terminal-error
                           '("simulated attach failure")))
                      (setf
                       (herdr-terminal-bridge-state bridge)
                       'attached)
                      attachment))))
              (herdr-app--evaluate-reattach-candidates app)
              (should (= 1 attach-calls))
              (should (= 1
                         (hash-table-count
                          (herdr-app-reattach-candidates app))))
              (herdr-app--evaluate-reattach-candidates app)
              (should (= 2 attach-calls))
              (should (= 0
                         (hash-table-count
                          (herdr-app-reattach-candidates app))))))
          (should (= 1 scheduled)))
      (when (and app (herdr-app-active-p))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-reattach-exclusions-and-reconnect-submit-only ()
  "Detached, ended and removed views never auto-attach; reconnect only queues."
  (let ((app nil)
        (attach-calls 0))
    (unwind-protect
        (cl-letf
            (((symbol-function 'run-at-time)
              (lambda (&rest _arguments) nil)))
          (setq app
                (herdr-app-start
                 'reattach-exclusion-session
                 'reattach-exclusion-layout))
          (herdr-test-app--ready-app app "t1")
          (let* ((session (herdr-app-session app))
                 (attachment
                  (herdr-test-app--lost-attachment app "t1"))
                 (bridge
                  (herdr-app-attachment-bridge attachment)))
            (herdr-app--reattach-existing-terminals app)
            (should (= 0 attach-calls))
            (should (= 1
                       (hash-table-count
                        (herdr-app-reattach-candidates app))))
            (setf (herdr-terminal-bridge-state bridge) 'detached)
            (herdr-app--queue-reattach-candidate
             app "t1" 'terminal-detached)
            (should (= 0
                       (hash-table-count
                        (herdr-app-reattach-candidates app))))
            (setf (herdr-terminal-bridge-state bridge) 'ended)
            (herdr-app--queue-reattach-candidate
             app "t1" 'terminal-ended)
            (herdr-app--evaluate-reattach-candidates app)
            (should (= 0 attach-calls))
            (let ((terminal
                   (herdr-session-terminal session "t1")))
              (setf
               (herdr-terminal-bridge-state bridge) 'lost
               (plist-get terminal :state) 'finished))
            (herdr-app--queue-reattach-candidate
             app "t1" 'finished)
            (should (= 0
                       (hash-table-count
                        (herdr-app-reattach-candidates app))))))
      (when (and app (herdr-app-active-p))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-terminal-and-document-callbacks-are-immediate ()
  "Terminal and document callbacks apply before any supervisor tick."
  (let ((app nil)
        (machine-requests 0)
        (next-id 300))
    (unwind-protect
        (cl-letf
            (((symbol-function 'run-at-time)
              (lambda (&rest _arguments) nil))
             ((symbol-function 'herdr-transport-request-async)
              (lambda (_transport method _params)
                (when (equal method "machine.list")
                  (setq machine-requests
                        (1+ machine-requests)))
                (prog1 (list :id next-id)
                  (setq next-id (1+ next-id))))))
          (setq app
                (herdr-app-start
                 'immediate-session
                 'immediate-layout))
          (herdr-test-app--ready-app app "t1")
          (let* ((session (herdr-app-session app))
                 (layout (herdr-app-layout app))
                 (slot
                  (herdr-session-document
                   session nil "herdr-app"))
                 (before-tick
                  (herdr-app-supervisor-tick-count app)))
            (herdr-session-handle-notification
             session
             '(("method" . "event")
               ("params"
                ("seq" . 2)
                ("type" . "title")
                ("terminal" . "t1")
                ("data" . (("title" . "fresh title")))))
             '(:connection-generation 1
               :subscription-epoch 1))
            (should (equal "fresh title"
                           (plist-get
                            (herdr-session-terminal session "t1")
                            :title)))
            (should (= 2 (herdr-session-seq session)))
            (should (= 1 machine-requests))
            (should (= before-tick
                       (herdr-app-supervisor-tick-count app)))
            (herdr-session-document-get-result
             session slot
             '(("value" . (("spaces" . [])))
               ("version" . 9)))
            (should (eq (herdr-session-app-document-status slot)
                        'ready))
            (let ((documents
                   (plist-get
                    (herdr-layout-ui-projection
                     (herdr-layout--state layout))
                    :documents)))
              (should (= 9 (plist-get (car documents) :version)))
              (should (eq (plist-get (car documents) :status)
                          'ready)))
            (should (= 1 machine-requests))
            (should (= before-tick
                       (herdr-app-supervisor-tick-count app)))))
      (when (and app (herdr-app-active-p))
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-pane-host-request-routes-live-terminal ()
  "A visible Pane request attaches its live stable Terminal."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport
              (herdr-test-app--ready-app app "t1"))
             (terminal
              (herdr-session-terminal
               (herdr-app-session app) "t1"))
             (terminal-key (plist-get terminal :key))
             attached resized)
        (cl-letf
            (((symbol-function 'herdr-app-attach-terminal)
              (lambda (_app terminal-id &rest _arguments)
                (setq attached terminal-id)
                'attached))
             ((symbol-function 'herdr-app-resize-terminal)
              (lambda (_app terminal-id columns rows)
                (push (list terminal-id columns rows) resized)
                (cons columns rows))))
          (should
           (= 1
              (herdr-app--sync-visible-pane-host-terminals
               app
               (list
                (list :frame (selected-frame)
                      :tab-key
                      (herdr-layout-tab-key
                       "core-app-test" "space" "tab")
                      :requests
                      (list
                       (list :terminal-key terminal-key
                             :terminal-address "t1"
                             :columns 80
                             :rows 24
                             :binding-status 'bound)))))))
          (should (equal attached "t1"))
          (should-not resized)
          (should
           (gethash terminal-key
                    (herdr-app-pane-host-visible-terminal-keys app)))))
    (herdr-app-stop)))

(ert-deftest herdr-test-app-terminal-drop-staging-survives-detach ()
  "Dropped files survive detach/reattach and vanish when the App stops."
  (skip-unless
   (file-directory-p herdr-ghostel-test-ghostel-lisp-directory))
  (herdr-ghostel-test-prepare-environment)
  (let* ((source-directory (make-temp-file "herdr-app-drop-" t))
         (source (expand-file-name "app shot.png" source-directory))
         (bytes (apply #'unibyte-string (number-sequence 0 255)))
         app root staged engine)
    (unwind-protect
        (progn
          (herdr-test-app--write-bytes source bytes)
          (setq app
                (herdr-app-start 'drop-detach-session
                                 'drop-detach-layout))
          (herdr-test-app--ready-app app "t1")
          (cl-letf
              (((symbol-function 'herdr-transport-call)
                (lambda (&rest _arguments)
                  '(("channel" . 21)
                    ("automatic_input" . t)
                    ("resize_notifications" . t))))
               ((symbol-function 'herdr-transport-register-channel)
                (lambda (&rest _arguments) nil))
               ((symbol-function 'herdr-transport-unregister-channel)
                (lambda (&rest _arguments) nil))
               ((symbol-function 'herdr-transport-close-channel)
                (lambda (&rest _arguments) nil)))
            (let* ((attachment (herdr-app-attach-terminal app "t1"))
                   (bridge (herdr-app-attachment-bridge attachment))
                   (buffer nil)
                   (send-files nil))
              (setq engine (herdr-terminal-bridge-engine bridge)
                    root (herdr-terminal-engine-staging-root engine)
                    buffer (herdr-terminal-engine-owned-buffer engine))
              (should (buffer-live-p buffer))
              (setq send-files
                    (buffer-local-value 'ghostel--send-files-function
                                        buffer))
              (should (functionp send-files))
              (funcall send-files (list source))
              (setq staged
                    (car
                     (cl-remove-if-not
                      #'file-regular-p
                      (directory-files-recursively root ""))))
              (should (file-exists-p staged))
              (should (equal (herdr-test-app--read-bytes staged) bytes))
              (herdr-app-detach-terminal app "t1")
              (should (file-directory-p root))
              (should (file-exists-p staged))
              (setq attachment (herdr-app-reattach-terminal app "t1"))
              (should
               (eq (herdr-terminal-bridge-engine
                    (herdr-app-attachment-bridge attachment))
                   engine))
              (should (file-exists-p staged))
              (herdr-app-stop)
              (setq app nil)
              (should-not (file-directory-p root))
              (should-not (file-exists-p staged)))))
      (when (herdr-app-active-p)
        (herdr-app-stop))
      (when (and root (file-directory-p root))
        (ignore-errors (delete-directory root t)))
      (delete-directory source-directory t))))

;;; herdr-app-integration-tests.el ends here
