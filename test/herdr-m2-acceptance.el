;;; herdr-m2-acceptance.el --- Independent M2 acceptance checks -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests sit outside the normal `make test' selector.
;; A failed test documents a product defect against the frozen M2 contract;
;; production source remains read-only during acceptance.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'herdr-app)
(require 'herdr-session)
(require 'herdr-session-events)
(require 'herdr-session-shared-model)
(require 'herdr-test-helper)

(defconst herdr-m2-acceptance--core-id "core-m2-acceptance")

(defun herdr-m2-acceptance--fixture ()
  "Return the recorded M2 transport fixture directory."
  (expand-file-name
   "test/fixtures/m2-recorded-session-transport.json"
   (herdr-test--project-root)))

(defun herdr-m2-acceptance--read-json (path)
  "Return PATH parsed as an association-list JSON object."
  (with-temp-buffer
    (insert-file-contents path)
    (json-parse-string
     (buffer-substring-no-properties (point-min) (point-max))
     :object-type 'alist
     :array-type 'array
     :null-object :null
     :false-object :false)))

(defun herdr-m2-acceptance--recorded-fixture ()
  "Return the recorded transport fixture."
  (herdr-m2-acceptance--read-json
   (herdr-m2-acceptance--fixture)))

(defun herdr-m2-acceptance--get (object key &optional default)
  "Return KEY from JSON OBJECT, or DEFAULT."
  (let ((cell (and (listp object) (assoc-string key object))))
    (if cell (cdr cell) default)))

(defun herdr-m2-acceptance--list (value)
  "Return JSON array or list VALUE as a list."
  (append value nil))

(defun herdr-m2-acceptance--set-connected-transport (app)
  "Prepare APP's dependency-free transport as connected generation 1."
  (let ((transport (herdr-app-transport app)))
    (setf (herdr-transport-state transport) 'connected
          (herdr-transport-phase transport) 'framed
          (herdr-transport-connection-generation transport) 1
          (herdr-transport-hello transport)
          `(("generation" . 1)
            ("core" . (("id" . ,herdr-m2-acceptance--core-id)
                       ("name" . "m2-acceptance-host")))))
    (herdr-session-set-core
     (herdr-app-session app)
     herdr-m2-acceptance--core-id
     "m2-acceptance-host")
    transport))

(defun herdr-m2-acceptance--transport-call
    (subscribe-results machine-list-result)
  "Return a recorded transport-call callback.
SUBSCRIBE-RESULTS is consumed in order.  MACHINE-LIST-RESULT is returned
for machine.list."
  (let ((remaining (copy-sequence subscribe-results)))
    (lambda (_transport method _params _timeout)
      (pcase method
        ("events.subscribe"
         (unless remaining
           (ert-fail "Unexpected extra events.subscribe call"))
         (pop remaining))
        ("machine.list" machine-list-result)
        (_
         (ert-fail
          (format "Unexpected recorded transport method %s" method)))))))

(defun herdr-m2-acceptance--feed-recorded-frame (transport frame)
  "Feed recorded FRAME through TRANSPORT's real decoder."
  (let ((channel (herdr-transport-json-get frame "channel"))
        (kind (herdr-transport-json-get frame "kind"))
        (payload (herdr-transport-json-get frame "payload")))
    (unless (and (integerp channel)
                 (integerp kind)
                 (stringp payload))
      (ert-fail (format "Malformed recorded frame %S" frame)))
    (herdr-transport-feed
     transport
     (herdr-transport-frame-encode channel kind payload))))

(defun herdr-m2-acceptance--with-app (body-function)
  "Invoke BODY-FUNCTION with an isolated App and always stop it."
  (let ((app nil))
    (unwind-protect
        (progn
          (setq app
                (herdr-app-start
                 'm2-acceptance-session
                 'm2-acceptance-layout))
          (funcall body-function app))
      (when (and app (herdr-app-active-p))
        (herdr-app-stop)))))

(defun herdr-m2-acceptance--projection
    (seq generation epoch state documents &optional terminals)
  "Return a minimal valid M2 projection.
SEQ, GENERATION, EPOCH and STATE define routing.  DOCUMENTS and TERMINALS
are already in projection entry form."
  (list :projection-version 1
        :session-id 'm2-acceptance-session
        :core
        (list :id herdr-m2-acceptance--core-id
              :name "m2-acceptance-host"
              :protocol-generation 1)
        :routing
        (list :connection-generation generation
              :subscription-epoch epoch
              :seq seq
              :state state)
        :terminals terminals
        :documents documents
        :references nil))

(defun herdr-m2-acceptance--terminal-entry (address title)
  "Return a projection Terminal entry for ADDRESS and TITLE."
  (list
   :key (list :core-id herdr-m2-acceptance--core-id
              :address address)
   :record
   (list :key (list :core-id herdr-m2-acceptance--core-id
                    :address address)
         :address address
         :unqualified-address address
         :state 'live
         :availability 'available
         :cwd "/tmp"
         :title title)))

(defun herdr-m2-acceptance--document-entry
    (machine machine-id status version shared-model)
  "Return a projection document entry."
  (list :machine machine
        :machine-id machine-id
        :name "herdr-app"
        :status status
        :version version
        :shared-model shared-model))

(defun herdr-m2-acceptance--unknown-replay-state ()
  "Replay the successful recorded unknown-event path and return observations."
  (let (observations)
    (herdr-m2-acceptance--with-app
     (lambda (app)
       (let* ((fixture (herdr-m2-acceptance--recorded-fixture))
              (session (herdr-app-session app))
              (layout (herdr-app-layout app))
              (runtime (herdr-app-runtime app))
              (transport
               (herdr-m2-acceptance--set-connected-transport app))
              (subscribe-results
               (append
                (list
                 (herdr-m2-acceptance--get
                  fixture "initial_subscribe_result"))
                (herdr-m2-acceptance--list
                 (herdr-m2-acceptance--get
                  fixture "resubscribe_results"))))
              (machine-list
               (herdr-m2-acceptance--get
                fixture "machine_list_result"))
              (frames
               (herdr-m2-acceptance--list
                (herdr-m2-acceptance--get
                 fixture "recorded_channel_frames")))
              (resync-states nil)
              (notifications nil)
              (timer-calls 0)
              (app-resync
               (symbol-function 'herdr-app--session-resync-port))
              (app-notify
               (symbol-function 'herdr-app--session-notification-port)))
         (cl-letf
             (((symbol-function 'herdr-transport-call)
              (herdr-m2-acceptance--transport-call
               subscribe-results machine-list))
              ((symbol-function 'herdr-transport-request-async)
               (lambda (&rest _arguments) nil))
              ((symbol-function 'run-at-time)
               (lambda (&rest _arguments)
                 (setq timer-calls (1+ timer-calls))
                 nil))
              ((symbol-function 'herdr-app--session-notification-port)
               (lambda (current-app current-session descriptor)
                 (push descriptor notifications)
                 (funcall app-notify
                          current-app current-session descriptor)))
              ((symbol-function 'herdr-app--session-resync-port)
               (lambda (current-app current-session request)
                 (push
                  (list :state (herdr-session-state session)
                        :request request)
                  resync-states)
                 (funcall app-resync
                          current-app current-session request))))
           (herdr-session-subscribe session transport nil 5)
           (setq notifications nil)
           (herdr-m2-acceptance--feed-recorded-frame
            transport (aref (vconcat frames) 0))
           (herdr-m2-acceptance--feed-recorded-frame
            transport (aref (vconcat frames) 1))
           (setq observations
                 (list
                  :state (herdr-session-state session)
                  :resync-count (herdr-session-resync-count session)
                  :resync-pending (herdr-session-resync-pending session)
                  :resync-states (nreverse resync-states)
                  :subscription-epoch
                  (herdr-session-subscription-epoch session)
                  :session-seq (herdr-session-seq session)
                  :terminal-title
                  (plist-get
                   (herdr-session-terminal session "t1") :title)
                  :layout-transition
                  (herdr-layout-ui-last-transition
                   (herdr-layout--state layout))
                  :notifications (nreverse notifications)
                  :timer-calls timer-calls
                  :runtime-errors (herdr-runtime-errors runtime)
                  :runtime-queue (herdr-runtime-queue runtime)
                  :runtime-draining
                  (herdr-runtime-draining runtime)))))))
    observations))

(ert-deftest herdr-m2-acceptance-recorded-unknown-event-runtime-replay ()
  "Recorded unknown event degrades once, resyncs immediately and keeps data."
  (let* ((result (herdr-m2-acceptance--unknown-replay-state))
         (resync-state
          (plist-get (car (plist-get result :resync-states)) :state)))
    (should (eq resync-state 'degraded))
    (should (= 1 (plist-get result :resync-count)))
    (should-not (plist-get result :resync-pending))
    (should (= 2 (plist-get result :subscription-epoch)))
    (should (eq (plist-get result :state) 'ready))
    (should (= 21 (plist-get result :session-seq)))
    (should (equal "delivered after resync"
                   (plist-get result :terminal-title)))
    (should (eq (plist-get (plist-get result :layout-transition) :kind)
                'title))
    (should (= 0 (plist-get result :timer-calls)))
    (should-not (plist-get result :runtime-errors))
    (should-not (plist-get result :runtime-queue))
    (should-not (plist-get result :runtime-draining))))

(ert-deftest herdr-m2-acceptance-unknown-event-publishes-no-guessed-transition ()
  "Unknown Terminal semantics must not be published as a Terminal transition."
  (let* ((result (herdr-m2-acceptance--unknown-replay-state))
         (transitions
          (cl-remove-if-not
           (lambda (descriptor)
             (eq (plist-get
                  (plist-get descriptor :payload)
                  :notification-type)
                 'session-terminal-transition))
           (plist-get result :notifications)))
         (bogus
          (cl-find-if
           (lambda (descriptor)
             (let* ((data
                     (plist-get
                      (plist-get descriptor :payload)
                      :data))
                    (transition
                     (plist-get data :transition)))
               (and (null (plist-get data :key))
                    (not (memq
                          (plist-get transition :kind)
                          '(title))))))
           transitions)))
    (unless (null bogus)
      (ert-fail
       (format
        "Unknown Terminal event produced a non-factual transition: %S"
        (plist-get (plist-get bogus :payload) :data))))))

(ert-deftest herdr-m2-acceptance-resubscribe-failure-stays-degraded ()
  "A failed immediate resubscribe stays degraded and creates no new timer."
  (herdr-m2-acceptance--with-app
   (lambda (app)
     (let* ((fixture (herdr-m2-acceptance--recorded-fixture))
            (session (herdr-app-session app))
            (transport
             (herdr-m2-acceptance--set-connected-transport app))
            (lifecycle-timer
             (herdr-app-lifecycle-timer app))
            (subscribe-calls 0)
            (timer-calls 0)
            (initial
             (herdr-m2-acceptance--get
              fixture "initial_subscribe_result"))
            (machine-list
             (herdr-m2-acceptance--get
              fixture "machine_list_result"))
            (unknown-frame
             (aref
              (vconcat
               (herdr-m2-acceptance--get
                fixture "recorded_channel_frames"))
              0)))
       (cl-letf
           (((symbol-function 'herdr-transport-call)
             (lambda (_transport method _params _timeout)
               (pcase method
                 ("events.subscribe"
                  (setq subscribe-calls (1+ subscribe-calls))
                  (pcase subscribe-calls
                    (1 initial)
                    (_
                     (signal
                      'herdr-transport-rpc-error
                      '((("message" . "simulated subscribe failure")))))))
                 ("machine.list" machine-list)
                 (_ nil))))
            ((symbol-function 'herdr-transport-request-async)
             (lambda (&rest _arguments) nil))
            ((symbol-function 'run-at-time)
             (lambda (&rest _arguments)
               (setq timer-calls (1+ timer-calls))
               nil)))
         (herdr-session-subscribe session transport nil 5)
         (herdr-m2-acceptance--feed-recorded-frame
          transport unknown-frame)
         (should (= 2 subscribe-calls))
         (should (= 1 (herdr-session-resync-count session)))
         (should (herdr-session-resync-pending session))
         (should (= 0 timer-calls))
         (should
          (eq lifecycle-timer
              (herdr-app-lifecycle-timer app)))
         (unless (eq (herdr-session-state session) 'degraded)
           (ert-fail
            (format
             "Resubscribe failure left Session in %S instead of degraded"
             (herdr-session-state session)))))))))

(ert-deftest herdr-m2-acceptance-malformed-recorded-json-recovers ()
  "Malformed recorded event JSON degrades and requests immediate recovery."
  (herdr-m2-acceptance--with-app
   (lambda (app)
     (let* ((fixture (herdr-m2-acceptance--recorded-fixture))
            (session (herdr-app-session app))
            (transport
             (herdr-m2-acceptance--set-connected-transport app))
            (subscribe-results
             (list
              (herdr-m2-acceptance--get
               fixture "initial_subscribe_result")))
            (machine-list
             (herdr-m2-acceptance--get
              fixture "machine_list_result"))
            (malformed
             (herdr-m2-acceptance--get
              fixture "malformed_recorded_frame")))
       (cl-letf
           (((symbol-function 'herdr-transport-call)
              (herdr-m2-acceptance--transport-call
               subscribe-results machine-list))
            ((symbol-function 'herdr-transport-request-async)
             (lambda (&rest _arguments) nil)))
         (herdr-session-subscribe session transport nil 5)
         (herdr-m2-acceptance--feed-recorded-frame
          transport malformed)
         (should (herdr-transport-callback-error transport))
         (unless (eq (herdr-session-state session) 'degraded)
           (ert-fail
            (format
             "Malformed JSON left Session ready; callback error=%S"
             (herdr-transport-callback-error transport))))
         (unless (= 1 (herdr-session-resync-count session))
           (ert-fail
            (format
             "Malformed JSON triggered %d immediate resyncs"
             (herdr-session-resync-count session)))))))))

(ert-deftest herdr-m2-acceptance-removed-missing-terminal-recovers ()
  "A removal for a Terminal absent from the current snapshot is degraded."
  (herdr-m2-acceptance--with-app
   (lambda (app)
     (let* ((fixture (herdr-m2-acceptance--recorded-fixture))
            (session (herdr-app-session app))
            (transport
             (herdr-m2-acceptance--set-connected-transport app))
            (subscribe-results
             (list
              (herdr-m2-acceptance--get
               fixture "initial_subscribe_result")))
            (machine-list
             (herdr-m2-acceptance--get
              fixture "machine_list_result"))
            (removed-frame
             (list :channel 7
                   :kind 0
                   :payload
                   (concat
                    "{\"jsonrpc\":\"2.0\",\"method\":\"event\","
                    "\"params\":{\"seq\":12,\"type\":\"removed\","
                    "\"terminal\":\"t404\",\"data\":{}}}\n"))))
       (cl-letf
           (((symbol-function 'herdr-transport-call)
             (herdr-m2-acceptance--transport-call
              subscribe-results machine-list))
            ((symbol-function 'herdr-transport-request-async)
             (lambda (&rest _arguments) nil)))
         (herdr-session-subscribe session transport nil 5)
         (herdr-m2-acceptance--feed-recorded-frame
          transport removed-frame)
         (should (= 12 (herdr-session-seq session)))
         (unless (eq (herdr-session-state session) 'degraded)
           (ert-fail
            (format
             "Unknown Terminal removal advanced seq but left state %S"
             (herdr-session-state session)))))))))

(ert-deftest herdr-m2-acceptance-missed-invalidates-one-drain-events ()
  "A replacement snapshot invalidates already queued stale events in one drain."
  (herdr-m2-acceptance--with-app
   (lambda (app)
     (let* ((session (herdr-app-session app))
            (layout (herdr-app-layout app))
            (runtime (herdr-app-runtime app))
            (slot (herdr-session-document
                   session nil "herdr-app"))
            (document-request-count 0)
            (single-terminal
             (herdr-m2-acceptance--read-json
              (expand-file-name
               "test/fixtures/herdr-app-single-terminal.json"
               (herdr-test--project-root))))
            (missed-payload
             '((method . "missed")
               (params
                ("seq" . 10)
                ("terminals" .
                 [(("address" . "t9")
                   ("state" . "live")
                   ("pid" . 9)
                   ("cwd" . "/nine")
                   ("title" . "replacement")
                   ("created_ms" . 9))]))))
            (old-title-payload
             '((method . "event")
               (params
                ("seq" . 8)
                ("type" . "title")
                ("terminal" . "t9")
                ("data" . (("title" . "queued-old"))))))
            (old-remove-payload
             '((method . "event")
               (params
                ("seq" . 9)
                ("type" . "removed")
                ("terminal" . "t9")
                ("data" . ())))))
       (herdr-session-set-core
        session herdr-m2-acceptance--core-id "m2-acceptance-host")
       (setf (herdr-session-connection-generation session) 1
             (herdr-session-subscription-epoch session) 1)
       (herdr-session-set-document-request-port
        session
        (lambda (_session _request)
          (setq document-request-count
                (1+ document-request-count))
          nil))
       (herdr-session-apply-snapshot
        session
        '(("seq" . 1)
          ("terminals" .
           [(("address" . "t1")
             ("state" . "live")
             ("pid" . 1)
             ("cwd" . "/tmp")
             ("title" . "initial")
             ("created_ms" . 1))])))
       (herdr-session-document-get-result
        session slot
        (list (cons "value" single-terminal)
              (cons "version" 2)))
       (herdr-runtime-register-dispatch
        runtime 'm2-acceptance/seed 'runtime
        (lambda (_event)
          (dolist (payload
                   (list missed-payload
                         old-title-payload
                         old-remove-payload))
            (herdr-runtime-submit
             runtime
             (herdr-event-create
              :event-id (herdr-runtime-allocate-event-id runtime)
              :type 'transport/message
              :source 'transport
              :session-id
              (herdr-runtime-session-id runtime)
              :payload payload
              :context
              '(:connection-generation 1
                :subscription-epoch 1))))
          nil))
       (herdr-runtime-submit
        runtime
        (herdr-event-create
         :event-id (herdr-runtime-allocate-event-id runtime)
         :type 'm2-acceptance/seed
         :source 'runtime
         :session-id (herdr-runtime-session-id runtime)
         :payload nil))
       (let* ((terminal (herdr-session-terminal session "t9"))
              (projection (herdr-session-project session))
              (references (plist-get projection :references)))
         (should terminal)
         (should (equal "replacement" (plist-get terminal :title)))
         (should (= 10 (herdr-session-seq session)))
         (should (> document-request-count 0))
         (should (= 1 (length references)))
         (should (eq (plist-get (car references) :status)
                     'dangling))
         (should-not (herdr-session-terminal session "t1"))
         (should (eq (herdr-layout-terminal-state layout "t9")
                     'live))
         (should (= 10
                    (herdr-layout-ui-session-seq
                     (herdr-layout--state layout))))
         (should-not (herdr-runtime-errors runtime))
         (should-not (herdr-runtime-queue runtime)))))))

(ert-deftest herdr-m2-acceptance-session-stale-scopes-and-seq ()
  "Session rejects stale generation, epoch, global seq and duplicate seq."
  (let* ((session
          (herdr-session-create
           'm2-acceptance-session
           herdr-m2-acceptance--core-id
           "m2-acceptance-host"))
         (context '(:connection-generation 2
                    :subscription-epoch 4)))
    (setf (herdr-session-connection-generation session) 2
          (herdr-session-subscription-epoch session) 4)
    (herdr-session-apply-snapshot
     session
     '(("seq" . 10)
       ("terminals" .
        [(("address" . "t1")
          ("state" . "live")
          ("pid" . 1)
          ("cwd" . "/tmp")
          ("title" . "initial")
          ("created_ms" . 1))])))
    (dolist (case
             (list
              (list '(:connection-generation 1
                      :subscription-epoch 4)
                    '("seq" . 11))
              (list '(:connection-generation 2
                      :subscription-epoch 3)
                    '("seq" . 12))
              (list context '("seq" . 10))))
      (herdr-session-handle-notification
       session
       (list
        (cons "method" "event")
        (cons
         "params"
         (list
          (car (cdr case))
          (cons "type" "title")
          (cons "terminal" "t1")
          (cons "data" '(("title" . "stale"))))))
       (car case)))
    (should (= 10 (herdr-session-seq session)))
    (should (= 3 (herdr-session-stale-count session)))
    (should (equal "initial"
                   (plist-get
                    (herdr-session-terminal session "t1")
                    :title)))
    (herdr-session-handle-notification
     session
     '(("method" . "event")
       ("params" . (("seq" . 19)
                    ("type" . "title")
                    ("terminal" . "t1")
                    ("data" . (("title" . "gap-accepted"))))))
     context)
    (should (= 19 (herdr-session-seq session)))
    (should (equal "gap-accepted"
                   (plist-get
                    (herdr-session-terminal session "t1")
                    :title)))))

(ert-deftest herdr-m2-acceptance-layout-stale-matrix ()
  "Layout idempotently rejects stale scopes, seqs, terminals and versions."
  (let* ((layout (herdr-layout-create 'm2-acceptance-layout))
         (state
          (herdr-layout--copy-state (herdr-layout--state layout)))
         (document
          (herdr-m2-acceptance--document-entry
           nil herdr-m2-acceptance--core-id 'ready 5
           '(:schema herdr-app-document
             :raw-value (("spaces" . []))
             :spaces nil
             :unknown nil)))
         (projection
          (herdr-m2-acceptance--projection
           20 2 4 'ready
           (list document)
           (list
            (herdr-m2-acceptance--terminal-entry "t1" "initial"))))
         (context '(:connection-generation 2
                    :subscription-epoch 4)))
    (setq state
          (car (herdr-layout--apply-projection
                layout state projection)))
    (let ((stale (herdr-layout-ui-stale-count state)))
      (setq state
            (car
             (herdr-layout--apply-projection
              layout state
              (herdr-m2-acceptance--projection
               19 2 4 'ready
               (list document)
               (list
                (herdr-m2-acceptance--terminal-entry
                 "t2" "old-global"))))))
      (should (= (1+ stale)
                 (herdr-layout-ui-stale-count state)))
      (should-not (gethash "t2"
                           (herdr-layout-ui-terminals state))))
    (let ((before (copy-tree (herdr-layout-ui-projection state) t)))
      (setq state
            (car
             (herdr-layout--apply-projection
              layout state projection)))
      (should (equal before
                     (herdr-layout-ui-projection state))))
    (let* ((transition
            (list
             :transition
             (list :kind 'title :terminal "t1"
                   :key (list :core-id
                              herdr-m2-acceptance--core-id
                              :address "t1")
                   :seq 21)
             :terminal "t1"
             :key (list :core-id herdr-m2-acceptance--core-id
                        :address "t1")
             :record
             (list :address "t1" :state 'live
                   :availability 'available
                   :cwd "/tmp/next")
             :seq 21
             :references nil))
           (event
            (list :payload transition :context context)))
      (setq state
            (car
             (herdr-layout--apply-terminal-transition
              layout state event)))
      (let ((stale (herdr-layout-ui-stale-count state)))
        (setq state
              (car
               (herdr-layout--apply-terminal-transition
                layout state event)))
        (should (= (1+ stale)
                   (herdr-layout-ui-stale-count state)))))
    (let ((stale (herdr-layout-ui-stale-count state)))
      (setq state
            (car
             (herdr-layout--apply-projection
              layout state
              (herdr-m2-acceptance--projection
               22 1 4 'ready
               (list document)
               nil))))
      (should (= (1+ stale)
                 (herdr-layout-ui-stale-count state))))
    (let ((stale (herdr-layout-ui-stale-count state)))
      (setq state
            (car
             (herdr-layout--apply-projection
              layout state
              (herdr-m2-acceptance--projection
               22 2 3 'ready
               (list document)
               nil))))
      (should (= (1+ stale)
                 (herdr-layout-ui-stale-count state))))
    (let ((document-version
           (herdr-layout--projection-document
            (herdr-layout-ui-projection state) nil "herdr-app"))
          (stale (herdr-layout-ui-stale-count state)))
      (should document-version)
      (setq state
            (car
             (herdr-layout--apply-document-notification
              layout state
              (list
               :context context
               :payload
               (list
                :machine nil
                :name "herdr-app"
                :status 'ready
                :version 4
                :seq 22
                :shared-model
                '(:schema herdr-app-document
                  :raw-value (("spaces" . []))
                  :spaces nil
                  :unknown nil)))
              t)))
      (should (= (1+ stale)
                 (herdr-layout-ui-stale-count state)))
      (should (= 5
                 (plist-get
                  (herdr-layout--projection-document
                   (herdr-layout-ui-projection state)
                   nil "herdr-app")
                  :version))))))

(ert-deftest herdr-m2-acceptance-layout-stale-epoch-does-not-mutate-scope ()
  "An old subscription epoch is rejected without changing connection scope."
  (let* ((layout (herdr-layout-create 'm2-acceptance-layout))
         (state
          (herdr-layout--copy-state (herdr-layout--state layout)))
         (projection
          (herdr-m2-acceptance--projection
           10 1 5 'ready
           (list
            (herdr-m2-acceptance--document-entry
             nil herdr-m2-acceptance--core-id 'ready 1 nil))
           (list
            (herdr-m2-acceptance--terminal-entry "t1" "initial")))))
    (setq state
          (car (herdr-layout--apply-projection
                layout state projection)))
    (setq state
          (car
           (herdr-layout--apply-projection
            layout state
            (herdr-m2-acceptance--projection
             11 2 4 'ready
             (list
              (herdr-m2-acceptance--document-entry
               nil herdr-m2-acceptance--core-id 'ready 1 nil))
             (list
              (herdr-m2-acceptance--terminal-entry
               "t2" "stale-scope"))))))
    (unless (= 1
               (herdr-layout-ui-connection-generation state))
      (ert-fail
       (format
        "Stale epoch mutated connection generation to %S"
        (herdr-layout-ui-connection-generation state))))
    (should (= 5
               (herdr-layout-ui-subscription-epoch state)))
    (should-not (gethash "t2"
                         (herdr-layout-ui-terminals state)))))

(ert-deftest herdr-m2-acceptance-document-batching-and-availability ()
  "Document CAS refresh separates unavailable, null-ready and empty values."
  (let* ((session
          (herdr-session-create
           'm2-acceptance-session
           herdr-m2-acceptance--core-id
           "m2-acceptance-host"))
         (slot
          (herdr-session-register-app-document
           session
           (herdr-session-app-document-create)))
         (next-id 100)
         (requests nil)
         (context '(:connection-generation 0
                    :subscription-epoch 0)))
    (herdr-session-set-document-request-port
     session
     (lambda (_session request)
       (push request requests)
       (prog1 next-id
         (setq next-id (1+ next-id)))))
    (herdr-session-document-get-result
     session slot '(("value" . :null) ("version" . 0)))
    (should (eq (herdr-session-app-document-status slot) 'ready))
    (should (herdr-session-app-document-raw-value-present-p slot))
    (should-not (herdr-session-app-document-raw-value slot))
    (should (herdr-session--document-shared-model session slot))
    (herdr-session-document-get-result
     session slot '(("value" . (("spaces" . [])))
                     ("version" . 1)))
    (should (herdr-session-app-document-raw-value slot))
    (should (herdr-session--document-shared-model session slot))
    (herdr-session-mark-document-unavailable
     session nil "herdr-app" "offline")
    (should (eq (herdr-session-app-document-status slot)
                'unavailable))
    (should (herdr-session-app-document-raw-value-present-p slot))
    (should (herdr-session--document-shared-model session slot))
    (herdr-session-document-get-result
     session slot '(("value" . (("spaces" . [])))
                     ("version" . 2)))
    (setq requests nil)
    (dolist (version '(5 6))
      (herdr-session-handle-notification
       session
       (list
        (cons "method" "event")
        (cons
         "params"
         (list
          (cons "seq" version)
          (cons "type" "doc")
          (cons
           "data"
           (list (cons "name" "herdr-app")
                 (cons "version" version))))))
       context))
    (should (= 1 (length requests)))
    (herdr-session--handle-doc-reply
     session
     '(("id" . 100)
       ("result" ("value" . (("spaces" . [])))
                 ("version" . 5))))
    (should (= 2 (length requests)))
    (herdr-session--handle-doc-reply
     session
     '(("id" . 101)
       ("result" ("value" . (("spaces" . [])))
                 ("version" . 6))))
    (should (= 2 (length requests)))
    (should-not (herdr-session-app-document-dirty slot))
    (should (= 6 (herdr-session-app-document-version slot)))))

(ert-deftest herdr-m2-acceptance-document-conflict-and-reconnect-scope ()
  "CAS conflicts re-read; reconnect drops every old pending document reply."
  (let* ((session
          (herdr-session-create
           'm2-acceptance-session
           herdr-m2-acceptance--core-id
           "m2-acceptance-host"))
         (slot
          (herdr-session-register-app-document
           session
           (herdr-session-app-document-create)))
         (next-id 200)
         (requests nil)
         (transport (herdr-transport-create 'm2-acceptance-transport)))
    (herdr-session-set-document-request-port
     session
     (lambda (_session request)
       (push request requests)
       (prog1 next-id
         (setq next-id (1+ next-id)))))
    (herdr-session-app-document-apply-get
     slot '(("value" . (("spaces" . [])))
             ("version" . 7)))
    (setq requests nil)
    (herdr-session-document-set-result
     session slot
     '(("error"
        ("message" . "document is at version 8")
        ("data" . (("kind" . "conflict"))))))
    (should (eq (herdr-session-app-document-status slot)
                'conflict))
    (should (= 1 (length requests)))
    (should (eq (plist-get (car requests) :kind) 'doc-get))
    (clrhash (herdr-session-pending-document-requests session))
    (herdr-session--request-document-get session slot t)
    (should (gethash 201
                     (herdr-session-pending-document-requests
                      session)))
    (setf (herdr-transport-state transport) 'connected
          (herdr-transport-phase transport) 'framed
          (herdr-transport-connection-generation transport) 2
          (herdr-transport-hello transport)
          `(("generation" . 1)
            ("core" . (("id" . ,herdr-m2-acceptance--core-id)
                       ("name" . "m2-acceptance-host")))))
    (cl-letf
        (((symbol-function 'herdr-transport-call)
          (lambda (_transport method _params _timeout)
            (pcase method
              ("events.subscribe"
               '(("channel" . 9)
                 ("seq" . 2)
                 ("terminals" . [])))
              ("machine.list"
               '(("terminals" . [])
                 ("hidden_finished" . 0)
                 ("machines" . [])))
              (_ nil))))
         ((symbol-function 'herdr-transport-register-channel)
          (lambda (&rest _arguments) nil))
         ((symbol-function 'herdr-transport-unregister-channel)
          (lambda (&rest _arguments) nil)))
      (herdr-session-reconnect session transport nil 5))
    (should-not
     (gethash 201
              (herdr-session-pending-document-requests session)))
    (should (gethash 202
                     (herdr-session-pending-document-requests
                      session)))
    (should (= 1 (herdr-session-subscription-epoch session)))
    (should (= 2 (herdr-session-connection-generation session)))))

(ert-deftest herdr-m2-acceptance-multi-machine-unavailable-route ()
  "A disconnected permanent machine keeps its model but becomes unavailable."
  (let* ((session
          (herdr-session-create
           'm2-acceptance-session
           herdr-m2-acceptance--core-id
           "local-host"))
         (remote-document
          (herdr-m2-acceptance--read-json
           (expand-file-name
            "test/fixtures/herdr-app-remote-terminal.json"
            (herdr-test--project-root)))))
    (herdr-session-register-machine
     session "rohan" "core-rohan-9" "rohan-host" "connected")
    (let ((slot
           (herdr-session-register-app-document
            session "rohan" "herdr-app")))
      (herdr-session-apply-snapshot
       session
       '(("seq" . 1)
         ("terminals" .
          [(("address" . "rohan/t7")
            ("state" . "live")
            ("pid" . 7)
            ("cwd" . "/remote")
            ("created_ms" . 7))])))
      (herdr-session-document-get-result
       session slot
       (list (cons "value" remote-document)
             (cons "version" 3)))
      (should
       (eq (plist-get
            (car (herdr-session-reconcile-documents session))
            :status)
           'bound))
      (herdr-session--refresh-machines-from-result
       session
       '(("terminals" . [])
         ("hidden_finished" . 0)
         ("machines" .
          [(("name" . "rohan")
            ("id" . "core-rohan-9")
            ("host" . "rohan-host")
            ("state" . "disconnected"))])))
      (unless (eq (herdr-session-app-document-status slot)
                  'unavailable)
        (ert-fail
         (format
          "Disconnected machine left document status %S"
          (herdr-session-app-document-status slot))))
      (should (herdr-session--document-shared-model session slot))
      (should
       (eq (plist-get
            (car (herdr-session-reconcile-documents session))
            :status)
           'unavailable)))))

(ert-deftest herdr-m2-acceptance-multi-machine-fixture-boundaries ()
  "Remote alias and permanent id remain separate for fixture-only checks."
  (let* ((session
          (herdr-session-create
           'm2-acceptance-session
           herdr-m2-acceptance--core-id
           "local-host"))
         (remote-document
          (herdr-m2-acceptance--read-json
           (expand-file-name
            "test/fixtures/herdr-app-remote-terminal.json"
            (herdr-test--project-root)))))
    (herdr-session-register-machine
     session "rohan" "core-rohan-9" "rohan-host" "connected")
    (let ((slot
           (herdr-session-register-app-document
            session "rohan" "herdr-app")))
      (herdr-session-apply-snapshot
       session
       '(("seq" . 1)
         ("terminals" .
          [(("address" . "rohan/t7")
            ("state" . "live")
            ("pid" . 7)
            ("cwd" . "/remote")
            ("created_ms" . 7))])))
      (herdr-session-document-get-result
       session slot
       (list (cons "value" remote-document)
             (cons "version" 3)))
      (let ((terminal
             (herdr-session-terminal session "rohan/t7")))
        (should (equal "core-rohan-9"
                       (plist-get (plist-get terminal :key)
                                  :core-id)))
        (should (= 2 (length (herdr-session-machines session))))
        (should (herdr-session-machine session "rohan"))
        (should (equal "core-rohan-9"
                       (herdr-session-app-document-machine-id slot))))
      (herdr-session-mark-document-unavailable
       session "rohan" "herdr-app" "fixture offline")
      (let ((reference
             (car (herdr-session-reconcile-documents session))))
        (should (eq (plist-get reference :status)
                    'unavailable))
        (should (equal
                 '(:core-id "core-rohan-9" :address "t7")
                 (plist-get reference :terminal-key))))
      (should (herdr-session--document-shared-model session slot)))))

;;; herdr-m2-acceptance.el ends here
