;;; herdr-session-events-tests.el --- Session event ingress tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise snapshots, missed replacement, seq/heartbeat rules, document event
;; invalidation, subscription scope and cross-frame event lines.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-session-events)
(require 'herdr-session)
(require 'herdr-test-helper)

(defconst herdr-test-session-events-core-id "core-local-7")

(defun herdr-test-session-events--terminal
    (address &optional cwd created-ms)
  "Return a minimal real Core Terminal at ADDRESS and CWD."
  `(("address" . ,address)
    ("labels" . (("book" . "m2")))
    ("parent" . :null)
    ("state" . "live")
    ("pid" . 4242)
    ("cwd" . ,(or cwd "/tmp"))
    ("created_ms" . ,(or created-ms 1000))
    ("identity" . "ghostty 1.2")
    ("title" . "real title")
    ("foreground" . :null)
    ("status" . (("state" . "working")))
    ("status_ms" . 1000)
    ("records" . ())
    ("reported" . t)
    ("turn" . 0)))

(defun herdr-test-session-events--snapshot (seq &rest terminals)
  "Return a JSON event snapshot at SEQ with TERMINALS."
  `(("seq" . ,seq)
    ("terminals" . ,(vconcat terminals))))

(defun herdr-test-session-events--event
    (seq kind address data)
  "Return a JSON event notification for SEQ, KIND and ADDRESS."
  `(("method" . "event")
    ("params" . (("seq" . ,seq)
                 ("type" . ,kind)
                 ("terminal" . ,address)
                 ("data" . ,data)))))

(defun herdr-test-session-events--context (&optional generation epoch)
  "Return event context for GENERATION and EPOCH."
  (append
   (when generation
     (list :connection-generation generation))
   (when epoch
     (list :subscription-epoch epoch))))

(defun herdr-test-session-events--new ()
  "Return an isolated Session with a stable Core id."
  (herdr-session-create
   's1 herdr-test-session-events-core-id "local-host"))

(defun herdr-test-session-events--capture (session)
  "Install and return a notification capture list for SESSION."
  (let (notifications)
    (herdr-session-set-notification-port
     session
     (lambda (_session descriptor)
       (push descriptor notifications)))
    (lambda () (nreverse notifications))))

(defun herdr-test-session-events--notification-type (descriptor)
  "Return DESCRIPTOR's Session notification type."
  (plist-get
   (plist-get descriptor :payload)
   :notification-type))

(ert-deftest herdr-test-session-retired-callbacks-preserve-current-state ()
  "Count old data, close and error callbacks without committing them."
  (let* ((session (herdr-test-session-events--new))
         (current '(:type transport/message :source transport :session-id s1
                    :context (:connection-generation 2 :subscription-epoch 3)
                    :payload (:reply (("method" . "heartbeat") ("params" . (("seq" . 7))))))))
    (setf (herdr-session-connection-generation session) 2
          (herdr-session-subscription-epoch session) 3)
    (herdr-session-apply-snapshot session (herdr-test-session-events--snapshot 7))
    (herdr-session-submit-event session current)
    (let ((transition (herdr-session-last-transition session))
          (state (herdr-session-state session)))
      (dolist (context '((:connection-generation 1 :subscription-epoch 3)
                         (:connection-generation 2 :subscription-epoch 2)))
        (dolist (type '(transport/message transport/closed transport/error))
          (herdr-session-submit-event
           session (list :type type :session-id 's1 :source 'transport :context context
                         :payload '(:reply (("method" . "heartbeat") ("params" . (("seq" . 99)))))))
          (should (eq current (herdr-session-last-event session)))
          (should (eq transition (herdr-session-last-transition session)))
          (should (eq state (herdr-session-state session)))
          (should (= 7 (herdr-session-last-heartbeat-seq session)))))
      (should (= 6 (herdr-session-stale-count session))))))

(ert-deftest herdr-test-session-snapshot-is-transactional ()
  "Snapshot replacement commits all records or none."
  (let* ((session (herdr-test-session-events--new))
         (first
          (herdr-test-session-events--snapshot
           5
           (herdr-test-session-events--terminal "t1" "/alpha")
           (herdr-test-session-events--terminal
            "t2" "/bravo" 1002))))
    (herdr-session-apply-snapshot session first)
    (should (= 5 (herdr-session-seq session)))
    (should (= 1 (herdr-session-snapshot-count session)))
    (let ((duplicate
           (herdr-test-session-events--snapshot
            99
            (herdr-test-session-events--terminal "t1" "/wrong")
            (herdr-test-session-events--terminal
             "t1" "/duplicate"))))
      (should-error
       (herdr-session-apply-snapshot session duplicate)
       :type 'herdr-session-snapshot-error)
      (should (= 5 (herdr-session-seq session)))
      (should (= 2
                 (hash-table-count
                  (herdr-session-terminal-registry
                   session))))
      (should (equal "/alpha"
                     (plist-get
                      (herdr-session-terminal session "t1")
                      :cwd))))))

(ert-deftest herdr-test-session-missed-and-heartbeat-ordering ()
  "Missed replaces facts; heartbeat never advances or marks seq stale."
  (let* ((session (herdr-test-session-events--new))
         (context
          (herdr-test-session-events--context 2 4))
         (document-requests 0))
    (setf (herdr-session-connection-generation session) 2
          (herdr-session-subscription-epoch session) 4)
    (herdr-session-register-app-document
     session (herdr-session-app-document-create))
    (herdr-session-set-document-request-port
     session
     (lambda (_session _request)
       (setq document-requests (1+ document-requests))
       nil))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      5
      (herdr-test-session-events--terminal "t1" "/alpha")
      (herdr-test-session-events--terminal "t2" "/bravo")))
    (should (= 1 document-requests))
    (herdr-session-handle-notification
     session
     `(("method" . "missed")
       ("params" . (("seq" . 10)
                    ("terminals" .
                     ,(vector
                       (herdr-test-session-events--terminal
                        "t9" "/nine" 9))))))
     context)
    (should (= 10 (herdr-session-seq session)))
    (should (= 2 document-requests))
    (should-not (herdr-session-terminal session "t1"))
    (should (herdr-session-terminal session "t9"))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      9 "title" "t9" '(("title" . "queued-old")))
     context)
    (should (equal "real title"
                   (plist-get
                    (herdr-session-terminal session "t9")
                    :title)))
    (let ((stale
           (herdr-session-stale-count session)))
      (herdr-session-handle-notification
       session
       '(("method" . "heartbeat")
         ("params" . (("seq" . 99))))
       context)
      (should (= 10 (herdr-session-seq session)))
      (should (= 99
                 (herdr-session-last-heartbeat-seq
                  session)))
      (should (= stale
                 (herdr-session-stale-count session))))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      11 "title" "t9" '(("title" . "new")))
     context)
    (should (= 11 (herdr-session-seq session)))))

(ert-deftest herdr-test-session-old-generation-and-epoch-are-stale ()
  "Callbacks from older connection or subscription scopes cannot mutate state."
  (let* ((session (herdr-test-session-events--new)))
    (setf (herdr-session-connection-generation session) 2
          (herdr-session-subscription-epoch session) 4)
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      5 (herdr-test-session-events--terminal "t1")))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      6 "title" "t1" '(("title" . "old-generation")))
     (herdr-test-session-events--context 1 4))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      7 "title" "t1" '(("title" . "old-epoch")))
     (herdr-test-session-events--context 2 3))
    (should (= 5 (herdr-session-seq session)))
    (should (= 2 (herdr-session-stale-count session)))
    (should (equal "real title"
                   (plist-get
                    (herdr-session-terminal session "t1")
                    :title)))))

(ert-deftest herdr-test-session-doc-version-is-independent-of-seq ()
  "A doc event advances stream seq while CAS version drives cache refresh."
  (let* ((session (herdr-test-session-events--new))
         (slot
          (herdr-session-register-app-document
           session
           (herdr-session-app-document-create
            :name "herdr-app")))
         (requests nil))
    (herdr-session-set-document-request-port
     session
     (lambda (_session request)
       (push request requests)
       100))
    (herdr-session-document-get-result
     session slot
     '(("value" . (("spaces" . [])))
       ("version" . 2)))
    (herdr-session-handle-notification
     session
     '(("method" . "event")
       ("params" . (("seq" . 6)
                    ("type" . "doc")
                    ("data" . (("name" . "herdr-app")
                               ("version" . 9))))))
     (herdr-test-session-events--context 0 0))
    (should (= 6 (herdr-session-seq session)))
    (should (= 2
               (herdr-session-app-document-version slot)))
    (should (= 9
               (herdr-session-app-document-last-event-version
                slot)))
    (should (herdr-session-app-document-dirty slot))
    (should (eq (plist-get (car requests) :kind)
                'doc-get))))

(ert-deftest herdr-test-session-subscribe-adds-doc-filter-to-narrowing ()
  "Unfiltered subscribe stays unfiltered; Terminal narrowing adds docs."
  (dolist (case '((nil nil)
                  ((("labels" . (("book" . "m2"))))
                   (("labels" . (("book" . "m2")))
                    ("docs" . ["herdr-app"])))))
    (let* ((session (herdr-test-session-events--new))
           (transport
            (herdr-transport-create 'transport-1))
           (seen-params nil)
           (result
            `(("channel" . 7)
              ("seq" . 1)
              ("terminals" . []))))
      (setf (herdr-transport-connection-generation
             transport)
            3
            (herdr-transport-hello transport)
            `(("generation" . 1)
              ("core" . (("id" .
                          ,herdr-test-session-events-core-id)
                         ("name" . "local-host")))))
      (cl-letf
          (((symbol-function 'herdr-transport-call)
            (lambda (_transport method params _timeout)
              (pcase method
                ("events.subscribe"
                 (setq seen-params params)
                 result)
                ("machine.list"
                 '(("terminals" . [])
                   ("hidden_finished" . 0)
                   ("machines" . [])))
                (_
                 (ert-fail
                  (format "Unexpected transport call %s" method))))))
           ((symbol-function
             'herdr-transport-register-channel)
            (lambda (_transport _channel _handler _replay)
              nil))
           ((symbol-function
             'herdr-transport-unregister-channel)
            (lambda (_transport _channel) nil)))
        (herdr-session-subscribe
         session transport (car case) 5))
      (should (equal (cadr case) seen-params))
      (should (= 1
                 (herdr-session-subscription-epoch
                  session)))
      (should (equal herdr-test-session-events-core-id
                     (herdr-session-core-id session)))
      (should-not (herdr-session-last-error session)))))

(ert-deftest herdr-test-session-subscribe-uses-permanent-machine-ids ()
  "Machine routes from machine.list key qualified terminals by permanent id."
  (let* ((session (herdr-test-session-events--new))
         (transport
          (herdr-transport-create 'multi-machine-transport)))
    (setf (herdr-transport-connection-generation transport) 1
          (herdr-transport-hello transport)
          `(("generation" . 1)
            ("core" . (("id" .
                        ,herdr-test-session-events-core-id)
                       ("name" . "local-host")))))
    (cl-letf
        (((symbol-function 'herdr-transport-call)
          (lambda (_transport method _params _timeout)
            (pcase method
              ("events.subscribe"
               `(("channel" . 7)
                 ("seq" . 1)
                 ("terminals" .
                  ,(vector
                    (herdr-test-session-events--terminal
                     "rohan/t7" "/remote")))))
              ("machine.list"
               '(("terminals" . [])
                 ("hidden_finished" . 0)
                 ("machines" . [(
                   ("name" . "rohan")
                   ("id" . "core-rohan-8")
                   ("host" . "rohan-host")
                   ("state" . "connected"))])))
              (_
               (ert-fail
                (format "Unexpected call %s" method))))))
         ((symbol-function 'herdr-transport-register-channel)
          (lambda (&rest _arguments) nil))
         ((symbol-function 'herdr-transport-unregister-channel)
          (lambda (&rest _arguments) nil)))
      (herdr-session-subscribe session transport nil 5))
    (should
     (equal
      '(:core-id "core-rohan-8" :address "t7")
      (plist-get
       (herdr-session-terminal session "rohan/t7")
       :key)))
    (should (equal "core-rohan-8"
                   (plist-get
                    (herdr-session-machine session "rohan")
                    :core-id)))))

(defun herdr-test-session-events--line (seq title)
  "Encode a title event with SEQ and TITLE as one complete line."
  (concat (herdr-transport-json-serialize
           (herdr-test-session-events--event
            seq "title" "t1" `(("title" . ,title))))
          "\n"))

(defun herdr-test-session-events--replay (first nested rest &optional replacement)
  "Deliver FIRST, injecting NESTED during A, then deliver REST.
If REPLACEMENT is supplied, switch to that context before NESTED."
  (let ((session (herdr-test-session-events--new))
        (context (herdr-test-session-events--context 1 1))
        seen pending)
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-apply-snapshot
     session (herdr-test-session-events--snapshot
              1 (herdr-test-session-events--terminal "t1")))
    (cl-labels
        ((feed (bytes)
           (herdr-session-consume-frame
            session nil (list :channel 7 :kind-name 'data
                              :context context :payload bytes))))
      (herdr-session-set-notification-port
       session
       (lambda (_session descriptor)
         (when (eq (herdr-test-session-events--notification-type descriptor)
                   'session-terminal-transition)
           (let ((title (plist-get (herdr-session-terminal session "t1") :title)))
             (push title seen)
             (when (and nested (equal title "A"))
               (when replacement
                 (herdr-session-unsubscribe session)
                 (setq context replacement)
                 (setf (herdr-session-connection-generation session)
                       (plist-get context :connection-generation)
                       (herdr-session-subscription-epoch session)
                       (plist-get context :subscription-epoch)))
               (feed nested))))))
      (feed first)
      (setq pending (herdr-session-event-buffer session))
      (when rest (feed rest)))
    (should (equal "" (herdr-session-event-buffer session)))
    (should (zerop (herdr-session-resync-count session)))
    (should (zerop (herdr-session-stale-count session)))
    (should (eq 'ready (herdr-session-state session)))
    (list pending (nreverse seen))))

(ert-deftest herdr-test-session-reentrant-partial-event ()
  "A nested half of B survives A and dispatches before C."
  (let* ((a (herdr-test-session-events--line 2 "A"))
         (b (herdr-test-session-events--line 3 "B"))
         (c (herdr-test-session-events--line 4 "C"))
         (at (/ (length b) 2))
         (batch (herdr-test-session-events--replay (concat a b c) nil nil)))
    (should (equal batch '("" ("A" "B" "C"))))
    (should (equal (herdr-test-session-events--replay
                    a (substring b 0 at) (concat (substring b at) c))
                   (list (substring b 0 at) (cadr batch))))))

(ert-deftest herdr-test-session-reentrant-buffered-events ()
  "Nested input drains queued B and C once and leaves D intact."
  (let ((a (herdr-test-session-events--line 2 "A"))
        (b (herdr-test-session-events--line 3 "B"))
        (c (herdr-test-session-events--line 4 "C"))
        (d (herdr-test-session-events--line 5 "D")))
    (should (equal (herdr-test-session-events--replay
                    (concat a b c) (substring d 0 -1) "\n")
                   (list (substring d 0 -1) '("A" "B" "C" "D"))))))

(ert-deftest herdr-test-session-reentrant-replacement ()
  "Retiring A's channel discards queued old lines and preserves new bytes."
  (let ((a (herdr-test-session-events--line 2 "A"))
        (old (herdr-test-session-events--line 3 "retired"))
        (b (herdr-test-session-events--line 3 "B")))
    (dolist (replacement (list (herdr-test-session-events--context 2 1)
                               (herdr-test-session-events--context 1 2)))
      (should (equal (herdr-test-session-events--replay
                      (concat a old) (substring b 0 -1) "\n" replacement)
                     (list (substring b 0 -1) '("A" "B")))))))

(ert-deftest herdr-test-session-event-lines-may-span-frames ()
  "A JSON event line can be split across Channel DATA frames."
  (let* ((session (herdr-test-session-events--new))
         (transport
          (herdr-transport-create 'event-transport))
         (context
          (herdr-test-session-events--context 1 1))
         (message
          (concat
           (herdr-transport-json-serialize
            (herdr-test-session-events--event
             2 "title" "t1" '(("title" . "split"))))
           "\n"))
         (at (/ (length message) 2)))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      1 (herdr-test-session-events--terminal "t1")))
    (herdr-session-consume-frame
     session transport
     (list :channel 7 :kind-name 'data
           :payload (substring message 0 at)
           :context context))
    ;; A retired channel cannot splice bytes into a partial current line
    ;; or tear down the replacement subscription.
    (dolist (old (list (herdr-test-session-events--context 0 1)
                       (herdr-test-session-events--context 1 0)))
      (herdr-session-consume-frame
       session transport
       (list :channel 7 :kind-name 'data :payload "late" :context old))
      (herdr-session-consume-frame
       session transport
       (list :channel 7 :kind-name 'lost :reason "late" :context old))
      (should (eq 'ready (herdr-session-state session))))
    (should-not
     (equal "split"
            (plist-get
             (herdr-session-terminal session "t1")
             :title)))
    (herdr-session-consume-frame
     session transport
     (list :channel 7 :kind-name 'data
           :payload (substring message at)
           :context context))
    (should (equal "split"
                   (plist-get
                    (herdr-session-terminal session "t1")
                    :title)))
    (should (= 2 (herdr-session-seq session)))))

(ert-deftest herdr-test-session-complete-terminal-event-matrix ()
  "Every Core Terminal event type updates the read model."
  (let* ((session (herdr-test-session-events--new))
         (context (herdr-test-session-events--context 1 1))
         (finished
          (herdr-session--json-set
           (herdr-test-session-events--terminal "t0")
           "state" "finished")))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      1
      finished))
    (should
     (eq (plist-get (herdr-session-terminal session "t0")
                    :state)
         'finished))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      2 "created" "t1"
      (herdr-test-session-events--terminal "t1"))
     context)
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      3 "status" "t1"
      '(("status" . (("state" . "done")))
        ("records" . (("job" . (("state" . "idle")))))
        ("reported" . t)
        ("status_ms" . 3000)))
     context)
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      4 "turn" "t1" '(("turn" . 2) ("state" . "idle")))
     context)
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      5 "title" "t1" '(("title" . "matrix")))
     context)
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      6 "labels" "t1" '(("labels" . (("book" . "new")))))
     context)
    (should (equal '(("book" . "new"))
                   (plist-get
                    (herdr-session-terminal session "t1")
                    :labels)))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      7 "size" "t1" '(("cols" . 100) ("rows" . 30)))
     context)
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      8 "foreground" "t1"
      '(("pid" . 9)
        ("name" . "vim")
        ("argv" . ["vim"])
        ("cwd" . "/work")))
     context)
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      9 "keep" "t1" '(("keep" . :false)))
     context)
    (let ((terminal
           (herdr-session-terminal session "t1")))
      (should (= 2 (plist-get terminal :turn)))
      (should (equal "matrix" (plist-get terminal :title)))
      (should (= 100 (plist-get terminal :cols)))
      (should (= 30 (plist-get terminal :rows)))
      (should (equal "/work"
                     (cdr
                      (assoc-string
                       "cwd"
                       (plist-get terminal :foreground)))))
      (should (eq (plist-get terminal :keep) :false)))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      10 "lost" "t1"
      '(("reason" . "holder_lost")
        ("exit_code" . :null)
        ("signal" . :null)
        ("finished_ms" . :null)))
     context)
    (should (eq (plist-get (herdr-session-terminal session "t1")
                           :state)
                'live))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      11 "restarted" "t1"
      (herdr-test-session-events--terminal "t1"))
     context)
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      12 "finished" "t1"
      '(("reason" . "exited")
        ("exit_code" . 0)
        ("signal" . :null)
        ("finished_ms" . 1200)))
     context)
    (let ((terminal
           (herdr-session-terminal session "t1")))
      (should (equal '(("book" . "m2"))
                     (plist-get terminal :labels)))
      (should (eq (plist-get terminal :state) 'finished))
      (should-not (plist-get terminal :foreground)))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      13 "removed" "t1" '())
     context)
    (should-not (herdr-session-terminal session "t1"))
    (should (= 13 (herdr-session-seq session)))))

(ert-deftest herdr-test-session-label-filter-enter-leave-and-duplicates ()
  "Filtered labels enter with record, leave on mismatch and reject duplicate seq."
  (let* ((session (herdr-test-session-events--new))
         (context (herdr-test-session-events--context 1 1))
         (capture (herdr-test-session-events--capture session)))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1
          (herdr-session-subscription-params session)
          '(("labels" . (("book" . "m2")))))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      1 (herdr-test-session-events--terminal "t1")))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      2 "labels" "t1"
      '(("labels" . (("book" . "other")))))
     context)
    (should-not (herdr-session-terminal session "t1"))
    (should (= 2 (herdr-session-seq session)))
    (let* ((record
            (herdr-test-session-events--terminal "t1"))
           (record
            (cons
             (cons "labels" '(("book" . "m2"))) record)))
      (herdr-session-handle-notification
       session
       (herdr-test-session-events--event
        3 "labels" "t1"
        (list (cons "labels" '(("book" . "m2")))
              (cons "record" record)))
       context)
      (should (herdr-session-terminal session "t1")))
    (let ((stale
           (herdr-session-stale-count session)))
      (herdr-session-handle-notification
       session
       (herdr-test-session-events--event
        3 "title" "t1" '(("title" . "duplicate")))
       context)
      (should (= (1+ stale)
                 (herdr-session-stale-count session))))
    (let ((descriptor
           (car
            (cl-remove-if-not
             (lambda (descriptor)
               (eq
                (herdr-test-session-events--notification-type
                 descriptor)
                'session-terminal-transition))
             (funcall capture)))))
      (should descriptor)
      (should (plist-get
               (plist-get
                (plist-get descriptor :payload)
                :data)
               :seq))
    (should-not
     (cl-find
      'session-projection
      (funcall capture)
      :key
      #'herdr-test-session-events--notification-type)))))

(ert-deftest herdr-test-session-unknown-events-request-immediate-resync ()
  "Unknown and malformed events degrade once and request immediate resync."
  (let* ((session (herdr-test-session-events--new))
         (context (herdr-test-session-events--context 1 1))
         (requests nil))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-set-resync-port
     session
     (lambda (_session request)
       (push request requests)))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      1 (herdr-test-session-events--terminal "t1")))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      2 "future-event" "t1" '(("new" . "fact")))
     context)
    (should (eq (herdr-session-state session) 'degraded))
    (should (herdr-session-resync-pending session))
    (should (= 1 (herdr-session-resync-count session)))
    (should (= 1 (length requests)))
    (should
     (eq (plist-get (car requests) :kind)
         'unknown-terminal-event))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      2 (herdr-test-session-events--terminal "t1")))
    (should-not (herdr-session-resync-pending session))
    (herdr-session-handle-notification
     session
     '(("method" . "event")
       ("params" . (("seq" . 3)
                    ("type" . :null)
                    ("terminal" . "t1")
                    ("data" . ()))))
     context)
    (should (= 2 (length requests)))
    (should
     (eq (plist-get (car requests) :kind)
         'malformed-terminal-event))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      3 (herdr-test-session-events--terminal "t1")))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      4 "title" "t404" '(("title" . "missing")))
     context)
    (should (= 3 (length requests)))
    (should
     (eq (plist-get (car requests) :kind)
         'missing-terminal-event))))

(ert-deftest herdr-test-session-malformed-event-line-recovers-and-continues ()
  "A malformed complete line recovers without blocking later event lines."
  (let* ((session (herdr-test-session-events--new))
         (context (herdr-test-session-events--context 1 1))
         (requests nil)
         (payload
          (concat
           "{\"jsonrpc\":\"2.0\",\n"
           "{\"method\":\"heartbeat\",\"params\":{\"seq\":99}}\n")))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-set-resync-port
     session
     (lambda (_session request)
       (push request requests)))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      1 (herdr-test-session-events--terminal "t1")))
    (herdr-session-consume-frame
     session nil
     (list :kind-name 'data
           :channel 7
           :payload payload
           :context context))
    (should (eq (herdr-session-state session) 'degraded))
    (should (herdr-session-resync-pending session))
    (should (= 1 (herdr-session-resync-count session)))
    (should (= 1 (length requests)))
    (should (eq (plist-get (car requests) :kind)
                'malformed-event-json))
    (should (= 99 (herdr-session-last-heartbeat-seq session)))
    (should (equal ""
                   (herdr-session-event-buffer session)))
    (should (= 1 (herdr-session-seq session)))))

(ert-deftest herdr-test-session-unknown-terminal-event-observes-seq ()
  "Unknown Terminal semantics advance observed seq without a transition."
  (let* ((session (herdr-test-session-events--new))
         (context (herdr-test-session-events--context 1 1))
         (requests nil)
         capture)
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-set-resync-port
     session
     (lambda (_session request)
       (push request requests)))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      1 (herdr-test-session-events--terminal "t1")))
    (setq capture (herdr-test-session-events--capture session))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event
      2 "future-terminal-event" "t1"
      '(("future_fact" . "must-not-be-guessed")))
     context)
    (should (eq (herdr-session-state session) 'degraded))
    (should (= 1 (herdr-session-resync-count session)))
    (should (eq (plist-get (car requests) :kind)
                'unknown-terminal-event))
    (should (= 2 (herdr-session-seq session)))
    (should (= 1 (herdr-session-last-snapshot-seq session)))
    (should-not
     (cl-find
      'session-terminal-transition
      (funcall capture)
      :key #'herdr-test-session-events--notification-type))
    (should (equal "real title"
                   (plist-get
                    (herdr-session-terminal session "t1")
                    :title)))))

(ert-deftest herdr-test-session-missing-event-seq-does-not-advance ()
  "A Terminal event without a legal seq cannot guess an observed seq."
  (let* ((session (herdr-test-session-events--new))
         (context (herdr-test-session-events--context 1 1))
         (requests nil)
         capture)
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-set-resync-port
     session
     (lambda (_session request)
       (push request requests)))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      1 (herdr-test-session-events--terminal "t1")))
    (setq capture (herdr-test-session-events--capture session))
    (herdr-session-handle-notification
     session
     '(("method" . "event")
       ("params" . (("type" . "title")
                    ("terminal" . "t1")
                    ("data" . (("title" . "must-not-apply"))))))
     context)
    (should (eq (herdr-session-state session) 'degraded))
    (should (= 1 (herdr-session-seq session)))
    (should (= 1 (herdr-session-last-snapshot-seq session)))
    (should (= 1 (herdr-session-resync-count session)))
    (should (eq (plist-get (car requests) :kind)
                'malformed-terminal-event))
    (should-not
     (cl-find
      'session-terminal-transition
      (funcall capture)
      :key #'herdr-test-session-events--notification-type))
    (should (equal "real title"
                   (plist-get
                    (herdr-session-terminal session "t1")
                    :title)))))

(ert-deftest herdr-test-session-missing-document-event-seq-recovers ()
  "A document event without a legal seq degrades without advancing."
  (let* ((session (herdr-test-session-events--new))
         (context (herdr-test-session-events--context 1 1))
         (requests nil))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-set-resync-port
     session
     (lambda (_session request)
       (push request requests)))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      1 (herdr-test-session-events--terminal "t1")))
    (herdr-session-handle-notification
     session
     '(("method" . "event")
       ("params" . (("type" . "doc")
                    ("data" . (("name" . "herdr-app")
                               ("version" . 2))))))
     context)
    (should (eq 'degraded
                (herdr-session-state session)))
    (should (herdr-session-resync-pending session))
    (should (= 1 (herdr-session-resync-count session)))
    (should (= 1 (herdr-session-seq session)))
    (should (= 1 (length requests)))
    (should (eq 'malformed-document-event
                (plist-get (car requests) :kind)))
    (should (= 0
               (hash-table-count
                (herdr-session-document-slots session))))))

(ert-deftest herdr-test-session-stale-document-event-seq-is-not-malformed ()
  "A duplicate document seq is an ordinary stale event."
  (let* ((session (herdr-test-session-events--new))
         (context (herdr-test-session-events--context 1 1))
         (requests nil))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-set-resync-port
     session
     (lambda (_session request)
       (push request requests)))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      1 (herdr-test-session-events--terminal "t1")))
    (herdr-session-handle-notification
     session
     '(("method" . "event")
       ("params" . (("seq" . 1)
                    ("type" . "doc")
                    ("data" . (("name" . "herdr-app")
                               ("version" . 2))))))
     context)
    (should (eq 'ready
                (herdr-session-state session)))
    (should-not (herdr-session-resync-pending session))
    (should (= 0 (herdr-session-resync-count session)))
    (should (= 1 (herdr-session-seq session)))
    (should (= 1 (herdr-session-stale-count session)))
    (should-not requests)
    (should (= 0
               (hash-table-count
                (herdr-session-document-slots session))))))

(ert-deftest herdr-test-session-removed-missing-record-requests-resync ()
  "A removal absent from the current registry degrades without deletion."
  (let* ((session (herdr-test-session-events--new))
         (context (herdr-test-session-events--context 1 1))
         (requests nil)
         capture)
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-set-resync-port
     session
     (lambda (_session request)
       (push request requests)))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-events--snapshot
      1 (herdr-test-session-events--terminal "t1")))
    (setq capture (herdr-test-session-events--capture session))
    (herdr-session-handle-notification
     session
     (herdr-test-session-events--event 2 "removed" "t404" '())
     context)
    (should (eq (herdr-session-state session) 'degraded))
    (should (herdr-session-resync-pending session))
    (should (= 1 (herdr-session-resync-count session)))
    (should (eq (plist-get (car requests) :kind)
                'missing-terminal-event))
    (should (= 1 (herdr-session-last-snapshot-seq session)))
    (should (= 2 (herdr-session-seq session)))
    (should (herdr-session-terminal session "t1"))
    (should-not
     (cl-find
      'session-terminal-transition
      (funcall capture)
      :key #'herdr-test-session-events--notification-type))))

(ert-deftest herdr-test-session-document-event-batching ()
  "Multiple doc events coalesce while a get is pending and re-read lagging CAS."
  (let* ((session (herdr-test-session-events--new))
         (context (herdr-test-session-events--context 0 0))
         (slot
          (herdr-session-register-app-document
           session
           (herdr-session-app-document-create)))
         (next-id 100)
         (requests nil)
         (capture (herdr-test-session-events--capture session)))
    (herdr-session-app-document-apply-get
     slot '(("value" . (("spaces" . [])))
             ("version" . 5)))
    (herdr-session-set-document-request-port
     session
     (lambda (_session request)
       (push request requests)
       (prog1 next-id
         (setq next-id (1+ next-id)))))
    (herdr-session-handle-notification
     session
     '(("method" . "event")
       ("params" . (("seq" . 6)
                    ("type" . "doc")
                    ("data" . (("name" . "herdr-app")
                               ("version" . 7))))))
     context)
    (herdr-session-handle-notification
     session
     '(("method" . "event")
       ("params" . (("seq" . 7)
                    ("type" . "doc")
                    ("data" . (("name" . "herdr-app")
                               ("version" . 8))))))
     context)
    (should (= 1 (length requests)))
    (herdr-session--handle-doc-reply
     session
     '(("id" . 100)
       ("result"
        ("value" . (("spaces" . [])))
        ("version" . 7))))
    (should (= 2 (length requests)))
    (herdr-session--handle-doc-reply
     session
     '(("id" . 101)
       ("result"
        ("value" . (("spaces" . [])))
        ("version" . 8))))
    (should (= 2 (length requests)))
    (should-not (herdr-session-app-document-dirty slot))
    (should (= 8
               (herdr-session-app-document-version slot)))
    (should-not
     (cl-find 'session-projection
              (funcall capture)
              :key
              #'herdr-test-session-events--notification-type))))

(ert-deftest herdr-test-session-reconnect-rebuilds-with-new-baseline ()
  "Reconnect uses a fresh seq, epoch and document refresh without old seq reuse."
  (let* ((session (herdr-test-session-events--new))
         (transport
          (herdr-transport-create 'reconnect-transport))
         (event-subscriptions 0)
         (document-requests 0)
         (registered nil))
    (herdr-session-register-app-document
     session (herdr-session-app-document-create))
    (setf (herdr-transport-state transport) 'connected
          (herdr-transport-connection-generation transport) 1
          (herdr-transport-hello transport)
          `(("generation" . 1)
            ("core" . (("id" .
                        ,herdr-test-session-events-core-id)
                       ("name" . "local-host")))))
    (herdr-session-set-document-request-port
     session
     (lambda (_session _request)
       (setq document-requests (1+ document-requests))
       nil))
    (cl-letf
        (((symbol-function 'herdr-transport-call)
          (lambda (_transport method _params _timeout)
            (pcase method
              ("machine.list"
               '(("terminals" . [])
                 ("hidden_finished" . 0)
                 ("machines" . [])))
              ("events.subscribe"
               (setq event-subscriptions
                     (1+ event-subscriptions))
               (if (= event-subscriptions 1)
                   `(("channel" . 7)
                     ("seq" . 10)
                     ("terminals" .
                      ,(vector
                        (herdr-test-session-events--terminal
                         "t1"))))
                 `(("channel" . 8)
                   ("seq" . 3)
                   ("terminals" .
                    ,(vector
                      (herdr-test-session-events--terminal
                       "t2")))))))))
         ((symbol-function 'herdr-transport-register-channel)
          (lambda (_transport channel handler replay)
            (setq registered (list channel handler replay))))
         ((symbol-function 'herdr-transport-unregister-channel)
          (lambda (_transport _channel) nil)))
      (herdr-session-subscribe session transport nil 5)
      (should (herdr-session-terminal session "t1"))
      (setf (herdr-transport-connection-generation transport) 2)
      (herdr-session-reconnect session transport nil 5)
      (should (= 2 (herdr-session-subscription-epoch session)))
      (should (= 2
                 (herdr-session-connection-generation session)))
      (should (= 3 (herdr-session-seq session)))
      (should-not (herdr-session-terminal session "t1"))
      (should (herdr-session-terminal session "t2"))
      (should (= 8 (nth 0 registered)))
      (should (= document-requests 2))
      (herdr-session-handle-notification
       session
       (herdr-test-session-events--event
        2 "title" "t2" '(("title" . "old")))
       (herdr-test-session-events--context 2 2))
      (should (= 1 (herdr-session-stale-count session)))
      (herdr-session-handle-notification
       session
       (herdr-test-session-events--event
        4 "title" "t2" '(("title" . "new")))
       (herdr-test-session-events--context 2 2))
      (should (= 4 (herdr-session-seq session))))))

(ert-deftest herdr-test-session-connection-loss-is-narrow ()
  "Connection loss publishes doc state and connection-lost, not a full projection."
  (let* ((session (herdr-test-session-events--new))
         (slot
          (herdr-session-register-app-document
           session (herdr-session-app-document-create)))
         (capture (herdr-test-session-events--capture session)))
    (herdr-session-app-document-apply-get
     slot '(("value" . (("spaces" . [])))
             ("version" . 4)))
    (herdr-session--parse-document-slot session slot)
    (herdr-session-transport-lost session "relay closed")
    (should (eq (herdr-session-state session) 'lost))
    (should (eq (herdr-session-app-document-status slot)
                'unavailable))
    (should (herdr-session--document-shared-model session slot))
    (let ((types
           (mapcar
            #'herdr-test-session-events--notification-type
            (funcall capture))))
      (should (memq 'session-document-state types))
      (should (memq 'connection-lost types))
      (should-not (memq 'session-projection types)))))

;;; herdr-session-events-tests.el ends here
