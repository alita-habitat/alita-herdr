;;; herdr-app-pane-lifecycle-tests.el --- Pane lifecycle transaction tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise Pane split/close/finished transactions through the App queue and
;; Session document replies.  Transport calls are classified fake ports: the
;; assertions are about their order and payload, never about Ghostel buffers.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-app)
(require 'herdr-test-helper)

(defun herdr-test-pane-lifecycle--block (id address &optional weight)
  "Return Terminal Pane ID at ADDRESS with optional WEIGHT."
  (append
   (list (cons "id" id)
         (cons "type" "block")
         (cons "content" (list (cons "terminal" address))))
   (when weight
     (list (cons "size" (list (cons "weight" weight)))))))

(defun herdr-test-pane-lifecycle--row (id children)
  "Return a row container ID with CHILDREN."
  (list (cons "id" id)
        (cons "type" "row")
        (cons "children" (vconcat children))))

(defun herdr-test-pane-lifecycle--document (panes)
  "Return one-Space/one-Tab raw document containing PANES."
  (list
   (cons
    "spaces"
    (vector
     (list
      (cons "id" "space-a")
      (cons "name" "Space A")
      (cons "folder" "/tmp")
      (cons "tabs"
            (vector
             (list
              (cons "id" "tab-a")
              (cons "name" "main")
              (cons "root"
                    (herdr-test-pane-lifecycle--row
                     "root" panes))))))))))

(defun herdr-test-pane-lifecycle--pane-key (pane-id)
  "Return the stable key for PANE-ID in the fixed fixture document."
  (list :machine-id "core-pane"
        :space-id "space-a"
        :tab-id "tab-a"
        :pane-id pane-id))

(defun herdr-test-pane-lifecycle--index-terminal (session address &optional cwd)
  "Index a live Terminal ADDRESS in SESSION with CWD."
  (let ((terminal
         (herdr-session--snapshot-terminal
          session
          `(("address" . ,address)
            ("state" . "live")
            ("pid" . 4242)
            ("cwd" . ,(or cwd "/tmp"))
            ("title" . "initial")
            ("created_ms" . 1))
          1)))
    (herdr-session--index-terminal session terminal)
    (herdr-session--refresh-model session)))

(defun herdr-test-pane-lifecycle--ready (app)
  "Prepare APP's local Session and Transport as connected and ready."
  (let ((transport (herdr-app-transport app))
        (session (herdr-app-session app)))
    (setf (herdr-transport-state transport) 'connected
          (herdr-transport-phase transport) 'framed
          (herdr-transport-connection-generation transport) 1
          (herdr-transport-hello transport)
          '(("features" . ["automatic_input" "resize_notifications"])))
    (herdr-session-set-core session "core-pane" "pane-test")
    (setf (herdr-session-state session) 'ready
          (herdr-session-subscribed session) t
          (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1
          (herdr-session-snapshot-count session) 1
          (herdr-session-seq session) 1)
    session))

(defun herdr-test-pane-lifecycle--load
    (session raw version)
  "Publish RAW as SESSION's herdr-app document at VERSION."
  (herdr-session-document-get-result
   session
   (herdr-session-document session nil herdr-session-document-name)
   (list (cons "value" raw)
         (cons "version" version))))

(defmacro herdr-test-pane-lifecycle--with-fake (calls requests next-id &rest body)
  "Run BODY with fake Transport using CALLS, REQUESTS and NEXT-ID."
  (declare (indent 3) (debug t))
  `(cl-letf
       (;; Start a fresh Terminal.
        ((symbol-function 'herdr-transport-call)
         (lambda (_transport method params &rest _arguments)
           (push (list :method method :params params) ,calls)
           (pcase method
             ("terminal.run" '(("address" . "terminal-new")))
             ("terminal.kill" '(("ok" . t)))
             (_ nil))))
        ;; Return a correlatable async request record.
        ((symbol-function 'herdr-transport-request-async)
         (lambda (_transport method params &rest _arguments)
           (let ((id (cl-incf ,next-id)))
             (push (list :method method :params params) ,calls)
             (push (list :id id :method method :params params) ,requests)
             (list :id id)))))
     ,@body))

(defun herdr-test-pane-lifecycle--methods (calls)
  "Return CALLS methods in call order."
  (mapcar (lambda (call) (plist-get call :method))
          (reverse calls)))

(defun herdr-test-pane-lifecycle--request (requests method)
  "Return the first REQUEST with METHOD."
  (car (last
        (reverse
         (cl-remove-if-not
          (lambda (request)
            (equal method (plist-get request :method)))
          requests)))))

(defun herdr-test-pane-lifecycle--request-value (request)
  "Return REQUEST's `doc.set' value."
  (cdr (assoc "value" (plist-get request :params))))

(defun herdr-test-pane-lifecycle--request-version (request)
  "Return REQUEST's CAS version."
  (cdr (assoc "version" (plist-get request :params))))

(defun herdr-test-pane-lifecycle--reply-set (session request version)
  "Apply a successful `doc.set' REPLY for REQUEST at VERSION."
  (herdr-session--handle-doc-reply
   session
   (list (cons "id" (plist-get request :id))
         (cons "result" (list (cons "version" version))))))

(defun herdr-test-pane-lifecycle--reply-get
    (session request raw version)
  "Apply a successful `doc.get' REPLY for REQUEST with RAW and VERSION."
  (herdr-session--handle-doc-reply
   session
   (list (cons "id" (plist-get request :id))
         (cons "result"
               (list (cons "value" raw)
                     (cons "version" version))))))

(defun herdr-test-pane-lifecycle--reply-conflict (session request)
  "Apply a CAS conflict REPLY for REQUEST."
  (herdr-session--handle-doc-reply
   session
   (list
    (cons "id" (plist-get request :id))
    (cons "error"
          '(("code" . -32000)
            ("message" . "document version conflict")
            ("data" . (("kind" . "conflict"))))))))

(defun herdr-test-pane-lifecycle--reply-error (session request)
  "Apply a non-conflict `doc.set' error REPLY for REQUEST."
  (herdr-session--handle-doc-reply
   session
   (list
    (cons "id" (plist-get request :id))
    (cons "error"
          '(("code" . -32001)
            ("message" . "simulated write error")
            ("data" . (("kind" . "error"))))))))

(defun herdr-test-pane-lifecycle--finish-terminal
    (session address)
  "Publish a natural `finished' Terminal event for ADDRESS."
  (let ((seq (1+ (herdr-session-seq session))))
    (herdr-session--handle-terminal-notification
     session
     `(("seq" . ,seq)
       ("terminal" . ,address)
       ("type" . "finished")
       ("data" . (("state" . "finished")
                  ("reason" . "exited"))))
     '(:connection-generation 1 :subscription-epoch 1))))

(ert-deftest herdr-test-app-pane-split-runs-terminal-then-doc-set ()
  "Split starts `terminal.run' before `doc.set' and never kills on success."
  (let* ((app (herdr-app-start 'pane-split-session 'pane-split-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 100)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a" 1.0)))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--index-terminal
           session "terminal-a" "/home/tester/project")
          (herdr-test-pane-lifecycle--load session raw 3)
          (herdr-test-pane-lifecycle--with-fake
              calls requests next-id
            (let ((transaction
                   (herdr-app-pane-split
                    app "right"
                    (herdr-test-pane-lifecycle--pane-key "pane-a"))))
              (should transaction)
              (should (equal (herdr-test-pane-lifecycle--methods calls)
                             '("terminal.run" "doc.set")))
              (let ((run (car (last calls))))
                (should
                 (equal (cdr (assoc "cwd" (plist-get run :params)))
                        "/home/tester/project"))
                ;; Core names are optional and live names are globally unique.
                ;; A directory basename must never be sent as terminal.name.
                (should-not
                 (assoc "name" (plist-get run :params))))
              (let* ((request
                      (herdr-test-pane-lifecycle--request
                       requests "doc.set"))
                     (value
                      (herdr-test-pane-lifecycle--request-value request)))
                (should request)
                (should (= 3
                           (herdr-test-pane-lifecycle--request-version
                            request)))
                (should-not
                 (herdr-session-pane-mutation-pane-present-p
                  value "space-a" "tab-a" "pane-a" "terminal-new"))
                (herdr-test-pane-lifecycle--reply-set
                 session request 4))
              (should-not
               (member "terminal.kill"
                       (herdr-test-pane-lifecycle--methods calls)))
              (should-not (herdr-app-pane-transaction-active app))
              (should-not (herdr-app-pane-transactions app))
              (let* ((slot
                      (herdr-session-document
                       session nil herdr-session-document-name))
                     (raw-after
                      (herdr-session-app-document-raw-value slot)))
                (should
                 (herdr-session-pane-mutation-pane-present-p
                  raw-after "space-a" "tab-a" "pane-a"
                  "terminal-a"))
                (should
                 (herdr-session-pane-mutation-pane-present-p
                  raw-after "space-a" "tab-a"
                  (plist-get transaction :new-pane-id)
                  "terminal-new"))))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-command-effect-seam ()
  "The Commands pane-split seam reaches the App transaction inside Layout."
  (let* ((app (herdr-app-start 'pane-command-session 'pane-command-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 150)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--index-terminal session "terminal-a")
          (herdr-test-pane-lifecycle--load session raw 2)
          (should (herdr-layout-frame-mode-active-p (selected-frame)))
          (herdr-test-pane-lifecycle--with-fake
              calls requests next-id
            (herdr-commands-submit
             'herdr-pane-split
             (list :direction "down"
                   :pane-key
                   (herdr-test-pane-lifecycle--pane-key "pane-a")))
            (should
             (eq (plist-get
                  (herdr-app-pane-transaction-active app)
                  :kind)
                 'split))
            (let ((request
                   (herdr-test-pane-lifecycle--request
                    requests "doc.set")))
              (should request)
              (herdr-test-pane-lifecycle--reply-set
               session request 3)))
          (should-not
           (member "terminal.kill"
                   (herdr-test-pane-lifecycle--methods calls))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-split-immediate-failure-kills-terminal ()
  "A synchronous CAS submission failure kills the just-started Terminal."
  (let* ((app (herdr-app-start 'pane-fail-session 'pane-fail-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--load session raw 1)
          (cl-letf
              (((symbol-function 'herdr-transport-call)
                (lambda (_transport method _params &rest _arguments)
                  (push (list :method method) calls)
                  (pcase method
                    ("terminal.run" '(("address" . "terminal-new")))
                    ("terminal.kill" '(("ok" . t))))))
               ((symbol-function 'herdr-transport-request-async)
                (lambda (&rest _arguments)
                  (signal 'herdr-transport-error
                          '("simulated submission failure")))))
            (herdr-app-pane-split
             app "right"
             (herdr-test-pane-lifecycle--pane-key "pane-a")))
          (should
           (equal (herdr-test-pane-lifecycle--methods calls)
                  '("terminal.run" "terminal.kill")))
          (should-not (herdr-app-pane-transaction-active app)))
(herdr-app-stop))))

(ert-deftest herdr-test-app-pane-split-conflict-retries-exactly-once ()
  "A CAS conflict reads the document once and retries the split once."
  (let* ((app (herdr-app-start 'pane-conflict-session 'pane-conflict-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 200)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--load session raw 3)
          (herdr-test-pane-lifecycle--with-fake
              calls requests next-id
            (herdr-app-pane-split
             app "down"
             (herdr-test-pane-lifecycle--pane-key "pane-a"))
            (let ((first
                   (herdr-test-pane-lifecycle--request
                    requests "doc.set")))
              (herdr-test-pane-lifecycle--reply-conflict
               session first))
            (let ((get
                   (herdr-test-pane-lifecycle--request
                    requests "doc.get")))
              (should get)
              (herdr-test-pane-lifecycle--reply-get
               session get raw 7))
            (let ((retry
                   (herdr-test-pane-lifecycle--request
                    requests "doc.set")))
              (should (= 2
                         (length
                          (cl-remove-if-not
                           (lambda (request)
                             (equal "doc.set"
                                    (plist-get request :method)))
                           requests))))
              (should (= 7
                         (herdr-test-pane-lifecycle--request-version
                          retry)))
              (herdr-test-pane-lifecycle--reply-set
               session retry 8))
            (should (= 1
                       (length
                        (cl-remove-if-not
                         (lambda (request)
                           (equal "doc.get"
                                  (plist-get request :method)))
                         requests))))
            (should-not
             (member "terminal.kill"
                     (herdr-test-pane-lifecycle--methods calls)))
            (should-not (herdr-app-pane-transaction-active app))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-read-error-releases-queue ()
  "A failed read must spare the split and unblock close."
  (herdr-test-pane-lifecycle--unresolved-read 'error))

(ert-deftest herdr-test-app-pane-hung-read-releases-queue ()
  "Unanswered reads have a finite budget even while connected."
  (herdr-test-pane-lifecycle--unresolved-read 'hang))

(defun herdr-test-pane-lifecycle--unresolved-read (scenario)
  "Queue a close behind a split with an unresolved read in SCENARIO."
  (let* ((app (herdr-app-start 'pane-read-session 'pane-read-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil) (requests nil) (next-id 250)
         (now (float-time))
         (native-comp-enable-subr-trampolines nil)
         (raw (herdr-test-pane-lifecycle--document
               (list (herdr-test-pane-lifecycle--block "pane-a" "terminal-a")
                     (herdr-test-pane-lifecycle--block "pane-b" "terminal-b")))))
    (unwind-protect
        (progn
          (setf (herdr-app-lifecycle-running-p app) t)
          (herdr-test-pane-lifecycle--index-terminal session "terminal-b")
          (herdr-test-pane-lifecycle--load session raw 3)
          (herdr-test-pane-lifecycle--with-fake
              calls requests next-id
            (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now)))
              (herdr-app-pane-split app "right" (herdr-test-pane-lifecycle--pane-key "pane-a"))
              (herdr-app-pane-close app (herdr-test-pane-lifecycle--pane-key "pane-b"))
              (cl-incf now 11)
              (herdr-app-lifecycle-tick app)
              (let ((read (herdr-test-pane-lifecycle--request requests "doc.get")))
                (should read)
                (if (eq scenario 'error)
                    (herdr-test-pane-lifecycle--reply-error session read)
                  (dotimes (_ 3)
                    (cl-incf now 16)
                    (herdr-app-lifecycle-tick app))
                  (should (= 3 (cl-count "doc.get" (herdr-test-pane-lifecycle--methods calls)
                                         :test #'equal)))))
              (herdr-app-lifecycle-tick app)
              (should-not (member "terminal.kill" (herdr-test-pane-lifecycle--methods calls)))
              (should (= 2 (cl-count "doc.set" (herdr-test-pane-lifecycle--methods calls)
                                     :test #'equal)))
              ;; A late error for the split must not fail the queued close.
              (herdr-test-pane-lifecycle--reply-error session (car (last requests)))
              (herdr-test-pane-lifecycle--reply-set
               session (herdr-test-pane-lifecycle--request requests "doc.set") 4)
              (should (= 1 (cl-count "terminal.kill" (herdr-test-pane-lifecycle--methods calls)
                                     :test #'equal))))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-notification-before-conflict-retries ()
  "Reading a concurrent edit before CAS rejection must preserve one retry."
  (let* ((app (herdr-app-start 'pane-race-session 'pane-race-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil) (requests nil) (next-id 250)
         (raw (herdr-test-pane-lifecycle--document
               (list (herdr-test-pane-lifecycle--block "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--load session raw 3)
          (herdr-test-pane-lifecycle--with-fake
              calls requests next-id
            (herdr-app-pane-split app "right" (herdr-test-pane-lifecycle--pane-key "pane-a"))
            (let ((first (herdr-test-pane-lifecycle--request requests "doc.set")))
              (herdr-session-handle-notification
               session '(("method" . "event")
                         ("params" . (("seq" . 2) ("type" . "doc")
                                      ("data" . (("name" . "herdr-app") ("version" . 4))))))
               '(:connection-generation 1 :subscription-epoch 1))
              (let ((read (herdr-test-pane-lifecycle--request requests "doc.get")))
                (should read)
                (herdr-test-pane-lifecycle--reply-get session read raw 4))
              (should-not (member "terminal.kill" (herdr-test-pane-lifecycle--methods calls)))
              (herdr-test-pane-lifecycle--reply-conflict session first)
              (herdr-test-pane-lifecycle--reply-get
               session (herdr-test-pane-lifecycle--request requests "doc.get") raw 4)
              (let ((retry (herdr-test-pane-lifecycle--request requests "doc.set")))
                (should (= 4 (herdr-test-pane-lifecycle--request-version retry)))
                (herdr-test-pane-lifecycle--reply-set session retry 5))
              (should (= 2 (cl-count "doc.set" (herdr-test-pane-lifecycle--methods calls)
                                     :test #'equal)))
              (should-not (member "terminal.kill" (herdr-test-pane-lifecycle--methods calls))))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-split-read-timeout-preserves-terminal ()
  "A lost write reply followed by a read timeout leaves the split intact."
  (let* ((app (herdr-app-start 'pane-timeout-session 'pane-timeout-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 250)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--load session raw 3)
          (herdr-test-pane-lifecycle--with-fake
              calls requests next-id
            (herdr-app-pane-split
             app "right"
             (herdr-test-pane-lifecycle--pane-key "pane-a"))
            (let ((written (herdr-test-pane-lifecycle--request-value
                            (herdr-test-pane-lifecycle--request requests "doc.set")))
                  (now (+ (float-time) 16))
                  (native-comp-enable-subr-trampolines nil))
              (herdr-session-request-document-get session nil "herdr-app" t)
              (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now)))
                (herdr-session-check-recovery-read session))
              (should-not (member "terminal.kill" (herdr-test-pane-lifecycle--methods calls)))
              (should (= 2 (cl-count "doc.get" (herdr-test-pane-lifecycle--methods calls)
                                      :test #'equal)))
              (herdr-test-pane-lifecycle--reply-get
               session (herdr-test-pane-lifecycle--request requests "doc.get") written 4)
              (should-not (herdr-app-pane-transaction-active app))
              (should-not (member "terminal.kill" (herdr-test-pane-lifecycle--methods calls))))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-split-timeout-recovers-without-rewrite ()
  "The App supervisor reads back an unresolved split and never rewrites it."
  (let* ((app (herdr-app-start 'pane-timeout-session 'pane-timeout-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 250)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--load session raw 3)
          (herdr-test-pane-lifecycle--with-fake
              calls requests next-id
            (herdr-app-pane-split
             app "right"
             (herdr-test-pane-lifecycle--pane-key "pane-a"))
            (setf
             (herdr-app-pane-transaction-active app)
             (plist-put
              (herdr-app-pane-transaction-active app)
              :deadline 0))
            (herdr-app--recover-pane-transactions app)
            (should
             (eq (plist-get
                  (herdr-app-pane-transaction-active app)
                  :phase)
                 'awaiting-recovery))
            (let ((get
                   (herdr-test-pane-lifecycle--request
                    requests "doc.get")))
              (should get)
              (herdr-test-pane-lifecycle--reply-get
               session get raw 4))
            (should
             (member "terminal.kill"
                     (herdr-test-pane-lifecycle--methods calls)))
            (should (= 1
                       (length
                        (cl-remove-if-not
                         (lambda (request)
                           (equal "doc.set"
                                  (plist-get request :method)))
                         requests))))
            (should-not (herdr-app-pane-transaction-active app))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-split-second-conflict-kills ()
  "A second CAS conflict fails the split and kills its new Terminal."
  (let* ((app (herdr-app-start 'pane-2c-session 'pane-2c-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 300)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--load session raw 3)
          (herdr-test-pane-lifecycle--with-fake
              calls requests next-id
            (herdr-app-pane-split
             app "right"
             (herdr-test-pane-lifecycle--pane-key "pane-a"))
            (herdr-test-pane-lifecycle--reply-conflict
             session
             (herdr-test-pane-lifecycle--request
              requests "doc.set"))
            (herdr-test-pane-lifecycle--reply-get
             session
             (herdr-test-pane-lifecycle--request
              requests "doc.get")
             raw 7)
            (herdr-test-pane-lifecycle--reply-conflict
             session
             (herdr-test-pane-lifecycle--request
              requests "doc.set")))
          (should
           (member "terminal.kill"
                   (herdr-test-pane-lifecycle--methods calls)))
          (should-not (herdr-app-pane-transaction-active app))
          (should-not (herdr-app-pane-transactions app)))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-close-kills-after-document-acceptance ()
  "Explicit close submits CAS first and kills only after the accepted load."
  (let* ((app (herdr-app-start 'pane-close-session 'pane-close-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 400)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")
            (herdr-test-pane-lifecycle--block
             "pane-b" "terminal-b")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--index-terminal session "terminal-a")
          (herdr-test-pane-lifecycle--index-terminal session "terminal-b")
          (herdr-test-pane-lifecycle--load session raw 5)
          (herdr-test-pane-lifecycle--with-fake
              calls requests next-id
            (herdr-app-pane-close
             app (herdr-test-pane-lifecycle--pane-key "pane-a"))
            (should
             (equal (herdr-test-pane-lifecycle--methods calls)
                    '("doc.set")))
            (should-not
             (member "terminal.kill"
                     (herdr-test-pane-lifecycle--methods calls)))
            (let ((request
                   (herdr-test-pane-lifecycle--request
                    requests "doc.set")))
              (herdr-test-pane-lifecycle--reply-set
               session request 6))
            (should
             (equal (herdr-test-pane-lifecycle--methods calls)
                    '("doc.set" "terminal.kill")))
            (should
             (equal (plist-get (car calls) :params)
                    '(("terminal" . "terminal-a"))))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-close-last-pane-confirms-space ()
  "Closing the last Pane uses the Space confirmation and cascades empty Space."
  (let* ((app (herdr-app-start 'pane-last-session 'pane-last-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 500)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a"))))
         (prompt nil)
         (answers nil))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--load session raw 1)
          (cl-letf
              (((symbol-function 'herdr-layout-space-close-descriptor)
                (lambda (&rest _arguments)
                  '(:name "Space A" :tab-count 1
                    :terminal-count 1)))
               ((symbol-function 'y-or-n-p)
                (lambda (format-string)
                  (setq prompt format-string)
                  (car answers))))
            (setq answers '(nil))
            (should-not
             (herdr-app-pane-close
              app (herdr-test-pane-lifecycle--pane-key "pane-a")))
            (should (string-match-p "Close Herdr Space \"Space A\""
                                    prompt))
            (should-not calls)
            (should-not requests)
            (setq answers '(t))
            (herdr-test-pane-lifecycle--with-fake
                calls requests next-id
              (herdr-app-pane-close
               app (herdr-test-pane-lifecycle--pane-key "pane-a"))
              (let ((request
                     (herdr-test-pane-lifecycle--request
                      requests "doc.set")))
                (should request)
                (herdr-test-pane-lifecycle--reply-set
                 session request 2)))
            (should (member "terminal.kill"
                            (herdr-test-pane-lifecycle--methods calls)))
            (let* ((slot
                    (herdr-session-document
                     session nil herdr-session-document-name))
                   (raw-after
                    (herdr-session-app-document-raw-value slot)))
              (should
               (equal [] (cdr (assoc "spaces" raw-after)))))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-finished-cascades-without-kill ()
  "A bound Terminal `finished' removes its Pane and empty Tab/Space."
  (let* ((app (herdr-app-start 'pane-finish-session 'pane-finish-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 600)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--index-terminal session "terminal-a")
          (herdr-test-pane-lifecycle--load session raw 1)
          (cl-letf
              (((symbol-function 'y-or-n-p)
                (lambda (&rest _arguments)
                  (ert-fail "Natural exit asked for Space confirmation"))))
            (herdr-test-pane-lifecycle--with-fake
                calls requests next-id
              (herdr-test-pane-lifecycle--finish-terminal
               session "terminal-a")
              (let ((request
                     (herdr-test-pane-lifecycle--request
                      requests "doc.set")))
                (should request)
                (should-not
                 (member "terminal.kill"
                         (herdr-test-pane-lifecycle--methods calls)))
                (herdr-test-pane-lifecycle--reply-set
                 session request 2)))
            (should-not
             (member "terminal.kill"
                     (herdr-test-pane-lifecycle--methods calls))))
          (let* ((slot
                  (herdr-session-document
                   session nil herdr-session-document-name))
                 (raw-after
                  (herdr-session-app-document-raw-value slot)))
            (should (equal [] (cdr (assoc "spaces" raw-after))))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-finished-unbound-does-not-write ()
  "A finished Terminal with no Pane leaves the document untouched."
  (let* ((app (herdr-app-start 'pane-unbound-session 'pane-unbound-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 700)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--index-terminal session "terminal-a")
          (herdr-test-pane-lifecycle--index-terminal session "terminal-other")
          (herdr-test-pane-lifecycle--load session raw 1)
          (herdr-test-pane-lifecycle--with-fake
              calls requests next-id
            (herdr-test-pane-lifecycle--finish-terminal
             session "terminal-other"))
          (should-not
           (cl-find-if
            (lambda (request)
              (equal "doc.set" (plist-get request :method)))
            requests))
          (should-not
           (cl-find-if
            (lambda (call)
              (equal "terminal.kill" (plist-get call :method)))
            calls))
          (should-not (herdr-app-pane-transaction-active app)))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-close-and-finish-converge ()
  "Explicit close and natural finish produce one write and one kill."
  (let* ((app (herdr-app-start 'pane-converge-session 'pane-converge-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 800)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--index-terminal session "terminal-a")
          (herdr-test-pane-lifecycle--load session raw 1)
          (cl-letf
              (((symbol-function 'herdr-layout-space-close-descriptor)
                (lambda (&rest _arguments)
                  '(:name "Space A" :tab-count 1
                    :terminal-count 1)))
               ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (herdr-test-pane-lifecycle--with-fake
                calls requests next-id
              (herdr-app-pane-close
               app (herdr-test-pane-lifecycle--pane-key "pane-a"))
              (herdr-test-pane-lifecycle--finish-terminal
               session "terminal-a")
              (should (= 1
                         (length
                          (cl-remove-if-not
                           (lambda (request)
                             (equal "doc.set"
                                    (plist-get request :method)))
                           requests))))
              (let ((request
                     (herdr-test-pane-lifecycle--request
                      requests "doc.set")))
                (herdr-test-pane-lifecycle--reply-set
                 session request 2))
              (herdr-test-pane-lifecycle--finish-terminal
               session "terminal-a")
              (should (= 1
                         (length
                          (cl-remove-if-not
                           (lambda (request)
                             (equal "doc.set"
                                    (plist-get request :method)))
                           requests))))
              (should (= 1
                         (length
                          (cl-remove-if-not
                           (lambda (call)
                             (equal "terminal.kill"
                                    (plist-get call :method)))
                           calls)))))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-close-error-falls-back-to-finished ()
  "A failed explicit close whose Terminal finished converges to natural exit."
  (let* ((app (herdr-app-start 'pane-fallback-session 'pane-fallback-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 950)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--index-terminal session "terminal-a")
          (herdr-test-pane-lifecycle--load session raw 1)
          (cl-letf
              (((symbol-function 'herdr-layout-space-close-descriptor)
                (lambda (&rest _arguments)
                  '(:name "Space A" :tab-count 1
                    :terminal-count 1)))
               ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (herdr-test-pane-lifecycle--with-fake
                calls requests next-id
              (herdr-app-pane-close
               app (herdr-test-pane-lifecycle--pane-key "pane-a"))
              (herdr-test-pane-lifecycle--finish-terminal
               session "terminal-a")
              (herdr-test-pane-lifecycle--reply-error
               session
               (herdr-test-pane-lifecycle--request
                requests "doc.set"))
              (should (= 2
                         (length
                          (cl-remove-if-not
                           (lambda (request)
                             (equal "doc.set"
                                    (plist-get request :method)))
                           requests))))
              (should-not
               (member "terminal.kill"
                       (herdr-test-pane-lifecycle--methods calls)))
              (let ((request
                     (car
                      (cl-remove-if-not
                       (lambda (request)
                         (equal "doc.set"
                                (plist-get request :method)))
                       requests))))
                (herdr-test-pane-lifecycle--reply-set
                 session request 3))
              (should-not (herdr-app-pane-transaction-active app))
              (let* ((slot
                      (herdr-session-document
                       session nil herdr-session-document-name))
                     (raw-after
                      (herdr-session-app-document-raw-value slot)))
                (should (equal [] (cdr (assoc "spaces" raw-after))))))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-pane-close-external-removal-is-accepted ()
  "An external document removal accepts the pending close and kills once."
  (let* ((app (herdr-app-start 'pane-external-session 'pane-external-layout))
         (session (herdr-test-pane-lifecycle--ready app))
         (calls nil)
         (requests nil)
         (next-id 900)
         (raw
          (herdr-test-pane-lifecycle--document
           (list
            (herdr-test-pane-lifecycle--block
             "pane-a" "terminal-a")))))
    (unwind-protect
        (progn
          (herdr-test-pane-lifecycle--index-terminal session "terminal-a")
          (herdr-test-pane-lifecycle--load session raw 1)
          (cl-letf
              (((symbol-function 'herdr-layout-space-close-descriptor)
                (lambda (&rest _arguments)
                  '(:name "Space A" :tab-count 1
                    :terminal-count 1)))
               ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (herdr-test-pane-lifecycle--with-fake
                calls requests next-id
              (herdr-app-pane-close
               app (herdr-test-pane-lifecycle--pane-key "pane-a"))
              ;; Another client removed the Space before this write landed.
              (herdr-test-pane-lifecycle--load session nil 9)
              (should (= 1
                         (length
                          (cl-remove-if-not
                           (lambda (call)
                             (equal "terminal.kill"
                                    (plist-get call :method)))
                           calls))))
              (herdr-test-pane-lifecycle--finish-terminal
               session "terminal-a")
              (should (= 1
                         (length
                          (cl-remove-if-not
                           (lambda (request)
                             (equal "doc.set"
                                    (plist-get request :method)))
                           requests))))
              (should-not (herdr-app-pane-transaction-active app)))))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-window-command-dispatch-routes-native-actions ()
  "Native Window actions route to the App Pane transaction seam."
  (let ((app (herdr-app--make))
        calls)
    (cl-letf
        (((symbol-function 'herdr-app-pane-split)
          (lambda (_app direction pane-key frame)
            (push (list 'split direction pane-key frame) calls)
            'queued))
         ((symbol-function 'herdr-app-pane-close)
          (lambda (_app pane-key frame)
            (push (list 'close pane-key frame) calls)
            'queued)))
      (dolist (case
               '((split-down . down)
                 (split-right . right)))
        (should
         (herdr-app--window-command-dispatch
          app
          (list :action (car case)
                :pane-key (intern (format "pane-%s" (cdr case)))
                :frame (intern (format "frame-%s" (cdr case)))))))
      (should
       (herdr-app--window-command-dispatch
        app
        (list :action 'delete-pane
              :pane-key 'pane-close
              :frame 'frame-close))))
    (should
     (equal
      (nreverse calls)
      '((split down pane-down frame-down)
        (split right pane-right frame-right)
        (close pane-close frame-close))))
    (should-error
     (herdr-app--window-command-dispatch
      app '(:action unknown-window-action))
     :type 'herdr-app-error)))

(provide 'herdr-app-pane-lifecycle-tests)

;;; herdr-app-pane-lifecycle-tests.el ends here
