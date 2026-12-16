;;; herdr-m3-b1-agent-projection-tests.el --- M3-B1 Agent projection contract -*- lexical-binding: t; -*-

;;; Commentary:

;; Freeze the M3-B1 rule that Agents are a read-only projection of Terminal
;; facts.  Agent identity is the Terminal key; there is no separate registry.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-session)
(require 'herdr-test-helper)

(defconst herdr-m3-b1--core-id "core-m3-b1")

(defun herdr-m3-b1--terminal (address &optional status)
  "Return a minimal exact Terminal at ADDRESS carrying STATUS."
  (append
   `(("address" . ,address)
     ("state" . "live")
     ("pid" . 4242)
     ("cwd" . ,(format "/tmp/%s" address))
     ("created_ms" . 1000)
     ("identity" . "ghostty-test")
     ("title" . ,(format "title-%s" address))
     ("labels" . (("book" . "m3-b1")))
     ("status_ms" . 1100)
     ("turn" . 7))
   (when status
     (list (cons "status" status)))))

(defun herdr-m3-b1--snapshot (seq &rest terminals)
  "Return a Terminal snapshot at SEQ containing TERMINALS."
  `(("seq" . ,seq)
    ("terminals" . ,(vconcat terminals))))

(defun herdr-m3-b1--event (seq kind address data)
  "Return a Terminal event at SEQ for KIND, ADDRESS and DATA."
  `(("method" . "event")
    ("params" . (("seq" . ,seq)
                 ("type" . ,kind)
                 ("terminal" . ,address)
                 ("data" . ,data)))))

(defun herdr-m3-b1--session ()
  "Return a Session with connection and subscription generations ready."
  (let ((session
         (herdr-session-create
          'm3-b1-session herdr-m3-b1--core-id "local")))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    session))

(defun herdr-m3-b1--agents (session)
  "Return SESSION projection's Agent list."
  (plist-get (herdr-session-project session) :agents))

(defun herdr-m3-b1--agent-for (session address)
  "Return SESSION's projected Agent for ADDRESS."
  (cl-find-if
   (lambda (agent)
     (equal address
            (plist-get agent :terminal-address)))
   (herdr-m3-b1--agents session)))

(ert-deftest herdr-m3-b1-agents-derive-from-all-terminal-status-words ()
  "Every Terminal with a status word projects exactly one Agent."
  (let* ((session (herdr-m3-b1--session))
         (working
          (herdr-m3-b1--terminal
           "t-working"
           '(("state" . "working")
             ("app" . "codex"))))
         (idle (herdr-m3-b1--terminal "t-idle" "idle"))
         (plain (herdr-m3-b1--terminal "t-plain")))
    (herdr-session-apply-snapshot
     session
     (herdr-m3-b1--snapshot 1 working idle plain))
    (let ((agents (herdr-m3-b1--agents session)))
      (should (= 2 (length agents)))
      (should
       (equal '("t-idle" "t-working")
              (sort
               (mapcar
                (lambda (agent)
                  (plist-get agent :terminal-address))
                agents)
               #'string<)))
      (let ((working-agent
             (herdr-m3-b1--agent-for session "t-working"))
            (idle-agent
             (herdr-m3-b1--agent-for session "t-idle")))
        (should working-agent)
        (should idle-agent)
        (should
         (equal
          (herdr-session-terminal-key
           herdr-m3-b1--core-id "t-working")
          (plist-get working-agent :key)))
        (should (equal "working"
                       (plist-get working-agent :status-word)))
        (should (equal "idle"
                       (plist-get idle-agent :status-word)))
        (should
         (equal '(("state" . "working")
                  ("app" . "codex"))
                (plist-get working-agent :status)))
        (should (= 1100
                   (plist-get working-agent :status-ms)))
        (should (= 7 (plist-get working-agent :turn)))
        (should
         (equal '(("book" . "m3-b1"))
                (plist-get working-agent :labels)))
        (should
         (equal "title-t-working"
                (plist-get working-agent :title)))
        (should
         (equal "/tmp/t-working"
                (plist-get working-agent :cwd)))
        (should
         (eq 'live (plist-get working-agent :terminal-state))))
      (should-not
       (herdr-m3-b1--agent-for session "t-plain")))))

(ert-deftest herdr-m3-b1-agent-projection-tracks-terminal-events ()
  "status, turn, labels and lifecycle events update Agent projection."
  (let* ((session (herdr-m3-b1--session))
         (context
          '(:connection-generation 1 :subscription-epoch 1)))
    (herdr-session-apply-snapshot
     session
     (herdr-m3-b1--snapshot
      1 (herdr-m3-b1--terminal
         "t1" '(("state" . "working")))))
    (herdr-session-handle-notification
     session
     (herdr-m3-b1--event
      2 "status" "t1"
      '(("status" . (("state" . "idle")))
        ("records" . ())
        ("reported" . t)
        ("status_ms" . 2200)))
     context)
    (herdr-session-handle-notification
     session
     (herdr-m3-b1--event 3 "turn" "t1" '(("turn" . 9)))
     context)
    (herdr-session-handle-notification
     session
     (herdr-m3-b1--event
      4 "labels" "t1" '(("labels" . (("book" . "new")))))
     context)
    (let ((agent (herdr-m3-b1--agent-for session "t1")))
      (should agent)
      (should (equal "idle" (plist-get agent :status-word)))
      (should (= 2200 (plist-get agent :status-ms)))
      (should (= 9 (plist-get agent :turn)))
      (should
       (equal '(("book" . "new"))
              (plist-get agent :labels))))
    (herdr-session-handle-notification
     session
     (herdr-m3-b1--event
      5 "finished" "t1"
      '(("reason" . "exited")
        ("exit_code" . 0)
        ("signal" . :null)
        ("finished_ms" . 5000)))
     context)
    (should-not (herdr-m3-b1--agent-for session "t1"))
    (should
     (equal '() (herdr-m3-b1--agents session)))))

(ert-deftest herdr-m3-b1-agent-projection-removes-deleted-terminal ()
  "removed Terminal removes its Agent without a second registry."
  (let ((session (herdr-m3-b1--session))
        (context
         '(:connection-generation 1 :subscription-epoch 1)))
    (herdr-session-apply-snapshot
     session
     (herdr-m3-b1--snapshot
      1 (herdr-m3-b1--terminal "t1" "working")))
    (should (herdr-m3-b1--agent-for session "t1"))
    (herdr-session-handle-notification
     session
     (herdr-m3-b1--event 2 "removed" "t1" '())
     context)
    (should-not (herdr-m3-b1--agent-for session "t1"))
    (should
     (equal '() (herdr-m3-b1--agents session)))))

(ert-deftest herdr-m3-b1-terminal-transition-carries-agent-update ()
  "Narrow Terminal transitions carry the authoritative Agent delta."
  (let ((session (herdr-m3-b1--session))
        (context
         '(:connection-generation 1 :subscription-epoch 1))
        transition)
    (herdr-session-set-notification-port
     session
     (lambda (_session descriptor)
       (when (eq 'session-terminal-transition
                 (plist-get
                  (plist-get descriptor :payload)
                  :notification-type))
         (setq transition
               (plist-get descriptor :payload)))))
    (herdr-session-apply-snapshot
     session
     (herdr-m3-b1--snapshot
      1 (herdr-m3-b1--terminal
         "t1" '(("state" . "working")))))
    (herdr-session-handle-notification
     session
     (herdr-m3-b1--event
      2 "status" "t1"
      '(("status" . (("state" . "idle")))
        ("records" . ())
        ("reported" . t)
        ("status_ms" . 2200)))
     context)
    (should transition)
    (should (eq t
                (plist-get
                 (plist-get transition :data)
                 :agent-present)))
    (should
     (equal
      "idle"
      (plist-get
       (plist-get
        (plist-get transition :data)
        :agent)
       :status-word)))
    (herdr-session-handle-notification
     session
     (herdr-m3-b1--event
      3 "finished" "t1"
      '(("reason" . "exited")
        ("exit_code" . 0)
        ("signal" . :null)
        ("finished_ms" . 5000)))
     context)
    (should-not
     (plist-get
      (plist-get transition :data)
      :agent-present))
    (should-not
     (plist-get
      (plist-get transition :data)
      :agent))))

(provide 'herdr-m3-b1-agent-projection-tests)
;;; herdr-m3-b1-agent-projection-tests.el ends here
