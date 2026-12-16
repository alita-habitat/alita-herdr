;;; herdr-m3-b1-agent-projection-edge-tests.el --- Agent edge tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Supplement the frozen M3-B1 contract with status-word, ordering, lifecycle
;; and narrow transition checks.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-session)
(require 'herdr-test-helper)

(defconst herdr-m3-b1-edge--core-id "core-m3-b1-edge")

(defun herdr-m3-b1-edge--terminal
    (address &optional status state)
  "Return a minimal Terminal at ADDRESS with STATUS and STATE."
  (append
   `(("address" . ,address)
     ("state" . ,(or state "live"))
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

(defun herdr-m3-b1-edge--snapshot (seq &rest terminals)
  "Return a Terminal snapshot at SEQ containing TERMINALS."
  `(("seq" . ,seq)
    ("terminals" . ,(vconcat terminals))))

(defun herdr-m3-b1-edge--event (seq kind address data)
  "Return a Terminal event at SEQ for KIND, ADDRESS and DATA."
  `(("method" . "event")
    ("params" . (("seq" . ,seq)
                 ("type" . ,kind)
                 ("terminal" . ,address)
                 ("data" . ,data)))))

(defun herdr-m3-b1-edge--session ()
  "Return an isolated Session with connection and subscription context."
  (let ((session
         (herdr-session-create
          'm3-b1-edge-session herdr-m3-b1-edge--core-id "local")))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    session))

(ert-deftest herdr-m3-b1-edge-agent-status-word-and-live-filter ()
  "Agents use valid words, stable key order and only live Terminals."
  (let* ((session (herdr-m3-b1-edge--session))
         (working
          (herdr-m3-b1-edge--terminal
           "z-working" '(("state" . "working"))))
         (idle
          (herdr-m3-b1-edge--terminal "a-idle" "idle")))
    (herdr-session-apply-snapshot
     session
     (herdr-m3-b1-edge--snapshot
      1
      working
      idle
      (herdr-m3-b1-edge--terminal "b-empty" "")
      (herdr-m3-b1-edge--terminal
       "c-no-state" '(("app" . "codex")))
      (herdr-m3-b1-edge--terminal
       "d-finished" "idle" "finished")
      (herdr-m3-b1-edge--terminal "e-number" 3)))
    (let* ((projection (herdr-session-project session))
           (agents (plist-get projection :agents))
           (terminal
            (herdr-session-terminal session "z-working")))
      (should
       (equal '("idle" "working")
              (mapcar (lambda (agent)
                        (plist-get agent :status-word))
                      agents)))
      (should
       (equal '("a-idle" "z-working")
              (mapcar
               (lambda (agent)
                 (plist-get agent :terminal-address))
               agents)))
      (setf (plist-get (car agents) :title) "mutated")
      (should
       (equal (format "title-%s" "a-idle")
              (plist-get
               (herdr-session-terminal session "a-idle")
               :title)))
      (should
       (equal '(("state" . "working"))
              (plist-get terminal :status))))))

(ert-deftest herdr-m3-b1-edge-transition-agent-tracks-narrow-fields ()
  "Status, turn, title and labels transitions carry the updated Agent."
  (let* ((session (herdr-m3-b1-edge--session))
         (context
          '(:connection-generation 1 :subscription-epoch 1))
         transition)
    (setf (herdr-session-notification-port session)
          (lambda (_session descriptor)
            (when (eq 'session-terminal-transition
                      (plist-get
                       (plist-get descriptor :payload)
                       :notification-type))
              (setq transition
                    (plist-get descriptor :payload)))))
    (herdr-session-apply-snapshot
     session
     (herdr-m3-b1-edge--snapshot
      1
      (herdr-m3-b1-edge--terminal
       "t1" '(("state" . "working")))))
    (herdr-session-handle-notification
     session
     (herdr-m3-b1-edge--event
      2 "status" "t1"
      '(("status" . (("state" . "idle")))
        ("status_ms" . 2200)))
     context)
    (herdr-session-handle-notification
     session
     (herdr-m3-b1-edge--event
      3 "turn" "t1" '(("turn" . 9) ("state" . "idle")))
     context)
    (herdr-session-handle-notification
     session
     (herdr-m3-b1-edge--event
      4 "title" "t1" '(("title" . "changed")))
     context)
    (herdr-session-handle-notification
     session
     (herdr-m3-b1-edge--event
      5 "labels" "t1"
      '(("labels" . (("book" . "edge")))))
     context)
    (let ((data (plist-get transition :data))
          (agent (plist-get
                  (plist-get transition :data)
                  :agent)))
      (should (eq t (plist-get data :agent-present)))
      (should (equal 9 (plist-get agent :turn)))
      (should (equal "idle" (plist-get agent :turn-state)))
      (should (equal "changed" (plist-get agent :title)))
      (should
       (equal '(("book" . "edge"))
              (plist-get agent :labels))))
    (herdr-session-handle-notification
     session
     (herdr-m3-b1-edge--event
      6 "status" "t1" '(("status" . (("app" . "codex")))))
     context)
    (should-not
     (plist-get (plist-get transition :data)
                :agent-present))
    (should-not
     (plist-get (plist-get transition :data)
                :agent))))

(ert-deftest herdr-m3-b1-edge-lost-agent-and-removed-delta ()
  "A live lost Terminal keeps its Agent; removal clears the Agent delta."
  (let* ((session (herdr-m3-b1-edge--session))
         (context
          '(:connection-generation 1 :subscription-epoch 1))
         transition)
    (setf (herdr-session-notification-port session)
          (lambda (_session descriptor)
            (when (eq 'session-terminal-transition
                      (plist-get
                       (plist-get descriptor :payload)
                       :notification-type))
              (setq transition
                    (plist-get descriptor :payload)))))
    (herdr-session-apply-snapshot
     session
     (herdr-m3-b1-edge--snapshot
      1 (herdr-m3-b1-edge--terminal "t1" "working")))
    (herdr-session-handle-notification
     session
     (herdr-m3-b1-edge--event
      2 "lost" "t1"
      '(("reason" . "holder_lost")
        ("exit_code" . :null)
        ("signal" . :null)
        ("finished_ms" . :null)))
     context)
    (should
     (eq t (plist-get (plist-get transition :data)
                      :agent-present)))
    (should
     (eq 'live
         (plist-get
          (plist-get (plist-get transition :data) :agent)
          :terminal-state)))
    (herdr-session-handle-notification
     session
     (herdr-m3-b1-edge--event 3 "removed" "t1" '())
     context)
    (should-not
     (plist-get (plist-get transition :data)
                :agent-present))
    (should-not
     (plist-get (plist-get transition :data)
                :agent))))

(provide 'herdr-m3-b1-agent-projection-edge-tests)
;;; herdr-m3-b1-agent-projection-edge-tests.el ends here
