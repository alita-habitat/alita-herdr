;;; herdr-session-terminal-tests.el --- Terminal read model tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise exact Terminal keys, lifecycle transitions and field increments in
;; the dedicated Session Terminal module.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-session-terminal)
(require 'herdr-session)
(require 'herdr-test-helper)

(defconst herdr-test-session-terminal-core-id "core-local-7")

(defun herdr-test-session-terminal--terminal
    (address &optional cwd created-ms)
  "Return a minimal real Core Terminal at ADDRESS and CWD."
  `(("address" . ,address)
    ("name" . ,(format "name-%s" address))
    ("labels" . (("book" . "m2")))
    ("argv" . ["/bin/sh"])
    ("cwd" . ,(or cwd "/tmp"))
    ("keep" . t)
    ("state" . "live")
    ("pid" . 4242)
    ("exit_code" . :null)
    ("signal" . :null)
    ("reason" . :null)
    ("created_ms" . ,(or created-ms 1000))
    ("finished_ms" . :null)
    ("screen" . "exact")
    ("cols" . 80)
    ("rows" . 24)
    ("identity" . "ghostty 1.2")
    ("status" . (("state" . "working")
                 ("app" . "codex")))
    ("status_ms" . 1100)
    ("records" . (("child" . (("state" . "idle")))))
    ("reported" . t)
    ("turn" . 3)
    ("title" . "real title")
    ("parent" . "t0")
    ("notify" . t)
    ("die_with_parent" . :false)
    ("rm" . :false)
    ("submit" . "return")
    ("stop" . "escape")
    ("paste_gap_ms" . 20)
    ("foreground" . (("pid" . 9)
                     ("name" . "shell")
                     ("argv" . ["/bin/sh"])
                     ("cwd" . "/foreground")))
    ("template" . "shell")
    ("first_message" . :null)))

(defun herdr-test-session-terminal--snapshot (seq &rest terminals)
  "Return a JSON event snapshot at SEQ with TERMINALS."
  `(("seq" . ,seq)
    ("terminals" . ,(vconcat terminals))))

(defun herdr-test-session-terminal--event
    (seq kind address data)
  "Return a JSON event notification for SEQ, KIND and ADDRESS."
  `(("method" . "event")
    ("params" . (("seq" . ,seq)
                 ("type" . ,kind)
                 ("terminal" . ,address)
                 ("data" . ,data)))))

(defun herdr-test-session-terminal--context (&optional generation epoch)
  "Return event context for GENERATION and EPOCH."
  (append
   (when generation
     (list :connection-generation generation))
   (when epoch
     (list :subscription-epoch epoch))))

(defun herdr-test-session-terminal--new ()
  "Return an isolated Session with a stable Core id."
  (herdr-session-create
   's1 herdr-test-session-terminal-core-id "local-host"))

(ert-deftest herdr-test-session-terminal-exact-fields-and-stable-key ()
  "Session stores real Core fields without fabricated placement records."
  (let* ((session (herdr-test-session-terminal--new))
         (snapshot
          (herdr-test-session-terminal--snapshot
           5 (herdr-test-session-terminal--terminal "t7" "/work" 1777))))
    (herdr-session-apply-snapshot session snapshot)
    (let ((terminal (herdr-session-terminal session "t7")))
      (should terminal)
      (should
       (equal
        (list :core-id herdr-test-session-terminal-core-id
              :address "t7")
        (plist-get terminal :key)))
      (should (equal "t7" (plist-get terminal :address)))
      (should (eq (plist-get terminal :state) 'live))
      (should (eq (plist-get terminal :availability) 'available))
      (should (equal "/work" (plist-get terminal :cwd)))
      (should
       (equal "/foreground"
              (cdr
               (assoc-string
                "cwd" (plist-get terminal :foreground)))))
      (should (equal 80 (plist-get terminal :cols)))
      (should (equal 24 (plist-get terminal :rows)))
      (should (equal "real title"
                     (plist-get terminal :title)))
      (should (equal 1100
                     (plist-get terminal :status-ms)))
      (should (plist-get terminal :records))
      (should (eq t (plist-get terminal :reported)))
      (should (= 3 (plist-get terminal :turn)))
      (should (equal "t0" (plist-get terminal :parent)))
      (should (= 1777 (plist-get terminal :created-ms)))
      (should (equal "ghostty 1.2"
                     (herdr-session-terminal-identity
                      terminal)))
      (dolist (absent '(:space :tab :pane :agent))
        (should-not (plist-member terminal absent)))
      (should (herdr-session-terminal
               session (plist-get terminal :key))))))

(ert-deftest herdr-test-session-identity-change-does-not-change-key ()
  "A full labels record may change identity without changing Terminal key."
  (let* ((session (herdr-test-session-terminal--new))
         (context
          (herdr-test-session-terminal--context 1 1)))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-terminal--snapshot
      5 (herdr-test-session-terminal--terminal "t1")))
    (let* ((before
            (herdr-session-terminal session "t1"))
           (record
            (copy-tree
             (herdr-test-session-terminal--terminal
              "t1" "/moved" 9999)
             t))
           (record
            (herdr-session--json-set
             record "identity" "tmux 3.6")))
      (herdr-session-handle-notification
       session
       (herdr-test-session-terminal--event
        6 "labels" "t1"
        (list (cons "labels" '(("book" . "new")))
              (cons "record" record)))
       context)
      (let ((after
             (herdr-session-terminal session "t1")))
        (should
         (equal (plist-get before :key)
                (plist-get after :key)))
        (should (equal "tmux 3.6"
                       (herdr-session-terminal-identity
                        after)))
        (should (= 9999
                   (plist-get after :created-ms)))))))

(ert-deftest herdr-test-session-kept-lost-keeps-live-state ()
  "A kept loss records unavailable phase without changing Core state."
  (let* ((session (herdr-test-session-terminal--new))
         (context
          (herdr-test-session-terminal--context 2 3)))
    (setf (herdr-session-connection-generation session) 2
          (herdr-session-subscription-epoch session) 3)
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-terminal--snapshot
      5 (herdr-test-session-terminal--terminal "t1")))
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      6 "lost" "t1"
      '(("reason" . "holder_lost")
        ("exit_code" . :null)
        ("signal" . :null)
        ("finished_ms" . :null)))
     context)
    (let ((terminal
           (herdr-session-terminal session "t1")))
      (should (eq (plist-get terminal :state) 'live))
      (should (eq (plist-get terminal :availability) 'lost))
      (should (eq (plist-get terminal :lifecycle-phase) 'lost))
      (should-not (plist-get terminal :pid))
      (should-not (plist-get terminal :foreground))
      (should (equal "holder_lost"
                     (plist-get terminal :reason))))))

(ert-deftest herdr-test-session-created-restarted-finished-removed ()
  "Terminal identity remains the same address through local lifecycle."
  (let* ((session (herdr-test-session-terminal--new))
         (context
          (herdr-test-session-terminal--context 1 1)))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-terminal--snapshot 1))
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      2 "created" "t1"
      (herdr-test-session-terminal--terminal "t1" "/one" 1))
     context)
    (let ((key
           (plist-get
            (herdr-session-terminal session "t1") :key)))
      (herdr-session-handle-notification
       session
       (herdr-test-session-terminal--event
        3 "restarted" "t1"
        (herdr-test-session-terminal--terminal
         "t1" "/two" 2))
       context)
      (let ((terminal
             (herdr-session-terminal session "t1")))
        (should (equal key (plist-get terminal :key)))
        (should (= 1 (plist-get terminal :attach-epoch)))
        (should (eq (plist-get terminal :lifecycle-phase)
                    'restarted))
        (should (equal "/two"
                       (plist-get terminal :cwd)))))
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      4 "finished" "t1"
      '(("reason" . "exited")
        ("exit_code" . 0)
        ("signal" . :null)
        ("finished_ms" . 4000)))
     context)
    (let ((terminal
           (herdr-session-terminal session "t1")))
      (should (eq (plist-get terminal :state) 'finished))
      (should (eq (plist-get terminal :availability)
                  'finished))
      (should (equal 0 (plist-get terminal :exit-code)))
      (should (= 4000
                 (plist-get terminal :finished-ms)))
      (should-not (plist-get terminal :foreground)))
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event 5 "removed" "t1" '())
     context)
    (should-not (herdr-session-terminal session "t1"))
    (should (= 5 (herdr-session-seq session)))))

(ert-deftest herdr-test-session-status-and-label-record-fields ()
  "Status replaces records/reported/ms and labels replace as a whole."
  (let* ((session (herdr-test-session-terminal--new))
         (context
          (herdr-test-session-terminal--context 1 1)))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-terminal--snapshot
      1 (herdr-test-session-terminal--terminal "t1")))
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      2 "status" "t1"
      '(("status" . (("state" . "done")))
        ("records" . ())
        ("reported" . t)
        ("status_ms" . 2200)))
     context)
    (let ((terminal
           (herdr-session-terminal session "t1")))
      (should (equal '(("state" . "done"))
                     (plist-get terminal :status)))
      (should-not (plist-get terminal :records))
      (should (= 2200
                 (plist-get terminal :status-ms))))
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      3 "status" "t1"
      '(("status" . (("state" . "idle")))
        ("records" . ())
        ("reported" . :false)))
     context)
    (let ((terminal
           (herdr-session-terminal session "t1")))
      (should (= 2200
                 (plist-get terminal :status-ms)))
      (should (eq (plist-get terminal :reported) :false)))
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      4 "labels" "t1"
      '(("labels" . (("fresh" . "yes")))))
     context)
    (should (equal '(("fresh" . "yes"))
                   (plist-get
                    (herdr-session-terminal session "t1")
                    :labels)))))

(ert-deftest herdr-test-session-turn-size-title-foreground-and-keep ()
  "All remaining public increment fields replace exact Terminal facts."
  (let* ((session (herdr-test-session-terminal--new))
         (context
          (herdr-test-session-terminal--context 1 1)))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-apply-snapshot
     session
     (herdr-test-session-terminal--snapshot
      1 (herdr-test-session-terminal--terminal "t1")))
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      2 "turn" "t1"
      '(("turn" . 4) ("state" . "idle")))
     context)
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      3 "title" "t1" '(("title" . "changed")))
     context)
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      4 "size" "t1" '(("cols" . 100) ("rows" . 30)))
     context)
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      5 "foreground" "t1"
      '(("pid" . 11)
        ("name" . "vim")
        ("argv" . ["vim"])
        ("cwd" . "/src")))
     context)
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      6 "keep" "t1" '(("keep" . :false)))
     context)
    (let ((terminal
           (herdr-session-terminal session "t1")))
      (should (= 4 (plist-get terminal :turn)))
      (should (equal "idle" (plist-get terminal :turn-state)))
      (should (equal "changed" (plist-get terminal :title)))
      (should (= 100 (plist-get terminal :cols)))
      (should (= 30 (plist-get terminal :rows)))
      (should (equal "/src"
                     (cdr
                      (assoc-string
                       "cwd"
                       (plist-get terminal :foreground)))))
      (should (eq (plist-get terminal :keep) :false)))
    (herdr-session-handle-notification
     session
     (herdr-test-session-terminal--event
      7 "foreground" "t1" :null)
     context)
    (should-not
     (plist-get
      (herdr-session-terminal session "t1")
      :foreground))))

;;; herdr-session-terminal-tests.el ends here
