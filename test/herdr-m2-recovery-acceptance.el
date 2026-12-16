;;; herdr-m2-recovery-acceptance.el --- Independent M2 recovery checks -*- lexical-binding: t; -*-

;;; Commentary:

;; Additional M2 recovery acceptance checks.  These are intentionally kept
;; outside the frozen 13-case M2-4 harness so that suite remains comparable.
;; A failure here documents a contract defect without modifying production code.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-app)
(require 'herdr-layout)
(require 'herdr-session)

(defconst herdr-m2-recovery-acceptance--core-id
  "core-m2-recovery-acceptance")

(defun herdr-m2-recovery-acceptance--terminal
    (address title &optional attach-epoch)
  "Return a Layout projection Terminal for ADDRESS and TITLE.
ATTACH-EPOCH defaults to zero."
  (let ((key (list :core-id
                   herdr-m2-recovery-acceptance--core-id
                   :address address)))
    (list
     :key (copy-tree key t)
     :record
     (list :key (copy-tree key t)
           :address address
           :unqualified-address address
           :state 'live
           :availability 'available
           :cwd "/tmp"
           :title title
           :attach-epoch (or attach-epoch 0)))))

(defun herdr-m2-recovery-acceptance--projection
    (seq generation epoch terminals)
  "Return a minimal Layout projection from routing and TERMINALS."
  (list :projection-version 1
        :session-id 'm2-recovery-acceptance-session
        :core
        (list :id herdr-m2-recovery-acceptance--core-id
              :name "m2-recovery-acceptance-host"
              :protocol-generation 1)
        :routing
        (list :connection-generation generation
              :subscription-epoch epoch
              :seq seq
              :state 'ready)
        :terminals terminals
        :documents nil
        :references nil))

(defun herdr-m2-recovery-acceptance--terminal-addresses (state)
  "Return sorted Terminal addresses currently stored in STATE."
  (let (addresses)
    (maphash
     (lambda (address _terminal)
       (push address addresses))
     (herdr-layout-ui-terminals state))
    (sort addresses #'string<)))

(ert-deftest herdr-m2-recovery-duplicate-projection-is-discarded ()
  "A same-seq projection with different content must not replace Layout data."
  (let* ((layout
          (herdr-layout-create 'duplicate-projection-layout))
         (state
          (herdr-layout--copy-state
           (herdr-layout--state layout)))
         (initial
          (herdr-m2-recovery-acceptance--projection
           10 2 4
           (list
            (herdr-m2-recovery-acceptance--terminal
             "t1" "initial"))))
         (conflicting-duplicate
          (herdr-m2-recovery-acceptance--projection
           10 2 4
           (list
            (herdr-m2-recovery-acceptance--terminal
             "t2" "duplicate-conflict")))))
    (setq state
          (car (herdr-layout--apply-projection
                layout state initial)))
    (let ((before
           (copy-tree
            (herdr-layout-ui-projection state) t))
          (stale-before
           (herdr-layout-ui-stale-count state)))
      (setq state
            (car
             (herdr-layout--apply-projection
              layout state conflicting-duplicate)))
      (should (= (1+ stale-before)
                 (herdr-layout-ui-stale-count state)))
      (should (equal before
                     (herdr-layout-ui-projection state)))
      (should (equal '("t1")
                     (herdr-m2-recovery-acceptance--terminal-addresses
                      state)))
      (should (= 10
                 (herdr-layout-ui-session-seq state))))))

(ert-deftest herdr-m2-recovery-stale-bridge-generation-is-discarded ()
  "An old-generation bridge callback must not mutate Layout Terminal state."
  (let* ((layout
          (herdr-layout-create 'stale-bridge-generation-layout))
         (state
          (herdr-layout--copy-state
           (herdr-layout--state layout)))
         (terminal
          (herdr-m2-recovery-acceptance--terminal
           "t1" "initial" 0))
         (projection
          (herdr-m2-recovery-acceptance--projection
           10 2 4 (list terminal)))
         (stale-event
          (list
           :payload
           (list :terminal-id "t1"
                 :terminal-identity
                 (list
                  :core-id
                  herdr-m2-recovery-acceptance--core-id
                  :address "t1")
                 :operation 'detached
                 :state 'detached)
           :context
           (list :connection-generation 1
                 :subscription-epoch 4
                 :attach-epoch 0))))
    (setq state
          (car (herdr-layout--apply-projection
                layout state projection)))
    (let ((stale-before
           (herdr-layout-ui-stale-count state)))
      (setq state
            (car
             (herdr-layout--apply-bridge-lifecycle
              layout state stale-event)))
      (should (= (1+ stale-before)
                 (herdr-layout-ui-stale-count state)))
      (should
       (eq 'live
           (plist-get
            (gethash "t1"
                     (herdr-layout-ui-terminals state))
            :state))))))

(ert-deftest herdr-m2-recovery-document-event-without-seq-recovers ()
  "A malformed document event without seq must degrade and request resync."
  (let* ((session
          (herdr-session-create
           'm2-recovery-document-session
           herdr-m2-recovery-acceptance--core-id
           "m2-recovery-acceptance-host"))
         (requests nil))
    (setf (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-set-resync-port
     session
     (lambda (_session request)
       (push request requests)))
    (herdr-session-apply-snapshot
     session
     '(("seq" . 1)
       ("terminals" . [])))
    (herdr-session-handle-notification
     session
     '(("method" . "event")
       ("params"
        ("type" . "doc")
        ("data"
         ("name" . "herdr-app")
         ("version" . 2))))
     '(:connection-generation 1
       :subscription-epoch 1))
    (should (eq 'degraded
                (herdr-session-state session)))
    (should (herdr-session-resync-pending session))
    (should (= 1 (herdr-session-resync-count session)))
    (should (= 1 (herdr-session-seq session)))
    (should (= 1 (length requests)))
    (should
     (eq 'malformed-document-event
         (plist-get (car requests) :kind)))))

;;; herdr-m2-recovery-acceptance.el ends here
