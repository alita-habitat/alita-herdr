;;; herdr-layout-terminal-cwd-tests.el --- Layout display CWD ERT -*- lexical-binding: t; -*-

;;; Commentary:

;; Regression coverage for the M3-B3/B4 usability repair probe: Layout's
;; display CWD must prefer `foreground.cwd' over the Terminal's top-level
;; `cwd'.  The latter can lag behind while the foreground process has already
;; changed directory.  Session canonical facts are never written here.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)

(defun herdr-layout-cwd-tests--directory (name)
  "Return NAME as an existing-style absolute directory name."
  (file-name-as-directory
   (expand-file-name name temporary-file-directory)))

(defun herdr-layout-cwd-tests--terminal
    (address cwd foreground &optional seq)
  "Return a Session-style terminal plist with ADDRESS, CWD, FOREGROUND, SEQ."
  (list :address address
        :identity address
        :state "live"
        :cwd cwd
        :foreground foreground
        :seq (or seq 0)))

(defun herdr-layout-cwd-tests--event (event-id payload context)
  "Return a session/notification EVENT carrying PAYLOAD and CONTEXT."
  (list :event-id event-id
        :type 'session/notification
        :source 'session
        :session-id 's1
        :payload
        (list :notification-type 'session-terminal-transition
              :data payload)
        :context context))

(defun herdr-layout-cwd-tests--commit (layout event)
  "Submit EVENT to LAYOUT and commit its reducer state like Runtime."
  (let ((result (herdr-layout-submit-event layout event)))
    (herdr-layout--commit-result layout result)
    result))

(ert-deftest herdr-layout-terminal-cwd-prefers-foreground-over-stale-top-level ()
  "Display CWD and tree root follow foreground CWD, not stale top-level cwd."
  (let* ((layout (herdr-layout-create 'layout-cwd-foreground))
         (old (herdr-layout-cwd-tests--directory "herdr-cwd-old"))
         (alpha (herdr-layout-cwd-tests--directory "herdr-cwd-alpha"))
         (bravo (herdr-layout-cwd-tests--directory "herdr-cwd-bravo"))
         (terminal
          (herdr-layout-cwd-tests--terminal
           "t1" old (list :pid 9 :cwd alpha) 1))
         (original (copy-tree terminal t)))
    (herdr-layout-sync-terminals
     layout (list terminal)
     :seq 1
     :connection-generation 1
     :subscription-epoch 1)
    ;; The top-level cwd is old but the live foreground is already alpha.
    (should (equal alpha
                   (herdr-layout-terminal-cwd layout "t1")))
    (should (equal alpha
                   (herdr-layout-tree-root layout)))
    ;; Projecting the canonical fact does not mutate the input record.
    (should (equal original terminal))
    ;; A later foreground update with the same stale top-level cwd follows
    ;; the new foreground directory immediately.
    (herdr-layout-sync-terminals
     layout
     (list (herdr-layout-cwd-tests--terminal
            "t1" old (list :pid 10 :cwd bravo) 2))
     :seq 2
     :connection-generation 1
     :subscription-epoch 1)
    (should (equal bravo
                   (herdr-layout-terminal-cwd layout "t1")))
    (should (equal bravo
                   (herdr-layout-tree-root layout)))
    (should (= 2
               (herdr-layout-ui-session-seq
                (herdr-layout--state layout))))))

(ert-deftest herdr-layout-terminal-foreground-event-updates-display-cwd ()
  "A foreground Session event updates display CWD and the follow tree root."
  (let* ((layout (herdr-layout-create 'layout-cwd-event))
         (old (herdr-layout-cwd-tests--directory "herdr-cwd-event-old"))
         (alpha (herdr-layout-cwd-tests--directory "herdr-cwd-event-alpha"))
         (bravo (herdr-layout-cwd-tests--directory "herdr-cwd-event-bravo"))
         (key '(:core-id "core-test" :address "t1"))
         (context '(:connection-generation 1
                    :subscription-epoch 1))
         (record
          (herdr-layout-cwd-tests--terminal
           "t1" old (list :pid 10 :cwd alpha) 0)))
    (herdr-layout-sync-terminals
     layout
     (list (herdr-layout-cwd-tests--terminal "t1" old nil 0))
     :seq 1
     :connection-generation 1
     :subscription-epoch 1)
    (should (equal old
                   (herdr-layout-terminal-cwd layout "t1")))
    (herdr-layout-cwd-tests--commit
     layout
     (herdr-layout-cwd-tests--event
      1
      (list :transition
            (list :kind 'foreground
                  :terminal "t1"
                  :key key
                  :seq 2)
            :terminal "t1"
            :key key
            :record record
            :seq 2
            :references nil)
      context))
    (should (equal alpha
                   (herdr-layout-terminal-cwd layout "t1")))
    (should (equal alpha
                   (herdr-layout-tree-root layout)))
    ;; Another foreground event advances the display without a new snapshot.
    (herdr-layout-cwd-tests--commit
     layout
     (herdr-layout-cwd-tests--event
      2
      (list :transition
            (list :kind 'foreground
                  :terminal "t1"
                  :key key
                  :seq 3)
            :terminal "t1"
            :key key
            :record
            (herdr-layout-cwd-tests--terminal
             "t1" old (list :pid 11 :cwd bravo) 0)
            :seq 3
            :references nil)
      context))
    (should (equal bravo
                   (herdr-layout-terminal-cwd layout "t1")))
    (should (equal bravo
                   (herdr-layout-tree-root layout)))))

(ert-deftest herdr-layout-terminal-cwd-falls-back-without-foreground-cwd ()
  "Top-level cwd remains the display fallback when foreground has no cwd."
  (let* ((layout (herdr-layout-create 'layout-cwd-fallback))
         (top (herdr-layout-cwd-tests--directory "herdr-cwd-top"))
         (fallback (herdr-layout-cwd-tests--directory "herdr-cwd-fallback")))
    (herdr-layout-sync-terminals
     layout
     (list (herdr-layout-cwd-tests--terminal "t1" top nil 1))
     :seq 1
     :connection-generation 1
     :subscription-epoch 1)
    (should (equal top
                   (herdr-layout-terminal-cwd layout "t1")))
    (should (equal top
                   (herdr-layout-tree-root layout)))
    ;; Foreground exists but carries no cwd.
    (herdr-layout-sync-terminals
     layout
     (list (herdr-layout-cwd-tests--terminal
            "t1" fallback (list :pid 12) 2))
     :seq 2
     :connection-generation 1
     :subscription-epoch 1)
    (should (equal fallback
                   (herdr-layout-terminal-cwd layout "t1")))
    (should (equal fallback
                   (herdr-layout-tree-root layout)))
    ;; An explicit foreground null also falls back to the top-level cwd.
    (herdr-layout-sync-terminals
     layout
     (list (herdr-layout-cwd-tests--terminal "t1" top :null 3))
     :seq 3
     :connection-generation 1
     :subscription-epoch 1)
    (should (equal top
                   (herdr-layout-terminal-cwd layout "t1")))
    (should (equal top
                   (herdr-layout-tree-root layout)))))

(provide 'herdr-layout-terminal-cwd-tests)
;;; herdr-layout-terminal-cwd-tests.el ends here
