;;; herdr-m4-s2-resize-credit-tests.el --- M4-S2 App credit/resize/diagnostic tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 6 coverage at the composition root: credit belongs to the Terminal
;; that consumed the bytes and survives a Pane reattach exactly once;
;; attach failure, lost retry and ended keep one consistent diagnostic
;; contract; and window-requested resizes reach only the Core resize port
;; until Core applies the size, after which Engine and request agree.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-app)

(declare-function herdr-m4-s2-app--start
                  "herdr-m4-s2-multi-pane-tests" (session-id layout-id))
(declare-function herdr-m4-s2-app--recorder
                  "herdr-m4-s2-multi-pane-tests" (&rest arguments))
(declare-function herdr-m4-s2-streams--make
                  "herdr-m4-s2-multi-pane-tests" (&rest arguments))
(declare-function herdr-m4-s2-app--ready-app
                  "herdr-m4-s2-multi-pane-tests" (app terminals))
(declare-function herdr-m4-s2-app--with-transport-stubs
                  "herdr-m4-s2-multi-pane-tests" (recorder function))
(declare-function herdr-m4-s2-app--attach
                  "herdr-m4-s2-multi-pane-tests"
                  (app terminal-id streams &rest arguments))
(declare-function herdr-m4-s2-app--frame
                  "herdr-m4-s2-multi-pane-tests"
                  (recorder transport channel kind payload))
(declare-function herdr-m4-s2-app--cleanup-buffers
                  "herdr-m4-s2-multi-pane-tests" ())
(declare-function herdr-m4-s2-recorder-fail
                  "herdr-m4-s2-multi-pane-tests" (record))
(declare-function herdr-m4-s2-recorder-credits
                  "herdr-m4-s2-multi-pane-tests" (record))
(declare-function herdr-m4-s2-recorder-resizes
                  "herdr-m4-s2-multi-pane-tests" (record))
(declare-function herdr-m4-s2-recorder-attach-calls
                  "herdr-m4-s2-multi-pane-tests" (record))
(declare-function herdr-m4-s2-streams-operations
                  "herdr-m4-s2-multi-pane-tests" (record))

(ert-deftest herdr-m4-s2-app-credit-is-per-pane-across-reattach ()
  "Credit is booked once per Pane and moves to the new channel on reattach."
  (unwind-protect
      (let* ((app (herdr-m4-s2-app--start 'm4-s2-credit 'm4-s2-l1))
             (recorder (herdr-m4-s2-app--recorder))
             (streams (herdr-m4-s2-streams--make)))
        (herdr-m4-s2-app--ready-app
         app '(("t1" 80 24) ("t2" 100 30)))
        (herdr-m4-s2-app--with-transport-stubs
         recorder
         (lambda ()
           (let* ((transport (herdr-app-transport app))
                  (attachment-1
                   (herdr-m4-s2-app--attach app "t1" streams))
                  (attachment-2
                   (herdr-m4-s2-app--attach
                    app "t2" streams :columns 100 :rows 30))
                  (bridge-1 (herdr-app-attachment-bridge attachment-1))
                  (bridge-2 (herdr-app-attachment-bridge attachment-2)))
             (herdr-m4-s2-app--frame
              recorder transport 7 'data "abcdef")
             (should (equal (herdr-m4-s2-recorder-credits recorder)
                            '((7 6))))
             (herdr-m4-s2-app--frame
              recorder transport 8 'data "xy")
             (should (equal (herdr-m4-s2-recorder-credits recorder)
                            '((7 6) (8 2))))
             (should (= 6 (herdr-terminal-bridge-credited-bytes bridge-1)))
             (should (= 2 (herdr-terminal-bridge-credited-bytes bridge-2)))
             ;; Losing one Bridge and reattaching it moves that Pane's
             ;; credit to the new channel without touching the neighbour.
             (herdr-m4-s2-app--frame
              recorder transport 7 'lost "channel-lost")
             (herdr-app--evaluate-reattach-candidates app)
             (should (eq (herdr-terminal-bridge-state bridge-1) 'attached))
             (should (= 9 (herdr-app-attachment-channel attachment-1)))
             (should (= 8 (herdr-app-attachment-channel attachment-2)))
             (herdr-m4-s2-app--frame
              recorder transport 9 'data "z")
             (should (equal (herdr-m4-s2-recorder-credits recorder)
                            '((7 6) (8 2) (9 1))))
             (should (= 7 (herdr-terminal-bridge-credited-bytes bridge-1)))
             (should (= 2 (herdr-terminal-bridge-credited-bytes bridge-2)))
             ;; Ended publishes no extra credit for either Pane.
             (herdr-m4-s2-app--frame
              recorder transport 8 'close "{\"reason\":\"killed\"}")
             (should (equal (herdr-m4-s2-recorder-credits recorder)
                            '((7 6) (8 2) (9 1))))
             (should (eq (herdr-terminal-bridge-state bridge-2) 'ended))
             (should (eq (herdr-terminal-bridge-state bridge-1) 'attached))
             (should
              (equal
               (cl-remove-if-not
                (lambda (operation) (eq (car operation) :feed))
                (herdr-m4-s2-streams-operations streams))
               '((:feed "t1" "abcdef")
                 (:feed "t2" "xy")
                 (:feed "t1" "z"))))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))
    (herdr-m4-s2-app--cleanup-buffers)))

(ert-deftest herdr-m4-s2-app-attach-failure-diagnostic-is-consistent ()
  "A failed attach keeps its error and loses only the affected Pane."
  (unwind-protect
      (let* ((app (herdr-m4-s2-app--start 'm4-s2-diag 'm4-s2-l1))
             (recorder (herdr-m4-s2-app--recorder))
             (streams (herdr-m4-s2-streams--make)))
        (herdr-m4-s2-app--ready-app
         app '(("t1" 80 24) ("t2" 100 30)))
        (herdr-m4-s2-app--with-transport-stubs
         recorder
         (lambda ()
           (let ((attachment-1
                  (herdr-m4-s2-app--attach app "t1" streams)))
             (setf (herdr-m4-s2-recorder-fail recorder) "t2")
             (should-error
              (herdr-m4-s2-app--attach
               app "t2" streams :columns 100 :rows 30)
              :type 'herdr-app-terminal-error)
             (let ((error (herdr-app-last-error app)))
               (should error)
               (should (string-match-p
                        "simulated attach failure"
                        (error-message-string error))))
             ;; Only the failed Pane is lost; the neighbour keeps its
             ;; channel and Engine.
             (let ((bridge-1 (herdr-app-attachment-bridge attachment-1))
                   (view-2 (herdr-terminal-host-view
                            (herdr-app-terminal-host app)
                            (herdr-app--terminal-identity app "t2"))))
               (should (eq (herdr-terminal-bridge-state bridge-1)
                           'attached))
               (should (= 7 (herdr-app-attachment-channel attachment-1)))
               (should (eq (plist-get view-2 :state) 'lost))
               (should (stringp (plist-get view-2 :reason)))
               (should (string-match-p
                        "simulated attach failure"
                        (plist-get view-2 :reason))))
             ;; A later retry attaches the failed Pane and leaves the
             ;; neighbour untouched.
             (setf (herdr-m4-s2-recorder-fail recorder) nil)
             (let* ((attachment-2
                     (herdr-m4-s2-app--attach
                      app "t2" streams :columns 100 :rows 30))
                    (bridge-2 (herdr-app-attachment-bridge attachment-2)))
               (should (eq (herdr-terminal-bridge-state bridge-2)
                           'attached))
               (should (= 9 (herdr-app-attachment-channel attachment-2)))
               (should (eq (herdr-terminal-bridge-state
                            (herdr-app-attachment-bridge attachment-1))
                           'attached))
               (should (= 7 (herdr-app-attachment-channel attachment-1)))
               (should (= 1
                          (length
                           (cl-remove-if-not
                            (lambda (call)
                              (equal (car call) "t1"))
                            (herdr-m4-s2-recorder-attach-calls
                             recorder))))))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))
    (herdr-m4-s2-app--cleanup-buffers)))

(ert-deftest herdr-m4-s2-app-lost-and-ended-keep-diagnostics-clean ()
  "Lost retry and ended don't overwrite the lifecycle reason with stale noise."
  (unwind-protect
      (let* ((app (herdr-m4-s2-app--start 'm4-s2-diag 'm4-s2-l1))
             (recorder (herdr-m4-s2-app--recorder))
             (streams (herdr-m4-s2-streams--make)))
        (herdr-m4-s2-app--ready-app
         app '(("t1" 80 24) ("t2" 100 30)))
        (herdr-m4-s2-app--with-transport-stubs
         recorder
         (lambda ()
           (let* ((transport (herdr-app-transport app))
                  (attachment-1
                   (herdr-m4-s2-app--attach app "t1" streams))
                  (attachment-2
                   (herdr-m4-s2-app--attach
                    app "t2" streams :columns 100 :rows 30))
                  (bridge-1 (herdr-app-attachment-bridge attachment-1))
                  (bridge-2 (herdr-app-attachment-bridge attachment-2)))
             (setf (herdr-app-last-error app) nil)
             ;; A normal lost observation is not a binding diagnostic.
             (herdr-m4-s2-app--frame
              recorder transport 7 'lost "channel-lost")
             (should (eq (herdr-terminal-bridge-state bridge-1) 'lost))
             (should-not (herdr-app-last-error app))
             (herdr-app--evaluate-reattach-candidates app)
             (should (eq (herdr-terminal-bridge-state bridge-1)
                         'attached))
             (should-not (herdr-app-last-error app))
             ;; A normal ended observation is not a binding diagnostic.
             (herdr-m4-s2-app--frame
              recorder transport 8 'close "{\"reason\":\"killed\"}")
             (should (eq (herdr-terminal-bridge-state bridge-2) 'ended))
             (should (eq (herdr-terminal-bridge-state bridge-1)
                         'attached))
             (should-not (herdr-app-last-error app))
             (should (= 9 (herdr-app-attachment-channel attachment-1)))
             (should-not (herdr-app-attachment-channel attachment-2))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))
    (herdr-m4-s2-app--cleanup-buffers)))

(ert-deftest herdr-m4-s2-app-resize-engine-size-matches-request ()
  "Window and Layout resizes agree with Engine applied size per Pane."
  (unwind-protect
      (let* ((app (herdr-m4-s2-app--start 'm4-s2-resize 'm4-s2-l1))
             (recorder (herdr-m4-s2-app--recorder))
             (streams (herdr-m4-s2-streams--make))
             (resizes nil))
        (herdr-m4-s2-app--ready-app
         app '(("t1" 80 24) ("t2" 100 30)))
        (herdr-m4-s2-app--with-transport-stubs
         recorder
         (lambda ()
           (let* ((transport (herdr-app-transport app))
                  (attachment-1
                   (herdr-m4-s2-app--attach app "t1" streams))
                  (attachment-2
                   (herdr-m4-s2-app--attach
                    app "t2" streams :columns 100 :rows 30))
                  (bridge-1 (herdr-app-attachment-bridge attachment-1))
                  (bridge-2 (herdr-app-attachment-bridge attachment-2))
                  (engine-1 (herdr-terminal-bridge-engine bridge-1))
                  (engine-2 (herdr-terminal-bridge-engine bridge-2)))
             ;; Window-requested size: only the resize port runs.
             (cl-letf (((symbol-function 'herdr-transport-send-resize)
                        (lambda (_transport channel columns rows)
                          (push (list channel columns rows) resizes)
                          nil)))
               (should (equal
                        (herdr-terminal-engine-request-resize
                         engine-1 96 26)
                        '(96 . 26)))
               (should-not
                (herdr-terminal-engine-request-resize engine-1 96 26))
               (should (equal (nreverse resizes)
                              '((7 96 26))))
               (should (equal (list (herdr-terminal-engine-columns engine-1)
                                    (herdr-terminal-engine-rows engine-1))
                              '(80 24)))
               ;; Core applies the size on its resize frame.
               (herdr-m4-s2-app--frame
                recorder transport 7 'resize "`\0\32\0")
               (should (equal (list (herdr-terminal-engine-columns engine-1)
                                    (herdr-terminal-engine-rows engine-1))
                              '(96 26)))
               (should (equal (nreverse resizes)
                              '((7 96 26))))
               ;; The applied request is now suppressed.
               (should-not
                (herdr-terminal-engine-request-resize engine-1 96 26))
               (should (equal (nreverse resizes)
                              '((7 96 26)))))
             ;; Layout-authoritative resize reaches Engine and port once.
             (herdr-app-resize-terminal app "t1" 100 30)
             (should (equal (list (herdr-terminal-engine-columns engine-1)
                                  (herdr-terminal-engine-rows engine-1))
                            '(100 30)))
             (should (member '(7 100 30)
                             (herdr-m4-s2-recorder-resizes recorder)))
             ;; The neighbour Pane keeps its own size and channel.
             (herdr-app-resize-terminal app "t2" 110 32)
             (should (equal (list (herdr-terminal-engine-columns engine-2)
                                  (herdr-terminal-engine-rows engine-2))
                            '(110 32)))
             (should (equal (list (herdr-terminal-engine-columns engine-1)
                                  (herdr-terminal-engine-rows engine-1))
                            '(100 30)))
             (should (member '(8 110 32)
                             (herdr-m4-s2-recorder-resizes recorder)))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))
    (herdr-m4-s2-app--cleanup-buffers)))

(provide 'herdr-m4-s2-app-resize-credit-tests)

;;; herdr-m4-s2-resize-credit-tests.el ends here
