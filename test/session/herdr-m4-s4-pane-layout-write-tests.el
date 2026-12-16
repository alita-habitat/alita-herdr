;;; herdr-m4-s4-pane-layout-write-tests.el --- M4-S4 document write seam -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 4 coverage at the composition root seam: a measured Pane layout is
;; submitted as exactly one CAS write, unchanged geometry writes nothing, a
;; Pane transaction defers the background write, and a CAS conflict is retried
;; once against the freshly read document before the document wins.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-app)

(defun herdr-m4-s4-write--block (id address weight)
  "Return a Terminal Pane ID at ADDRESS with WEIGHT."
  (list (cons "id" id)
        (cons "type" "block")
        (cons "content" (list (cons "terminal" address)))
        (cons "size" (list (cons "weight" weight)))))

(defun herdr-m4-s4-write--document (weights)
  "Return a raw one-Space/one-Tab document using WEIGHTS."
  (let* ((root
          (list (cons "id" "root")
                (cons "type" "row")
                (cons "children"
                      (vector
                       (herdr-m4-s4-write--block
                        "pane-a" "terminal-a" (nth 0 weights))
                       (herdr-m4-s4-write--block
                        "pane-b" "terminal-b" (nth 1 weights))))))
         (tab
          (list (cons "id" "tab-a")
                (cons "name" "main")
                (cons "root" root)))
         (space
          (list (cons "id" "space-a")
                (cons "name" "Space A")
                (cons "folder" "/tmp")
                (cons "tabs" (vector tab)))))
    (list (cons "custom-document" "preserved")
          (cons "spaces" (vector space)))))

(defun herdr-m4-s4-write--geometry (left-width right-width)
  "Return a row geometry with LEFT-WIDTH and RIGHT-WIDTH."
  (list :type 'row
        :width (+ left-width right-width)
        :height 40
        :children
        (list (list :pane-id "pane-a" :width left-width :height 40)
              (list :pane-id "pane-b" :width right-width :height 40))))

(defun herdr-m4-s4-write--target (weights left-width right-width)
  "Return a Pane layout write target using WEIGHTS and measured widths."
  (list :frame 'frame-a
        :geometry (herdr-m4-s4-write--geometry left-width right-width)
        :pane-key '(:machine-id "machine"
                    :space-id "space-a"
                    :tab-id "tab-a"
                    :pane-id "pane-a")
        :machine-id "machine"
        :space-id "space-a"
        :tab-id "tab-a"
        :machine nil
        :document-name herdr-session-document-name
        :raw (herdr-m4-s4-write--document weights)
        :version 5
        :session 'session-a))

(defun herdr-m4-s4-write--root (raw)
  "Return RAW's only Tab root."
  (let* ((space (car (append (cdr (assoc "spaces" raw)) nil)))
         (tab (car (append (cdr (assoc "tabs" space)) nil))))
    (cdr (assoc "root" tab))))

(defun herdr-m4-s4-write--weight (raw id)
  "Return RAW's node ID weight."
  (let ((node
         (herdr-session-pane-mutation--find-node
          (herdr-m4-s4-write--root raw) id)))
    (cdr (assoc "weight" (cdr (assoc "size" node))))))

(ert-deftest herdr-m4-s4-write-submits-one-integer-weight-cas-write ()
  "A measured 3:1 geometry becomes one CAS write with integer weights."
  (let ((app (herdr-app--make))
        (target (herdr-m4-s4-write--target '(1 1) 120 40))
        captured)
    (cl-letf (((symbol-function 'herdr-session-request-document-set)
               (lambda (_session machine name value version)
                 (setq captured
                       (list :machine machine :name name
                             :value value :version version))
                 'request-1)))
      (herdr-app--submit-pane-layout-value app target))
    (should captured)
    (should (eq 'session-a (plist-get target :session)))
    (should (equal herdr-session-document-name (plist-get captured :name)))
    (should (= 5 (plist-get captured :version)))
    (should (integerp (herdr-m4-s4-write--weight
                       (plist-get captured :value) "pane-a")))
    (should (= 3 (herdr-m4-s4-write--weight
                  (plist-get captured :value) "pane-a")))
    (should (= 1 (herdr-m4-s4-write--weight
                  (plist-get captured :value) "pane-b")))
    (should (equal "preserved"
                   (cdr (assoc "custom-document"
                               (plist-get captured :value)))))
    ;; The pending write is tracked for exactly one conflict retry.
    (should (equal "machine"
                   (plist-get (herdr-app-pane-layout-write app)
                              :machine-id)))
    (should (= 5 (plist-get (herdr-app-pane-layout-write app) :version)))
    (should (eq 'awaiting-write
                (plist-get (herdr-app-pane-layout-write app) :phase)))))

(ert-deftest herdr-m4-s4-write-unchanged-geometry-writes-nothing ()
  "An unchanged measured ratio produces no CAS request and no pending write."
  (let ((app (herdr-app--make))
        (target (herdr-m4-s4-write--target '(3 1) 120 40))
        called)
    (cl-letf (((symbol-function 'herdr-session-request-document-set)
               (lambda (&rest _arguments) (setq called t) 'request-1)))
      (herdr-app--submit-pane-layout-value app target))
    (should-not called)
    (should-not (herdr-app-pane-layout-write app))))

(ert-deftest herdr-m4-s4-write-defers-while-pane-transaction-active ()
  "A background layout write never races an in-flight Pane transaction."
  (let ((app (herdr-app--make))
        (target (herdr-m4-s4-write--target '(1 1) 120 40))
        scheduled
        called)
    (setf (herdr-app-pane-transaction-active app)
          (list :kind 'split))
    (cl-letf (((symbol-function 'herdr-session-request-document-set)
               (lambda (&rest _arguments) (setq called t) 'request-1))
              ((symbol-function
                'herdr-layout-window-commands-schedule-layout-write)
               (lambda (frame) (setq scheduled frame))))
      (herdr-app--submit-pane-layout-value app target))
    (should-not called)
    (should-not (herdr-app-pane-layout-write app))
    (should (eq 'frame-a scheduled))))

(ert-deftest herdr-m4-s4-write-defers-while-an-earlier-write-is-pending ()
  "A change during an in-flight layout write is coalesced, not raced."
  (let ((app (herdr-app--make))
        (target (herdr-m4-s4-write--target '(1 1) 120 40))
        scheduled
        called)
    (setf (herdr-app-pane-layout-write app)
          (list :machine-id "machine"
                :machine nil
                :document-name herdr-session-document-name
                :version 5
                :frame 'frame-a
                :retried-p nil
                :phase 'awaiting-write))
    (cl-letf (((symbol-function 'herdr-session-request-document-set)
               (lambda (&rest _arguments) (setq called t) 'request-1))
              ((symbol-function
                'herdr-layout-window-commands-schedule-layout-write)
               (lambda (frame) (setq scheduled frame))))
      (herdr-app--submit-pane-layout-value app target))
    (should-not called)
    (should (eq 'frame-a scheduled))
    ;; The already pending write keeps its own generation.
    (should (= 5 (plist-get (herdr-app-pane-layout-write app) :version)))))

(ert-deftest herdr-m4-s4-write-conflict-retries-once-after-reload ()
  "One conflict waits for the reload; the reload retries against it once."
  (let* ((app (herdr-app--make))
         (frame (selected-frame))
         (pending (list :machine-id "machine"
                        :machine nil
                        :document-name herdr-session-document-name
                        :version 5
                        :frame frame
                        :retried-p nil
                        :phase 'awaiting-write))
         retried)
    (setf (herdr-app-pane-layout-write app) pending)
    (let ((herdr-app--instance app))
      ;; First conflict is expected: the Session force-reads the document.
      (herdr-app--observe-pane-layout-write
       app 'session-document-state
       (list :machine-id "machine" :name herdr-session-document-name
             :status 'conflict :version 5))
      (should (eq 'awaiting-loaded
                  (plist-get (herdr-app-pane-layout-write app) :phase)))
      ;; The duplicate conflict publication for the same write is ignored.
      (herdr-app--observe-pane-layout-write
       app 'session-document-state
       (list :machine-id "machine" :name herdr-session-document-name
             :status 'conflict :version 5))
      (should (herdr-app-pane-layout-write app))
      ;; The loaded document is recomputed and written exactly once.
      (cl-letf (((symbol-function 'herdr-app--sync-pane-layout)
                 (lambda (current-app frame)
                   (setq retried (list current-app frame)))))
        (herdr-app--observe-pane-layout-write
         app 'session-document-loaded
         (list :machine-id "machine" :name herdr-session-document-name
               :status 'ready :version 6)))
      (should (equal (list app frame) retried)))
    ;; A conflict after the retry keeps the document authoritative.
    (setf (herdr-app-pane-layout-write app)
          (list :machine-id "machine"
                :machine nil
                :document-name herdr-session-document-name
                :version 6
                :frame frame
                :retried-p t
                :phase 'awaiting-write))
    (herdr-app--observe-pane-layout-write
     app 'session-document-state
     (list :machine-id "machine" :name herdr-session-document-name
           :status 'conflict :version 6))
    (should-not (herdr-app-pane-layout-write app))))

(ert-deftest herdr-m4-s4-write-ready-newer-version-clears-pending ()
  "A successful CAS notification clears the pending background write."
  (let ((app (herdr-app--make)))
    (setf (herdr-app-pane-layout-write app)
          (list :machine-id "machine"
                :machine nil
                :document-name herdr-session-document-name
                :version 5
                :frame 'frame-a
                :retried-p nil
                :phase 'awaiting-write))
    ;; An unrelated older version does not clear the pending write.
    (herdr-app--observe-pane-layout-write
     app 'session-document-state
     (list :machine-id "machine" :name herdr-session-document-name
           :status 'ready :version 5))
    (should (herdr-app-pane-layout-write app))
    (herdr-app--observe-pane-layout-write
     app 'session-document-state
     (list :machine-id "machine" :name herdr-session-document-name
           :status 'ready :version 6))
    (should-not (herdr-app-pane-layout-write app))))

(provide 'herdr-m4-s4-pane-layout-write-tests)
;;; herdr-m4-s4-pane-layout-write-tests.el ends here
