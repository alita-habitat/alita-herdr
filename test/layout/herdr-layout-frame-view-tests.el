;;; herdr-layout-frame-view-tests.el --- M3-A frame-view and tab tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Batch-safe M3-A coverage: the pure frame-view data model, Space key
;; scoping, tab classification, the scratch policy for ordinary tabs, and
;; the Space create/close reducer transactions on the single batch frame.
;; Multi-frame behavior (single active frame, frame deletion, frame-view
;; isolation, tab switching) runs in the interactive TTY suite.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)
(require 'herdr-test-helper)

(declare-function herdr-test-layout--commit
                  "herdr-layout-tests" (layout event))
(declare-function herdr-test-layout--notification
                  "herdr-layout-tests"
                  (event-id notification-type data &optional context))
(declare-function herdr-test-layout--projection
                  "herdr-layout-tests"
                  (seq terminals &optional generation epoch state))

(defun herdr-test-frame-view--model-space
    (&optional space-id name folder)
  "Return a normalized Space model for tests."
  (list :id (or space-id "s1")
        :name (or name "Alpha")
        :folder (or folder "/tmp/alpha")
        :tabs
        (list
         (list :id "t1"
               :name "main"
               :root
               (list :id "t1"
                     :type 'row
                     :children
                     (list
                      (list :id "p1"
                            :type 'block
                            :content
                            (list :type 'terminal
                                  :terminal "t-real"))))))))

(defun herdr-test-frame-view--document
    (version spaces)
  "Return a ready document notification DATA at VERSION with SPACES."
  (list :machine nil
        :machine-id "core-test"
        :name "herdr-app"
        :status 'ready
        :version version
        :dirty nil
        :loading nil
        :error nil
        :seq version
        :shared-model
        (list :schema 'herdr-app-document
              :raw-value '(("spaces" . []))
              :spaces (copy-tree spaces t)
              :unknown nil)))

(defun herdr-test-frame-view--loaded
    (layout event-id version spaces &optional seq)
  "Submit a document-loaded notification for LAYOUT."
  (herdr-test-layout--commit
   layout
   (herdr-test-layout--notification
    event-id 'session-document-loaded
    (plist-put
     (herdr-test-frame-view--document version spaces)
     :seq (or seq version))
    '(:connection-generation 1 :subscription-epoch 1))))

(defun herdr-test-frame-view--intent (event-id payload)
  "Return a `layout/space-intent' event with PAYLOAD."
  (list :event-id event-id
        :type 'layout/space-intent
        :source 'app
        :session-id 's1
        :payload payload
        :context nil))

(defun herdr-test-frame-view--activate (layout frame)
  "Activate LAYOUT on FRAME and enable tab-bar, for batch tests."
  (set-frame-parameter frame 'tabs nil)
  (tab-bar-mode 1)
  (herdr-layout-activate-frame layout frame))

(defun herdr-test-frame-view--cleanup (_layout frame)
  "Release the layout, FRAME and tab-bar state."
  (when (and frame (frame-live-p frame))
    (herdr-layout-deactivate-frame frame)
    (set-frame-parameter frame 'tabs nil))
  (ignore-errors (tab-bar-mode -1))
  (setq alita-herdr-layout-mode nil))

;;; Pure data model

(ert-deftest herdr-test-frame-view-slots-and-defaults ()
  "The frame-view carries every M3-A slot with safe defaults."
  (let ((view (herdr-layout--frame-view-create 'fake-frame)))
    (should (eq 'fake-frame (herdr-layout-frame-view-frame view)))
    (should-not (herdr-layout-frame-view-active-space view))
    (should-not (herdr-layout-frame-view-current-tab-key view))
    (should-not (herdr-layout-frame-view-side-window view))
    (should-not (herdr-layout-frame-view-pane-host-root view))
    (should-not (herdr-layout-frame-view-focused-pane view))
    (should-not (herdr-layout-frame-view-zoomed-pane view))
    (should (hash-table-p
             (herdr-layout-frame-view-space-tabs view)))
    (should (listp (herdr-layout-frame-view-tree view)))
    (should (plist-get (herdr-layout-frame-view-tree view) :mode))
    (should-not
     (herdr-layout-frame-view-recent-spaces view))
    (should-not
     (herdr-layout-frame-view-pending-space-create view))
    (should-not
     (herdr-layout-frame-view-pending-space-close view))))

(ert-deftest herdr-test-frame-view-copy-isolation ()
  "Copies never share hashes, plists or pending markers."
  (let* ((view (herdr-layout--frame-view-create 'fake))
         (space-key (herdr-layout-space-key "core-1" "s1"))
         (tab-key (herdr-layout-tab-key "core-1" "s1" "t1")))
    (herdr-layout--frame-view-space-tab-put
     view space-key tab-key)
    (setf (herdr-layout-frame-view-pending-space-create view)
          (list :machine-id "core-1" :space-id "s1"
                :terminal-address "t-real"))
    (herdr-layout--frame-view-recent-insert
     view "Alpha" "/tmp/alpha")
    (let ((copy (herdr-layout--frame-view-make-copy view)))
      (should (equal
               tab-key
               (herdr-layout-frame-view-active-tab-key
                copy space-key)))
      ;; Mutating the copy must not touch the source.
      (herdr-layout--frame-view-space-tab-remove copy space-key)
      (setf (herdr-layout-frame-view-pending-space-create copy)
            nil
            (herdr-layout-frame-view-recent-spaces copy)
            (list (list :name "CopyOnly" :folder "/tmp/x")))
      (should (herdr-layout-frame-view-active-tab-key
               view space-key))
      (should (herdr-layout-frame-view-pending-space-create
               view))
      (should (equal "Alpha"
                     (plist-get
                      (car (herdr-layout-frame-view-recent-spaces
                            view))
                      :name))))))

(ert-deftest herdr-test-space-keys-carry-machine-scope ()
  "Space keys never use a bare space-id and validate nesting."
  (should-error (herdr-layout-space-key nil "s1")
                :type 'herdr-layout-error)
  (should-error (herdr-layout-space-key "" "s1")
                :type 'herdr-layout-error)
  (should-error (herdr-layout-space-key "core-1" "")
                :type 'herdr-layout-error)
  (let ((space-key (herdr-layout-space-key "core-1" "s1"))
        (tab-key (herdr-layout-tab-key "core-1" "s1" "t1"))
        (pane-key
         (herdr-layout-pane-key "core-1" "s1" "t1" "p1")))
    (should (equal '(:machine-id "core-1" :space-id "s1")
                   space-key))
    (should (equal "core-1"
                   (herdr-layout-key-machine-id space-key)))
    (should (herdr-layout-space-key-p space-key))
    (should-not (herdr-layout-space-key-p tab-key))
    (should (herdr-layout-tab-key-p tab-key))
    (should-not (herdr-layout-tab-key-p pane-key))
    (should (herdr-layout-pane-key-p pane-key))
    (should-not (herdr-layout-space-key-p '(:space-id "s1")))
    (should-not (herdr-layout-space-key-p nil))
    (should-not (herdr-layout-space-key-p
                 '(:machine-id "core-1")))))

(ert-deftest herdr-test-recent-spaces-truncate-at-twenty ()
  "Recent Spaces keep at most 20 entries, newest first, deduplicated."
  (let ((view (herdr-layout--frame-view-create 'fake)))
    (dotimes (i 25)
      (herdr-layout--frame-view-recent-insert
       view (format "space-%d" i) (format "/tmp/%d" i)))
    (let ((recent (herdr-layout-frame-view-recent-spaces view)))
      (should (= 20 (length recent)))
      (should (equal "space-24"
                     (plist-get (car recent) :name)))
      (should (equal "space-5"
                     (plist-get (car (last recent)) :name)))))
  (let ((view (herdr-layout--frame-view-create 'fake)))
    (dotimes (i 3)
      (herdr-layout--frame-view-recent-insert
       view (format "space-%d" i) (format "/tmp/%d" i)))
    (herdr-layout--frame-view-recent-insert
     view "space-1" "/tmp/1-moved")
    (should (= 3
               (length
                (herdr-layout-frame-view-recent-spaces view))))
    (should (equal "space-1"
                   (plist-get
                    (car (herdr-layout-frame-view-recent-spaces
                          view))
                    :name)))))

;;; Tab classification and ordinary-tab policy

(ert-deftest herdr-test-tab-marking-classification ()
  "Space tabs carry the scoped marker; ordinary tabs never do."
  (let ((space-key (herdr-layout-space-key "core-1" "s1"))
        (ordinary '((name . "plain")))
        (space-tab (list 'current-tab
                         (cons 'name "Alpha"))))
    (should-not (herdr-layout-tab-space-key ordinary))
    (should-not (herdr-layout-tab-space-p ordinary))
    (herdr-layout-tab-set-space-key space-tab space-key)
    (should (herdr-layout-tab-space-p space-tab))
    (should (equal space-key
                   (herdr-layout-tab-space-key space-tab)))
    (should (equal "Alpha"
                   (herdr-layout-tab-name space-tab)))
    (herdr-layout-tab-clear-space-key space-tab)
    (should-not (herdr-layout-tab-space-p space-tab))
    (should-error (herdr-layout-tab-set-space-key
                   space-tab '(:space-id "s1"))
                  :type 'herdr-layout-error)))

(ert-deftest herdr-test-tab-bar-new-tab-ordinary-scratch ()
  "Default tab creation in a Layout frame is ordinary and shows scratch."
  (let ((layout (herdr-layout-create 'layout-scratch))
        (frame (selected-frame)))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (should (= 1 (length
                        (herdr-layout-frame-views layout))))
          (switch-to-buffer "*Messages*")
          (tab-bar-new-tab)
          (let ((tab (herdr-layout--current-tab frame)))
            (should-not (herdr-layout-tab-space-p tab))
            (should (equal "*scratch*" (buffer-name))))
          ;; Two ordinary tabs coexist with the Space tab policy.
          (tab-bar-new-tab)
          (should (= 3 (length (tab-bar-tabs frame))))
          (should-not
           (cl-find-if #'herdr-layout-tab-space-p
                       (tab-bar-tabs frame)))
          ;; Ordinary tabs keep native close behavior.
          (tab-bar-close-tab 3)
          (should (= 2 (length (tab-bar-tabs frame)))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-prevent-close-routes-only-space-tabs ()
  "Only Space tabs are prevented and routed; ordinary tabs close natively."
  (let ((layout (herdr-layout-create 'layout-prevent))
        (frame (selected-frame))
        captured)
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-event-port
           layout
           (lambda (type payload _context)
             (setq captured (list type payload))))
          (tab-bar-new-tab)
          (let ((ordinary (herdr-layout--current-tab frame)))
            (should-not
             (herdr-layout--tab-prevent-close ordinary)))
          (tab-bar-new-tab)
          (let* ((space-key
                  (herdr-layout-space-key "core-test" "s1"))
                 (space-tab (herdr-layout--current-tab frame)))
            (herdr-layout-tab-set-space-key space-tab space-key)
            (should
             (herdr-layout--tab-prevent-close space-tab))
            (should (eq 'layout/space-close-request
                        (car captured)))
            (should (equal
                     space-key
                     (plist-get (cadr captured) :space-key)))))
      (herdr-layout-set-event-port layout nil)
      (herdr-test-frame-view--cleanup layout frame))))

;;; Space create transaction

(ert-deftest herdr-test-space-create-intent-completes ()
  "A confirmed document creates the marked Space tab and selection."
  (let ((layout (herdr-layout-create 'layout-create))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1")))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (tab-bar-new-tab) ; an ordinary tab beside the future Space tab
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (should
           (herdr-layout-space-create-pending-p layout frame))
          ;; No tab exists before the document confirms the Space.
          (should-not
           (herdr-layout--tab-by-space-key space-key frame))
          (herdr-test-frame-view--loaded
           layout 2 4
           (list (herdr-test-frame-view--model-space)))
          (should-not
           (herdr-layout-space-create-pending-p layout frame))
          (let ((tab (herdr-layout--tab-by-space-key
                      space-key frame)))
            (should tab)
            (should (equal "Alpha"
                           (herdr-layout-tab-name tab)))))
          (should (equal space-key
                         (herdr-layout-active-space
                          layout frame)))
          (should (equal
                   space-key
                   (herdr-layout-tab-space-key
                    (herdr-layout--current-tab frame))))
          (let ((view (herdr-layout-frame-view layout frame)))
            (should (equal
                     '(:machine-id "core-test"
                       :space-id "s1"
                       :tab-id "t1")
                     (herdr-layout-frame-view-active-tab-key
                      view space-key))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-create-conflict-fails-atomically ()
  "A conflict state keeps pending; loaded without target then fails."
  (let ((layout (herdr-layout-create 'layout-create-fail))
        (frame (selected-frame))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-layout--commit
           layout
           (herdr-test-layout--notification
            2 'session-document-state
            (list :machine nil
                  :machine-id "core-test"
                  :name "herdr-app"
                  :status 'conflict
                  :version 3
                  :dirty t
                  :loading nil
                  :error nil
                  :seq 2
                  :references nil)
            '(:connection-generation 1
              :subscription-epoch 1)))
          ;; State-only conflict must not decide create.
          (should
           (herdr-layout-space-create-pending-p layout frame))
          (should-not transactions)
          ;; The fresh loaded model without the target decides failure.
          (herdr-test-frame-view--loaded layout 3 4 nil)
          (should-not
           (herdr-layout-space-create-pending-p layout frame))
          (should-not
           (herdr-layout--tab-by-space-key
            (herdr-layout-space-key "core-test" "s1")
            frame))
          (should (= 1 (length transactions)))
          (should (eq 'create-failed
                      (caar transactions)))
          (should (equal
                   "t-real"
                   (plist-get (cadr (car transactions))
                              :terminal-address))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-create-version-advance-without-space-fails ()
  "A version advance without the Space means the CAS lost; no tab appears."
  (let ((layout (herdr-layout-create 'layout-create-stale))
        (frame (selected-frame))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-frame-view--loaded layout 2 4 nil)
          (should-not
           (herdr-layout-space-create-pending-p layout frame))
          (should (eq 'create-failed (caar transactions))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-cancel-kills-started-terminal ()
  "Cancelling a create intent clears pending and kills the terminal."
  (let ((layout (herdr-layout-create 'layout-create-cancel))
        (frame (selected-frame))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            2
            (list :operation 'cancel
                  :frame frame
                  :machine-id "core-test"
                  :space-id "s1"
                  :terminal-address "t-real")))
          (should-not
           (herdr-layout-space-create-pending-p layout frame))
          (should (eq 'create-failed (caar transactions)))
          (should-not
           (herdr-layout--tab-by-space-key
            (herdr-layout-space-key "core-test" "s1")
            frame)))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-create-ready-state-keeps-pending ()
  "A ready state with the old model keeps pending and never kills."
  (let ((layout (herdr-layout-create 'layout-create-state-ready))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1"))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          ;; Pre-write document: version 3 with an empty old model.
          (herdr-test-frame-view--loaded layout 9 3 nil)
          ;; Ready state at version 4 still carries the old model.
          (herdr-test-layout--commit
           layout
           (herdr-test-layout--notification
            2 'session-document-state
            (list :machine nil
                  :machine-id "core-test"
                  :name "herdr-app"
                  :status 'ready
                  :version 4
                  :dirty nil
                  :loading nil
                  :error nil
                  :seq 4
                  :references nil)
            '(:connection-generation 1
              :subscription-epoch 1)))
          (let ((pending
                 (herdr-layout-frame-view-pending-space-create
                  (herdr-layout-frame-view layout frame))))
            (should pending)
            (should (= 4 (plist-get pending :after-version)))
            (should-not (plist-get pending :recovery-in-flight)))
          (should-not transactions)
          (should-not
           (herdr-layout--tab-by-space-key space-key frame))
          ;; The freshly loaded model contains the complete target.
          (herdr-test-frame-view--loaded
           layout 3 4
           (list (herdr-test-frame-view--model-space)))
          (should-not
           (herdr-layout-frame-view-pending-space-create
            (herdr-layout-frame-view layout frame)))
          (should (herdr-layout--tab-by-space-key
                   space-key frame))
          (should-not transactions)
          (should (equal space-key
                         (herdr-layout-active-space
                          layout frame))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-create-same-version-state-keeps-created-tab ()
  "Same-version document states never orphan a newly created Space tab."
  (let ((layout
         (herdr-layout-create 'layout-create-same-version-state))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1")))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :document-name "herdr-app"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-frame-view--loaded
           layout 2 4
           (list (herdr-test-frame-view--model-space)))
          (should (herdr-layout--tab-by-space-key space-key frame))
          (should (equal space-key
                         (herdr-layout-active-space
                          layout frame)))
          (let* ((result
                  (herdr-layout-submit-event
                   layout
                   (herdr-test-layout--notification
                    3 'session-document-state
                    (list :machine nil
                          :machine-id "core-test"
                          :name "herdr-app"
                          :status 'ready
                          :version 4
                          :dirty nil
                          :loading nil
                          :error nil
                          :seq 5
                          :references nil)
                    '(:connection-generation 1
                      :subscription-epoch 1))))
                 (sync-effect
                  (cl-find-if
                   (lambda (effect)
                     (eq 'layout/sync-space-tabs
                         (plist-get effect :handler)))
                   (plist-get result :effects))))
            (should-not
             (and sync-effect
                  (plist-get
                   (plist-get sync-effect :payload)
                   :delete)))
            (herdr-layout--commit-result layout result)
            (should (herdr-layout--tab-by-space-key
                     space-key frame))
            (should (equal space-key
                           (herdr-layout-active-space
                            layout frame))))
          ;; An authoritative same-version refresh still contains the
          ;; target Space and must match by machine-id/space-id.
          (herdr-test-frame-view--loaded
           layout 4 4
           (list (herdr-test-frame-view--model-space))
           6)
          (should (herdr-layout--tab-by-space-key space-key frame))
          (should (equal space-key
                         (herdr-layout-active-space
                          layout frame))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-authoritative-missing-space-deletes-tab ()
  "An authoritative loaded model missing the target deletes its tab."
  (let ((layout
         (herdr-layout-create 'layout-authoritative-missing))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1")))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :document-name "herdr-app"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-frame-view--loaded
           layout 2 4
           (list (herdr-test-frame-view--model-space)))
          (should (herdr-layout--tab-by-space-key space-key frame))
          (let* ((result
                  (herdr-layout-submit-event
                   layout
                   (herdr-test-layout--notification
                    3 'session-document-loaded
                    (plist-put
                     (herdr-test-frame-view--document 5 nil)
                     :seq 7)
                    '(:connection-generation 1
                      :subscription-epoch 1))))
                 (sync-effect
                  (cl-find-if
                   (lambda (effect)
                     (eq 'layout/sync-space-tabs
                         (plist-get effect :handler)))
                   (plist-get result :effects))))
            (should sync-effect)
            (should
             (equal
              (list space-key)
              (plist-get
               (plist-get sync-effect :payload)
               :delete)))
            (herdr-layout--commit-result layout result)
            (should-not
             (herdr-layout--tab-by-space-key space-key frame))
            (should-not
             (herdr-layout-active-space layout frame))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-create-unavailable-keeps-pending ()
  "Unavailable keeps pending; a later loaded model decides success."
  (let ((layout (herdr-layout-create 'layout-create-unavailable))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1"))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-layout--commit
           layout
           (herdr-test-layout--notification
            2 'session-document-state
            (list :machine nil
                  :machine-id "core-test"
                  :name "herdr-app"
                  :status 'unavailable
                  :version 3
                  :dirty nil
                  :loading nil
                  :error nil
                  :seq 4
                  :references nil)
            '(:connection-generation 1
              :subscription-epoch 1)))
          (should
           (herdr-layout-frame-view-pending-space-create
            (herdr-layout-frame-view layout frame)))
          (should-not transactions)
          (should-not
           (herdr-layout--tab-by-space-key space-key frame))
          (herdr-test-frame-view--loaded
           layout 3 4
           (list (herdr-test-frame-view--model-space)))
          (should-not
           (herdr-layout-frame-view-pending-space-create
            (herdr-layout-frame-view layout frame)))
          (should (herdr-layout--tab-by-space-key
                   space-key frame))
          (should-not transactions))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-create-same-version-missing-fails ()
  "Recovery loaded at the pre-write version without target fails."
  (let ((layout
         (herdr-layout-create 'layout-create-same-version))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1"))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-frame-view--loaded layout 9 3 nil)
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :document-name "herdr-app"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (should
           (herdr-layout-space-create-recovery-started
            layout frame "core-test" "s1"))
          ;; Recovery read returns the pre-write version with no target.
          (herdr-test-frame-view--loaded layout 2 3 nil 5)
          (should-not
           (herdr-layout-frame-view-pending-space-create
            (herdr-layout-frame-view layout frame)))
          (should (= 1 (length transactions)))
          (should (eq 'create-failed (caar transactions)))
          (should
           (equal "t-real"
                  (plist-get (cadr (car transactions))
                             :terminal-address)))
          (should-not
           (herdr-layout--tab-by-space-key space-key frame)))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-create-same-version-state-then-loaded-fails ()
  "Real order state(ready same version) then loaded(missing) converges."
  (let ((layout
         (herdr-layout-create 'layout-create-state-then-loaded))
        (frame (selected-frame))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-frame-view--loaded layout 9 3 nil)
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :document-name "herdr-app"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (should
           (herdr-layout-space-create-recovery-started
            layout frame "core-test" "s1"))
          ;; Real doc.get order: ready state at the pre-write version.
          (herdr-test-layout--commit
           layout
           (herdr-test-layout--notification
            5 'session-document-state
            (list :machine nil
                  :machine-id "core-test"
                  :name "herdr-app"
                  :status 'ready
                  :version 3
                  :dirty nil
                  :loading nil
                  :error nil
                  :seq 5
                  :references nil)
            '(:connection-generation 1
              :subscription-epoch 1)))
          (let ((pending
                 (herdr-layout-frame-view-pending-space-create
                  (herdr-layout-frame-view layout frame))))
            (should pending)
            (should (plist-get pending :recovery-in-flight)))
          (should-not transactions)
          ;; The loaded model proves the write did not land.
          (herdr-test-frame-view--loaded layout 6 3 nil 6)
          (should-not
           (herdr-layout-frame-view-pending-space-create
            (herdr-layout-frame-view layout frame)))
          (should (= 1 (length transactions)))
          (should (eq 'create-failed (caar transactions)))
          (should
           (equal "t-real"
                  (plist-get (cadr (car transactions))
                             :terminal-address))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-create-uncertain-tick-state-loaded-fails ()
  "Unavailable, tick, ready state, then loaded(missing) converges."
  (let* ((app
          (herdr-app-start
           'app-space-uncertain 'layout-space-uncertain))
         (frame (selected-frame))
         (layout (herdr-app-layout app))
         killed)
    (unwind-protect
        (progn
          (herdr-test-frame-view--loaded layout 9 3 nil)
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :document-name "herdr-app"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          ;; The write result is uncertain while disconnected.
          (herdr-test-layout--commit
           layout
           (herdr-test-layout--notification
            2 'session-document-state
            (list :machine nil
                  :machine-id "core-test"
                  :name "herdr-app"
                  :status 'unavailable
                  :version 3
                  :dirty nil
                  :loading nil
                  :error nil
                  :seq 4
                  :references nil)
            '(:connection-generation 1
              :subscription-epoch 1)))
          (should
           (herdr-layout-frame-view-pending-space-create
            (herdr-layout-frame-view layout frame)))
          (should-not killed)
          ;; Expire pending and let the existing supervisor tick start
          ;; exactly one recovery read.
          (let* ((state
                  (herdr-layout--copy-state
                   (herdr-layout--state layout)))
                 (view
                  (herdr-layout--frame-view state frame)))
            (setf (herdr-layout-frame-view-pending-space-create view)
                  (plist-put
                   (copy-sequence
                    (herdr-layout-frame-view-pending-space-create
                     view))
                   :deadline 0)
                  (herdr-layout-state layout) state))
          (cl-letf
              (((symbol-function
                 'herdr-session-request-document-get)
                (lambda (&rest _arguments) t))
               ((symbol-function 'herdr-app--kill-terminal)
                (lambda (_transport address)
                  (setq killed address))))
            (herdr-app-lifecycle-tick app)
            (should
             (plist-get
              (herdr-layout-frame-view-pending-space-create
               (herdr-layout-frame-view layout frame))
              :recovery-in-flight))
            ;; Real doc.get order: ready state first, then loaded.
            (herdr-test-layout--commit
             layout
             (herdr-test-layout--notification
              5 'session-document-state
              (list :machine nil
                    :machine-id "core-test"
                    :name "herdr-app"
                    :status 'ready
                    :version 3
                    :dirty nil
                    :loading nil
                    :error nil
                    :seq 5
                    :references nil)
              '(:connection-generation 1
                :subscription-epoch 1)))
            (let ((pending
                   (herdr-layout-frame-view-pending-space-create
                    (herdr-layout-frame-view layout frame))))
              (should pending)
              (should (plist-get pending :recovery-in-flight)))
            (should-not killed)
            (herdr-test-frame-view--loaded layout 6 3 nil 6)
            (should-not
             (herdr-layout-frame-view-pending-space-create
              (herdr-layout-frame-view layout frame)))
            (should (equal "t-real" killed))))
      (herdr-app-stop))))

(ert-deftest herdr-test-space-create-unrelated-loaded-does-not-decide ()
  "A loaded for another machine/document leaves local create pending."
  (let ((layout
         (herdr-layout-create 'layout-create-unrelated))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1"))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-frame-view--loaded layout 9 3 nil)
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :document-name "herdr-app"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          ;; Local state-only advance keeps pending.
          (herdr-test-layout--commit
           layout
           (herdr-test-layout--notification
            2 'session-document-state
            (list :machine nil
                  :machine-id "core-test"
                  :name "herdr-app"
                  :status 'ready
                  :version 4
                  :dirty nil
                  :loading nil
                  :error nil
                  :seq 4
                  :references nil)
            '(:connection-generation 1
              :subscription-epoch 1)))
          (herdr-layout-space-create-recovery-started
           layout frame "core-test" "s1")
          ;; Another machine's loaded must not decide the local create.
          (herdr-test-layout--commit
           layout
           (herdr-test-layout--notification
            3 'session-document-loaded
            (list
             :machine "remote-a"
             :machine-id "core-remote"
             :name "herdr-app"
             :status 'ready
             :version 99
             :dirty nil
             :loading nil
             :error nil
             :seq 99
             :shared-model
             (list :schema 'herdr-app-document
                   :raw-value '(("spaces" . []))
                   :spaces nil
                   :unknown nil))
            '(:connection-generation 1
              :subscription-epoch 1)))
          (let ((pending
                 (herdr-layout-frame-view-pending-space-create
                  (herdr-layout-frame-view layout frame))))
            (should pending)
            (should (plist-get pending :recovery-in-flight))
            (should (= 4 (plist-get pending :after-version))))
          (should-not transactions)
          (should-not
           (herdr-layout--tab-by-space-key space-key frame)))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-acceptance-recovery-projection-does-not-decide-create ()
  "A recovery projection with the old model keeps pending and recovery."
  (let ((layout
         (herdr-layout-create 'layout-create-recovery-projection))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1"))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-frame-view--loaded layout 9 3 nil)
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :document-name "herdr-app"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (should
           (herdr-layout-space-create-recovery-started
            layout frame "core-test" "s1"))
          ;; A normal UI projection still carries the old model at v4.
          (let ((projection
                 (herdr-test-layout--projection
                  10 nil 1 1 'ready)))
            (setq projection
                  (plist-put
                   projection :documents
                   (list
                    (list :machine nil
                          :machine-id "core-test"
                          :name "herdr-app"
                          :status 'ready
                          :version 4
                          :dirty nil
                          :loading nil
                          :error nil
                          :shared-model
                          (list
                           :schema 'herdr-app-document
                           :raw-value '(("spaces" . []))
                           :spaces nil
                           :unknown nil)))))
            (herdr-test-layout--commit
             layout
             (herdr-test-layout--notification
              10 'session-projection projection)))
          (let ((pending
                 (herdr-layout-frame-view-pending-space-create
                  (herdr-layout-frame-view layout frame))))
            (should pending)
            (should (plist-get pending :recovery-in-flight)))
          (should-not transactions)
          (should-not
           (herdr-layout--tab-by-space-key space-key frame))
          ;; The target document's loaded still converges to success.
          (herdr-test-frame-view--loaded
           layout 20 4
           (list (herdr-test-frame-view--model-space))
           20)
          (should-not
           (herdr-layout-frame-view-pending-space-create
            (herdr-layout-frame-view layout frame)))
          (should (herdr-layout--tab-by-space-key
                   space-key frame))
          (should-not transactions)
          (should (equal space-key
                         (herdr-layout-active-space
                          layout frame))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-create-uncertain-write-recovery-decides ()
  "An uncertain disconnected write stays pending until recovery proves it."
  (let ((layout
         (herdr-layout-create 'layout-create-uncertain))
        (frame (selected-frame))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-frame-view--loaded layout 9 3 nil)
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :document-name "herdr-app"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          ;; The write result is uncertain while disconnected.
          (herdr-test-layout--commit
           layout
           (herdr-test-layout--notification
            2 'session-document-state
            (list :machine nil
                  :machine-id "core-test"
                  :name "herdr-app"
                  :status 'unavailable
                  :version 3
                  :dirty nil
                  :loading nil
                  :error nil
                  :seq 4
                  :references nil)
            '(:connection-generation 1
              :subscription-epoch 1)))
          (should
           (herdr-layout-frame-view-pending-space-create
            (herdr-layout-frame-view layout frame)))
          (should-not transactions)
          ;; Supervisor-started recovery read then proves absence.
          (should
           (herdr-layout-space-create-recovery-started
            layout frame "core-test" "s1"))
          (herdr-test-frame-view--loaded layout 3 3 nil 5)
          (should-not
           (herdr-layout-frame-view-pending-space-create
            (herdr-layout-frame-view layout frame)))
          (should (= 1 (length transactions)))
          (should (eq 'create-failed (caar transactions)))
          (should
           (equal "t-real"
                  (plist-get (cadr (car transactions))
                             :terminal-address))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-create-supervisor-recovers-once ()
  "One expired pending create starts one recovery read, not a repeat."
  (let* ((app (herdr-app-start
               'app-space-recovery 'layout-space-recovery))
         (frame (selected-frame))
         (layout (herdr-app-layout app))
         (calls 0))
    (unwind-protect
        (progn
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          ;; Expire the pending transaction.
          (let* ((state
                  (herdr-layout--copy-state
                   (herdr-layout--state layout)))
                 (view
                  (herdr-layout--frame-view state frame)))
            (setf (herdr-layout-frame-view-pending-space-create view)
                  (plist-put
                   (copy-sequence
                    (herdr-layout-frame-view-pending-space-create
                     view))
                   :deadline 0)
                  (herdr-layout-state layout) state))
          (cl-letf
              (((symbol-function
                 'herdr-session-request-document-get)
                (lambda (&rest _arguments)
                  (setq calls (1+ calls))
                  t)))
            (herdr-app-lifecycle-tick app)
            (should (= calls 1))
            (should
             (plist-get
              (herdr-layout-frame-view-pending-space-create
               (herdr-layout-frame-view layout frame))
              :recovery-in-flight))
            (herdr-app-lifecycle-tick app)
            (should (= calls 1))))
      (herdr-app-stop))))

(ert-deftest herdr-test-space-create-supervisor-skips-after-loaded ()
  "A loaded model clearing pending means no recovery read is issued."
  (let* ((app (herdr-app-start
               'app-space-loaded 'layout-space-loaded))
         (frame (selected-frame))
         (layout (herdr-app-layout app))
         (calls 0))
    (unwind-protect
        (progn
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-frame-view--loaded
           layout 2 4
           (list (herdr-test-frame-view--model-space)))
          (should-not
           (herdr-layout-frame-view-pending-space-create
            (herdr-layout-frame-view layout frame)))
          (cl-letf
              (((symbol-function
                 'herdr-session-request-document-get)
                (lambda (&rest _arguments)
                  (setq calls (1+ calls))
                  t)))
            (herdr-app-lifecycle-tick app)
            (should (= calls 0))))
      (herdr-app-stop))))

(ert-deftest herdr-test-space-new-prewrite-disconnect-kills-terminal ()
  "A failure before the document write rolls back the started terminal."
  (let ((app (herdr-app-start
              'app-space-prewrite 'layout-space-prewrite))
        (frame (selected-frame))
        killed)
    (unwind-protect
        (progn
          (let ((session (herdr-app-session app))
                (slot
                 (herdr-session-document
                  (herdr-app-session app) nil "herdr-app")))
            (herdr-session-set-core session "core-test" "core")
            (setf (herdr-session-app-document-version slot) 3
                  (herdr-session-app-document-status slot) 'ready
                  (herdr-session-app-document-raw-value slot)
                  '(("spaces" . []))
                  (herdr-session-app-document-raw-value-present-p
                   slot)
                  t))
          (cl-letf
              (((symbol-function 'herdr-transport-call)
                (lambda (_transport method &rest _arguments)
                  (should (equal method "terminal.run"))
                  '(("address" . "t-pre"))))
               ((symbol-function
                 'herdr-session-request-document-set)
                (lambda (&rest _arguments)
                  (signal 'herdr-app-connection-error
                          '("disconnected before doc.set"))))
               ((symbol-function 'herdr-app--kill-terminal)
                (lambda (_transport address)
                  (setq killed address))))
            (should-error
             (herdr-app--command-effect-space-new
              app '(:name "Alpha" :folder "/tmp/alpha"))
             :type 'herdr-app-connection-error)
            (should (equal "t-pre" killed))
            (should-not
             (herdr-layout-space-create-pending-p
              (herdr-app-layout app) frame))))
      (ignore-errors (herdr-app-stop)))))

;;; Space close transaction

(ert-deftest herdr-test-space-close-completes-atomically ()
  "Confirmed close removes the tab only after the document confirms it."
  (let ((layout (herdr-layout-create 'layout-close))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1"))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-frame-view--loaded
           layout 2 4
           (list (herdr-test-frame-view--model-space)))
          (should (herdr-layout--tab-by-space-key
                   space-key frame))
          ;; Close intent: pending + close-commit transaction effect.
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            3
            (list :operation 'close
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :version 4
                  :terminal-addresses '("t-real"))))
          (should (herdr-layout-space-close-pending-p
                   layout frame))
          (should (eq 'close-commit (caar transactions)))
          ;; The tab survives until the document confirms removal.
          (should (herdr-layout--tab-by-space-key
                   space-key frame))
          (herdr-test-frame-view--loaded layout 4 5 nil)
          (should-not
           (herdr-layout-space-close-pending-p layout frame))
          (should-not (herdr-layout--tab-by-space-key
                       space-key frame))
          (should (eq 'space-closed
                      (car (car transactions))))
          (should (equal
                   '("t-real")
                   (plist-get
                    (cadr (car transactions))
                    :terminal-addresses)))
          (let ((view (herdr-layout-frame-view layout frame)))
            (should (equal "Alpha"
                           (plist-get
                            (car
                             (herdr-layout-frame-view-recent-spaces
                              view))
                            :name)))
            (should-not
             (herdr-layout-frame-view-active-tab-key
              view space-key))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-space-close-failure-keeps-tab ()
  "A failed close transaction keeps the Space tab fully intact."
  (let ((layout (herdr-layout-create 'layout-close-fail))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1"))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-frame-view--loaded
           layout 2 4
           (list (herdr-test-frame-view--model-space)))
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            3
            (list :operation 'close
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :version 4
                  :terminal-addresses '("t-real"))))
          (herdr-test-layout--commit
           layout
           (herdr-test-layout--notification
            4 'session-document-state
            (list :machine nil
                  :machine-id "core-test"
                  :name "herdr-app"
                  :status 'conflict
                  :version 4
                  :dirty t
                  :loading nil
                  :error nil
                  :seq 4
                  :references nil)
            '(:connection-generation 1
              :subscription-epoch 1)))
          (should-not
           (herdr-layout-space-close-pending-p layout frame))
          (should (herdr-layout--tab-by-space-key
                   space-key frame))
          (should (equal
                   space-key
                   (herdr-layout-active-space layout frame))))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-external-space-removal-drops-tab ()
  "A Space leaving the document removes its tab without a kill fabric."
  (let ((layout (herdr-layout-create 'layout-external))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1"))
        (transactions nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-space-transaction-port
           layout
           (lambda (operation payload)
             (push (list operation payload) transactions)))
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-frame-view--loaded
           layout 2 4
           (list (herdr-test-frame-view--model-space)))
          (herdr-test-frame-view--loaded layout 3 5 nil)
          (should-not (herdr-layout--tab-by-space-key
                       space-key frame))
          (should-not transactions))
      (herdr-test-frame-view--cleanup layout frame))))

;;; Public projection queries

(ert-deftest herdr-test-space-info-and-close-descriptor ()
  "Space info reads the stored projection with tab/terminal counts."
  (let ((layout (herdr-layout-create 'layout-info))
        (frame (selected-frame))
        (space-key
         (herdr-layout-space-key "core-test" "s1")))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-frame-view--loaded
           layout 2 4
           (list (herdr-test-frame-view--model-space)))
          (let ((info (herdr-layout-space-info
                       layout space-key))
                (descriptor
                 (herdr-layout-space-close-descriptor
                  layout space-key)))
            (should (equal "Alpha" (plist-get info :name)))
            (should (= 1 (plist-get info :tab-count)))
            (should (= 1 (plist-get info :terminal-count)))
            (should (equal
                     '("t-real")
                     (plist-get descriptor
                                :terminal-addresses)))
            (should-not
             (herdr-layout-space-info
              layout
              (herdr-layout-space-key
               "core-test" "missing")))))
      (herdr-test-frame-view--cleanup layout frame))))

;;; Commands stay a pure boundary

(ert-deftest herdr-test-space-commands-are-pure-boundary ()
  "space-new/space-close validate intents without reading Layout state."
  (should
   (equal
    (list :command 'herdr-space-new
          :arguments '(:name "Alpha")
          :context '(:source commands))
    (herdr-commands-normalize-space-new
     '(:name "Alpha") '(:source commands))))
  (should-error
   (herdr-commands-normalize-space-new
    '(:name "") '(:source commands))
   :type 'herdr-commands-invalid-argument)
  (should
   (equal
    'commands/space-new
    (plist-get
     (herdr-commands-dispatch
      'herdr-space-new '(:name "Alpha") nil
      '(:source commands))
     :handler)))
  (should
   (equal
    'commands/space-close
    (plist-get
     (herdr-commands-dispatch
      'herdr-space-close nil nil '(:source commands))
     :handler)))
  (should
   (equal
    '(:target space :name "Alpha"
      :folder nil :source commands :correlation-id cid)
    (plist-get
     (herdr-commands-dispatch
      'herdr-space-new '(:name "Alpha") 'cid
      '(:source commands))
     :payload))))

;;; Composition-root behavior

(ert-deftest herdr-test-space-new-requires-layout-frame ()
  "The composition root rejects space creation without Layout mode."
  (let ((app (herdr-app-start 'app-m3a 'layout-m3a)))
    (unwind-protect
        (progn
          (herdr-layout-deactivate-frame (selected-frame))
          (should-error
           (herdr-app--command-effect-space-new
            app '(:name "Alpha"))
           :type 'herdr-app-error))
      (herdr-app-stop))))

(ert-deftest herdr-test-space-close-request-confirms-then-intents ()
  "Close requests confirm with name/tab/terminal counts, then intent."
  (let* ((app (herdr-app-start 'app-m3a-close 'layout-m3a-close))
         (layout (herdr-app-layout app))
         (frame (selected-frame))
         (space-key
          (herdr-layout-space-key "core-test" "s1"))
         (prompt nil))
    (unwind-protect
        (progn
          (tab-bar-mode 1)
          (herdr-test-layout--commit
           layout
           (herdr-test-frame-view--intent
            1
            (list :operation 'create
                  :frame frame
                  :machine nil
                  :machine-id "core-test"
                  :space-id "s1"
                  :name "Alpha"
                  :folder "/tmp/alpha"
                  :tab-id "t1"
                  :tab-name "main"
                  :version 3
                  :terminal-address "t-real")))
          (herdr-test-frame-view--loaded
           layout 2 4
           (list (herdr-test-frame-view--model-space)))
          (should (herdr-layout--tab-by-space-key
                   space-key frame))
          ;; Declined confirmation leaves everything untouched.
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (format-string &rest _)
                       (setq prompt format-string)
                       nil)))
            (should-not
             (herdr-app--space-close-request
              app
              (list :frame frame :space-key space-key))))
          (should (string-match-p "Alpha" prompt))
          (should (string-match-p "1 tab" prompt))
          (should (string-match-p "1 terminal" prompt))
          (should-not
           (herdr-layout-space-close-pending-p layout frame))
          (should (herdr-layout--tab-by-space-key
                   space-key frame))
          ;; Confirmed request submits the close intent; the document
          ;; CAS requires a connected Transport and is recorded as an
          ;; error without removing the tab.
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (&rest _) t)))
            (herdr-app--space-close-request
             app
             (list :frame frame :space-key space-key)))
          (should (herdr-layout-space-close-pending-p
                   layout frame))
          (should (herdr-layout--tab-by-space-key
                   space-key frame)))
      (ignore-errors (tab-bar-mode -1))
      (herdr-app-stop))))

(ert-deftest herdr-test-app-stop-removes-space-tabs-only ()
  "Stopping the app removes Space tabs and preserves ordinary tabs."
  (let* ((app (herdr-app-start 'app-stop 'layout-stop))
         (layout (herdr-app-layout app))
         (frame (selected-frame))
         (ordinary-buffer (window-buffer (selected-window))))
    (unwind-protect
        (progn
          (tab-bar-mode 1)
          (when (null (frame-parameter frame 'tabs))
            (tab-bar-tabs frame))
          (herdr-test-frame-view--loaded
           layout 1 1
           (list
            (herdr-test-frame-view--model-space
             "s1" "Alpha" "/tmp/alpha")
            (herdr-test-frame-view--model-space
             "s2" "Beta" "/tmp/beta")))
          (let ((space-tabs
                 (cl-remove-if-not
                  #'herdr-layout-tab-space-p
                  (herdr-layout--tab-bar-entries frame))))
            (should (= 2 (length space-tabs)))
            ;; Select a Space tab so stop must also restore an ordinary
            ;; tab instead of leaving the frame on a deleted Space.
            (tab-bar-select-tab
             (herdr-layout--tab-index (car space-tabs) frame)))
          (herdr-app-stop)
          (should-not
           (cl-find-if
            #'herdr-layout-tab-space-p
            (herdr-layout--tab-bar-entries frame)))
          (should (herdr-layout--current-tab frame))
          (should-not
           (herdr-layout-tab-space-key
            (herdr-layout--current-tab frame)))
          (should (eq ordinary-buffer
                      (window-buffer (selected-window)))))
      (ignore-errors (herdr-app-stop))
      (ignore-errors (tab-bar-mode -1)))))

(provide 'herdr-layout-frame-view-tests)

;;; herdr-layout-frame-view-tests.el ends here

;;; Legacy Space tab-bar migration

(ert-deftest herdr-test-remove-space-tabs-preserves-ordinary-tabs ()
  "Legacy Space tabs are removed without closing ordinary tabs or buffers."
  (let ((layout (herdr-layout-create 'layout-remove-space-tabs))
        (frame (selected-frame))
        (space-a (herdr-layout-space-key "core-test" "s1"))
        (space-b (herdr-layout-space-key "core-test" "s2"))
        (user-buffer (generate-new-buffer " *frame-view-user*"))
        (events nil))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (herdr-layout-set-event-port
           layout
           (lambda (type payload _context)
             (push (list type payload) events)))
          (tab-bar-new-tab)
          (switch-to-buffer user-buffer)
          (tab-bar-new-tab)
          (herdr-layout-tab-set-space-key
           (herdr-layout--current-tab frame) space-a)
          (tab-bar-new-tab)
          (herdr-layout-tab-set-space-key
           (herdr-layout--current-tab frame) space-b)
          (should
           (= 2 (length (herdr-layout-space-tab-entries frame))))
          (let* ((tabs (tab-bar-tabs frame))
                 (ordinary-names
                  (mapcar
                   #'herdr-layout-tab-name
                   (cl-remove-if #'herdr-layout-tab-space-p tabs)))
                 (count (length tabs)))
            (should (= 4 count))
            (should (= 2 (herdr-layout-remove-space-tabs frame)))
            (should (= 2 (length (tab-bar-tabs frame))))
            (should-not (herdr-layout-space-tab-entries frame))
            (should-not
             (cl-find-if #'herdr-layout-tab-space-p
                         (tab-bar-tabs frame)))
            (should
             (equal ordinary-names
                    (mapcar #'herdr-layout-tab-name
                            (tab-bar-tabs frame))))
            ;; Removal must not route Space close intents.
            (should-not
             (cl-find-if
              (lambda (event)
                (eq 'layout/space-close-request (car event)))
              events))
            (should (buffer-live-p user-buffer))))
      (herdr-layout-set-event-port layout nil)
      (when (buffer-live-p user-buffer)
        (kill-buffer user-buffer))
      (herdr-test-frame-view--cleanup layout frame))))

(ert-deftest herdr-test-remove-space-tabs-converts-last-space-tab ()
  "A lone Space tab becomes ordinary instead of leaving an empty tab-bar."
  (let ((layout (herdr-layout-create 'layout-remove-last-space-tab))
        (frame (selected-frame))
        (space-key (herdr-layout-space-key "core-test" "s1")))
    (unwind-protect
        (progn
          (herdr-test-frame-view--activate layout frame)
          (should (= 1 (length (tab-bar-tabs frame))))
          (herdr-layout-tab-set-space-key
           (herdr-layout--current-tab frame) space-key)
          (should (herdr-layout-tab-space-p
                   (herdr-layout--current-tab frame)))
          (should (= 1 (herdr-layout-remove-space-tabs frame)))
          (should (= 1 (length (tab-bar-tabs frame))))
          (should-not (herdr-layout-tab-space-p
                       (herdr-layout--current-tab frame))))
      (herdr-test-frame-view--cleanup layout frame))))

;;; herdr-layout-frame-view-tests.el ends here
