;;; herdr-layout-tests.el --- Layout window, tree and document tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the production Layout state machine with real Emacs windows and
;; buffers.  File-notify callbacks use a separate interactive TTY Emacs because
;; macOS kqueue does not dispatch directory callbacks in batch mode.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)

(defvar file-tree-watches)
(require 'herdr-test-helper)
(require 'herdr-ghostel-test-env)

(defun herdr-test-layout--event
    (event-id type source payload &optional context)
  "Return a compact Layout control EVENT."
  (list :event-id event-id
        :type type
        :source source
        :session-id 's1
        :payload payload
        :context context))

(defun herdr-test-layout--notification
    (event-id notification-type data &optional context)
  "Return a Session notification EVENT carrying DATA."
  (herdr-test-layout--event
   event-id 'session/notification 'session
   (list :notification-type notification-type
         :data data)
   context))

(defun herdr-test-layout--commit (layout event)
  "Submit EVENT to LAYOUT, commit its state and execute local effects."
  (let ((result (herdr-layout-submit-event layout event)))
    (herdr-layout--commit-result layout result)
    result))

(defun herdr-test-layout--terminal
    (address cwd &optional state identity)
  "Return a normalized terminal projection for tests."
  (list :address address
        :cwd cwd
        :state (or state "live")
        :identity (or identity address)
        :seq 0))

(defun herdr-test-layout--projection
    (seq terminals &optional generation epoch state)
  "Return a minimal Session projection at SEQ with TERMINALS."
  (list
   :projection-version 1
   :session-id 's1
   :core '(:id "core-test" :name "test" :protocol-generation 1)
   :routing
   (list :connection-generation (or generation 0)
         :subscription-epoch (or epoch 0)
         :seq seq
         :state (or state 'ready))
   :terminals
   (mapcar
    (lambda (terminal)
      (let* ((address (plist-get terminal :address))
             (record
              (plist-put
               (copy-sequence terminal)
               :availability
               (pcase (plist-get terminal :state)
                 ("finished" 'finished)
                 ("lost" 'lost)
                 (_ 'available)))))
        (list
         :key (list :core-id "core-test"
                    :address address)
         :record record)))
    terminals)
   :documents
   '((:machine nil
      :machine-id "core-test"
      :name "herdr-app"
      :status ready
      :version 1
      :shared-model
      (:schema herdr-app-document
       :raw-value (("spaces" . []))
       :spaces nil
       :unknown nil)))
   :references nil))

(defun herdr-test-layout--notification-terminal
    (layout event-id terminal kind &optional cwd seq context)
  "Submit a complete Session projection updating TERMINAL in LAYOUT.
This helper models App's projection path rather than Layout-owned Core
event mutation."
  (let* ((address
          (and (listp terminal)
               (plist-get terminal :address)))
         (state (herdr-layout--state layout))
         (records nil))
    (maphash
     (lambda (current-id value)
       (unless (and (equal current-id address)
                    (eq kind 'removed))
         (push
          (list :address current-id
                :cwd (or (plist-get value :display-cwd)
                         cwd
                         "/tmp")
                :state
                (pcase (plist-get value :state)
                  ('ended "finished")
                  ('lost "lost")
                  (_ "live"))
                :identity
                (plist-get value :identity))
          records)))
     (herdr-layout-ui-terminals state))
    (when (and address
               (not (eq kind 'removed))
               (not
                (cl-find address records
                         :key (lambda (record)
                                (plist-get record :address))
                         :test #'equal)))
      (push (list :address address
                  :cwd (or cwd "/tmp")
                  :state "live"
                  :identity address)
            records))
    (when (and address cwd)
      (dolist (record records)
        (when (equal address (plist-get record :address))
          (setf (plist-get record :cwd) cwd))))
    (when (eq kind 'finished)
      (dolist (record records)
        (when (equal address (plist-get record :address))
          (setf (plist-get record :state) "finished"))))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      event-id 'session-projection
      (herdr-test-layout--projection
       (or seq 1)
       (nreverse records)
       (or (plist-get context :connection-generation)
           (herdr-layout-ui-connection-generation state))
       (or (plist-get context :subscription-epoch)
           (herdr-layout-ui-subscription-epoch state))
       'ready)))))

(defun herdr-test-layout--bridge
    (layout event-id terminal-id operation state epoch &optional identity)
  "Submit a bridge lifecycle notification for LAYOUT."
  (herdr-test-layout--commit
   layout
   (herdr-test-layout--notification
    event-id 'bridge-lifecycle
    (list :terminal-id terminal-id
          :terminal-identity (or identity terminal-id)
          :operation operation
          :state state)
    (list :terminal-id terminal-id
          :terminal-identity (or identity terminal-id)
          :attach-epoch epoch
          :connection-generation 1))))

(defun herdr-test-layout--make-buffer
    (name &optional file mode role)
  "Create a live test buffer NAME, FILE, MODE and ROLE."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (when file
        (setq buffer-file-name file))
      (when mode
        (setq major-mode mode))
      (setq mode-name (symbol-name (or mode 'fundamental-mode)))
      (when role
        (setq herdr-layout-buffer-role role)))
    buffer))

(defun herdr-test-layout--temp-directory ()
  "Return a fresh temporary directory."
  (make-temp-file "herdr-layout-test-" t))

(defun herdr-test-layout--new-frame (name)
  "Create a real terminal frame NAME large enough for stable splitting."
  (let ((frame (make-frame `((name . ,name)))))
    (set-frame-size frame 100 35)
    frame))

(defun herdr-test-layout--terminal-message
    (format-string &rest arguments)
  "Emit FORMAT-STRING and ARGUMENTS to batch output and a real TTY."
  (let ((text (apply #'format format-string arguments)))
    (princ (concat text "\n"))
    (when (fboundp 'send-string-to-terminal)
      (send-string-to-terminal (concat "\n" text "\n")))))

(defun herdr-test-layout--space-model-space ()
  "Return a normalized one-Tab Space model for M3-A TTY tests."
  (list :id "s1"
        :name "Alpha"
        :folder "/tmp/alpha"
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

(defun herdr-test-layout--space-document (version spaces)
  "Return a ready document notification DATA for M3-A TTY tests."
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

(defun herdr-test-layout--space-intent (event-id payload)
  "Return a `layout/space-intent' event with PAYLOAD for M3-A TTY tests."
  (list :event-id event-id
        :type 'layout/space-intent
        :source 'app
        :session-id 's1
        :payload payload
        :context nil))

(defun herdr-test-layout--space-loaded (layout event-id version spaces)
  "Submit a document-loaded notification for M3-A TTY tests."
  (herdr-test-layout--commit
   layout
   (herdr-test-layout--notification
    event-id 'session-document-loaded
    (herdr-test-layout--space-document version spaces)
    '(:connection-generation 1 :subscription-epoch 1))))

(defun herdr-test-layout--cleanup (layout buffers frames)
  "Release LAYOUT test resources BUFFERS and FRAMES."
  (dolist (frame frames)
    (when (frame-live-p frame)
      (herdr-layout-deactivate-frame frame)))
  (when layout
    (ignore-errors (herdr-layout-close-tree layout)))
  (dolist (buffer buffers)
    (when (buffer-live-p buffer)
      (kill-buffer buffer)))
  (dolist (frame frames)
    (when (frame-live-p frame)
      (ignore-errors (delete-frame frame))))
  (setq alita-herdr-layout-mode nil)
  (herdr-layout--remove-hooks))

(ert-deftest herdr-test-layout-submit-and-read-state ()
  "Layout accepts control events and reads one canonical UI state."
  (let ((layout (herdr-layout-create 'layout-1)))
    (should (herdr-layout-ui-p
             (herdr-layout-ui-state layout)))
    (should-error (herdr-layout-submit-event layout '(:payload nil))
                  :type 'herdr-layout-event-error)))

(ert-deftest herdr-test-layout-session-projection-and-staleness ()
  "Layout consumes complete projections and ignores older routing scopes."
  (let* ((layout (herdr-layout-create 'layout-session))
         (terminals
          (list
           (herdr-test-layout--terminal
            "t1" "/tmp/alpha" "live" "t1:100")
           (herdr-test-layout--terminal
            "t2" "/tmp/bravo" "live" "t2:200")))
         (projection
          (herdr-test-layout--projection
           10 terminals 1 1 'ready))
         (notification
          (herdr-test-layout--notification
           1 'session-projection projection)))
    (herdr-test-layout--commit layout notification)
    (should (equal
             (expand-file-name "/tmp/alpha/")
             (herdr-layout-tree-root layout)))
    (should (equal
             'live
             (herdr-layout-terminal-state layout "t1")))
    (should
     (plist-get
      (herdr-layout-ui-projection
       (herdr-layout--state layout))
      :documents))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      2 'session-projection
      (herdr-test-layout--projection
       9
       (list
        (herdr-test-layout--terminal
         "t9" "/tmp/old" "live" "t9:9"))
       1 1 'ready)))
    (should (= 1 (herdr-layout-ui-stale-count
                  (herdr-layout--state layout))))
    (should-not
     (herdr-layout-terminal-state layout "t9"))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      3 'session-projection
      (herdr-test-layout--projection
       11
       (list
        (herdr-test-layout--terminal
         "t2" "/tmp/echo" "live" "t2:200"))
       1 1 'ready)))
    (should-not
     (herdr-layout-terminal-state layout "t1"))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      4 'session-projection
      (herdr-test-layout--projection
       12
       (list
        (herdr-test-layout--terminal
         "t2" "/tmp/echo" "live" "t2:200"))
       1 1 'ready)))
    (should
     (eq
      (plist-get
       (plist-get
        (herdr-layout-ui-projection
         (herdr-layout--state layout))
        :routing)
       :state)
      'ready))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      5 'session-projection
      (herdr-test-layout--projection
       13
       (list
        (herdr-test-layout--terminal
         "t3" "/tmp/stale" "live" "t3:3"))
       0 1 'ready)))
    (should (= 2 (herdr-layout-ui-stale-count
                  (herdr-layout--state layout))))
    (should-not
     (herdr-layout-terminal-state layout "t3"))))

(ert-deftest herdr-test-layout-stale-epoch-is-atomic ()
  "A stale epoch rejects the whole scope without partial mutation."
  (let* ((layout (herdr-layout-create 'layout-atomic-stale))
         (terminal
          (plist-put
           (herdr-test-layout--terminal
            "t1" "/tmp/initial" "live" "t1:100")
           :seq 7))
         (initial
          (herdr-test-layout--projection
           10 (list terminal) 1 5 'ready)))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      1 'session-projection initial))
    (let* ((state (herdr-layout--state layout))
           (before (copy-tree
                    (herdr-layout-ui-projection state)
                    t))
           (before-last-seq
            (plist-get
             (gethash "t1"
                      (herdr-layout-ui-terminals state))
             :last-seq))
           (stale-count
            (herdr-layout-ui-stale-count state)))
      (herdr-test-layout--commit
       layout
       (herdr-test-layout--notification
        2 'session-projection
        (herdr-test-layout--projection
         11
         (list
          (herdr-test-layout--terminal
           "t2" "/tmp/stale" "live" "t2:200"))
         2 4 'ready)))
      (setq state (herdr-layout--state layout))
      (should (= 1
                 (herdr-layout-ui-connection-generation state)))
      (should (= 5
                 (herdr-layout-ui-subscription-epoch state)))
      (should (= (1+ stale-count)
                 (herdr-layout-ui-stale-count state)))
      (should
       (equal before
              (herdr-layout-ui-projection state)))
      (should (= before-last-seq
                 (plist-get
                  (gethash "t1"
                           (herdr-layout-ui-terminals state))
                  :last-seq)))
      (should (gethash "t1"
                       (herdr-layout-ui-terminals state)))
      (should-not
       (gethash "t2"
                (herdr-layout-ui-terminals state))))))

(ert-deftest herdr-test-layout-duplicate-projection-is-atomic ()
  "A projection whose seq is not newer replaces no Layout facts."
  (let* ((layout (herdr-layout-create 'layout-duplicate-projection))
         (initial
          (herdr-test-layout--projection
           10
           (list
            (herdr-test-layout--terminal
             "t1" "/tmp/initial" "live" "t1:100"))
           2 4 'ready))
         (duplicate
          (herdr-test-layout--projection
           10
           (list
            (herdr-test-layout--terminal
             "t2" "/tmp/conflict" "live" "t2:200"))
           2 4 'ready)))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      1 'session-projection initial))
    (let* ((state (herdr-layout--state layout))
           (before
            (copy-tree
             (herdr-layout-ui-projection state)
             t))
           (stale-count
            (herdr-layout-ui-stale-count state)))
      (herdr-test-layout--commit
       layout
       (herdr-test-layout--notification
        2 'session-projection duplicate))
      (setq state (herdr-layout--state layout))
      (should (= (1+ stale-count)
                 (herdr-layout-ui-stale-count state)))
      (should (equal before
                     (herdr-layout-ui-projection state)))
      (should (herdr-layout-terminal-state layout "t1"))
      (should-not (herdr-layout-terminal-state layout "t2"))
      (should (= 10
                 (herdr-layout-ui-session-seq state))))))

(ert-deftest herdr-test-layout-stale-bridge-scope-is-atomic ()
  "A bridge lifecycle from an old scope cannot mutate Terminal state."
  (let* ((layout (herdr-layout-create 'layout-stale-bridge-scope))
         (projection
          (herdr-test-layout--projection
           10
           (list
            (plist-put
             (herdr-test-layout--terminal
              "t1" "/tmp/initial" "live" "t1:100")
             :attach-epoch 2))
           2 4 'ready))
         (payload
          (list :terminal-id "t1"
                :terminal-identity "t1:100"
                :operation 'detached
                :state 'detached)))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      1 'session-projection projection))
    (dolist
        (context
         '((:terminal-id "t1"
            :terminal-identity "t1:100"
            :attach-epoch 2
            :connection-generation 1
            :subscription-epoch 4)
           (:terminal-id "t1"
            :terminal-identity "t1:100"
            :attach-epoch 2
            :connection-generation 2
            :subscription-epoch 3)))
      (let* ((state (herdr-layout--state layout))
             (before
              (copy-tree
               (herdr-layout-ui-projection state)
               t))
             (stale-count
              (herdr-layout-ui-stale-count state)))
        (herdr-test-layout--commit
         layout
         (herdr-test-layout--notification
          2 'bridge-lifecycle payload context))
        (setq state (herdr-layout--state layout))
        (should (= (1+ stale-count)
                   (herdr-layout-ui-stale-count state)))
        (should (equal before
                       (herdr-layout-ui-projection state)))
        (should (= 2
                   (herdr-layout-ui-connection-generation state)))
        (should (= 4
                   (herdr-layout-ui-subscription-epoch state)))
        (should (eq 'live
                    (herdr-layout-terminal-state layout "t1")))))))

(ert-deftest herdr-test-layout-narrow-session-notifications-are-idempotent ()
  "Layout merges narrow terminal/document updates and rejects stale repeats."
  (let* ((layout (herdr-layout-create 'layout-narrow))
         (context '(:connection-generation 1
                    :subscription-epoch 1))
         (projection
          (herdr-test-layout--projection
           10
           (list
            (herdr-test-layout--terminal
             "t1" "/tmp/alpha" "live" "t1:100"))
           1 1 'ready))
         (key '(:core-id "core-test" :address "t1"))
         (record
          (append
           (herdr-test-layout--terminal
            "t1" "/tmp/changed" "live" "t1:100")
           (list :availability 'available)))
         (transition
          (list
           :transition
           (list :kind 'title
                 :terminal "t1"
                 :key key
                 :seq 11)
           :terminal "t1"
           :key key
           :record record
           :seq 11
           :references nil))
         (document-state
          (list :machine nil
                :machine-id "core-test"
                :name "herdr-app"
                :status 'ready
                :version 2
                :dirty nil
                :loading nil
                :error nil
                :seq 12
                :references nil))
         (document-loaded
          (append
           document-state
           (list
            :shared-model
            (list
             :schema 'herdr-app-document
             :raw-value '(("spaces" . []))
             :spaces nil
             :unknown nil)))))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      1 'session-projection projection))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      2 'session-terminal-transition transition context))
    (should
     (equal (expand-file-name "/tmp/changed/")
            (herdr-layout-terminal-cwd layout "t1")))
    (should (= 11
               (herdr-layout-ui-session-seq
                (herdr-layout--state layout))))
    (let ((stale
           (herdr-layout-ui-stale-count
            (herdr-layout--state layout))))
      (herdr-test-layout--commit
       layout
       (herdr-test-layout--notification
        3 'session-terminal-transition transition context))
      (should (= (1+ stale)
                 (herdr-layout-ui-stale-count
                  (herdr-layout--state layout)))))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      4 'session-document-state document-state context))
    (let ((document
           (car
            (plist-get
             (herdr-layout-ui-projection
              (herdr-layout--state layout))
             :documents))))
      (should (= 2 (plist-get document :version)))
      (should (plist-get document :shared-model)))
    (herdr-test-layout--commit
     layout
     (herdr-test-layout--notification
      5 'session-document-loaded document-loaded context))
    (let ((document
           (car
            (plist-get
             (herdr-layout-ui-projection
              (herdr-layout--state layout))
             :documents))))
      (should (= 2 (plist-get document :version)))
      (should (plist-get document :shared-model)))
    (let ((stale
           (herdr-layout-ui-stale-count
            (herdr-layout--state layout)))
          (old
           (plist-put
            (copy-sequence document-state)
            :version 1)))
      (herdr-test-layout--commit
       layout
       (herdr-test-layout--notification
        6 'session-document-loaded
        (append
         old
         (list :shared-model nil))
        context))
      (should (= (1+ stale)
                 (herdr-layout-ui-stale-count
                  (herdr-layout--state layout))))
      (should
       (plist-get
        (car
         (plist-get
          (herdr-layout-ui-projection
           (herdr-layout--state layout))
          :documents))
        :shared-model)))))

(ert-deftest herdr-test-layout-per-frame-mode-isolated ()
  "Mode enable/disable and hooks are isolated per real frame.
M3-A permits only one active Herdr Layout frame: activating a second
frame signals `herdr-layout-error' until the first is deactivated."
  :tags '(real-frame)
  (herdr-test--require-interactive)
  (herdr-test-layout--terminal-message
   "UI-TEST START per-frame-mode-isolated")
  (let* ((layout (herdr-layout-create 'layout-frames))
         (buffer (herdr-test-layout--make-buffer
                  " *Herdr terminal frames*" nil 'ghostel-mode 'terminal))
         (frame-a (selected-frame))
         frame-b)
    (unwind-protect
        (progn
          (herdr-layout-bind-terminal-buffer
           layout "t1" buffer)
          (with-selected-frame frame-a
            (set-window-buffer (frame-selected-window frame-a) buffer)
            (herdr-layout-activate-frame layout frame-a))
          (should (herdr-layout-frame-mode-active-p frame-a))
          (should
           (herdr-layout-frame-view layout frame-a))
          (should (memq #'herdr-layout--on-window-change
                        window-selection-change-functions))
          (should (= 1 (length
                        (herdr-layout-window-registry layout))))
          (setq frame-b
                (herdr-test-layout--new-frame "herdr-frame-b"))
          ;; A terminal Emacs may switch which frame is displayed while
          ;; creating another frame.  Reinstate A explicitly so this test
          ;; exercises simultaneous per-frame state, not terminal visibility.
          (herdr-layout-activate-frame layout frame-a)
          (should (frame-live-p frame-b))
          (should-not (herdr-layout-frame-mode-active-p frame-b))
          (with-selected-frame frame-b
            (should-error
             (alita-herdr-layout-mode 1)
             :type 'herdr-layout-error)
            (should-not (herdr-layout-frame-mode-active-p frame-b))
            (should (herdr-layout-frame-mode-active-p frame-a))
            (should alita-herdr-layout-mode))
          (should-not (herdr-layout-frame-mode-active-p frame-b))
          (should (herdr-layout-frame-mode-active-p frame-a))
          (should alita-herdr-layout-mode)
          (herdr-layout-deactivate-frame frame-a)
          (should-not alita-herdr-layout-mode)
          ;; After deactivating A, B may take the single active slot.
          (with-selected-frame frame-b
            (alita-herdr-layout-mode 1)
            (should (herdr-layout-frame-mode-active-p frame-b))
            (should-not (herdr-layout-frame-mode-active-p frame-a))
            (alita-herdr-layout-mode -1))
          (should-not alita-herdr-layout-mode)
          (should-not
           (memq #'herdr-layout--on-window-change
                 window-selection-change-functions)))
      (when (frame-live-p frame-a)
        (herdr-layout-deactivate-frame frame-a))
      (herdr-test-layout--cleanup
       layout (list buffer)
       (delq nil (list frame-b))))
    (herdr-test-layout--terminal-message
     "UI-TEST PASS per-frame-mode-isolated")))

(ert-deftest herdr-test-layout-frame-delete-releases-frame-view ()
  "Deleting an active Layout frame forgets its frame-view and hooks."
  :tags '(real-frame)
  (herdr-test--require-interactive)
  (herdr-test-layout--terminal-message
   "UI-TEST START frame-delete-releases-frame-view")
  (let* ((layout (herdr-layout-create 'layout-delete))
         (frame (herdr-test-layout--new-frame
                 "herdr-frame-delete")))
    (unwind-protect
        (progn
          (with-selected-frame frame
            (herdr-layout-activate-frame layout frame))
          (should (herdr-layout-frame-mode-active-p frame))
          (should (herdr-layout-frame-view layout frame))
          (should
           (gethash
            frame
            (herdr-layout-ui-frame-views
             (herdr-layout--state layout))))
          (delete-frame frame)
          (should-not (herdr-layout-frame-mode-active-p frame))
          (should-not (herdr-layout-frame-view layout frame))
          (should (= 0
                     (hash-table-count
                      (herdr-layout-ui-frame-views
                       (herdr-layout--state layout)))))
          (should-not alita-herdr-layout-mode))
      (herdr-test-layout--cleanup layout nil (list frame)))
    (herdr-test-layout--terminal-message
     "UI-TEST PASS frame-delete-releases-frame-view")))

(ert-deftest herdr-test-layout-frame-view-isolation ()
  "Frame views are independent records; the map supports several frames."
  :tags '(real-frame)
  (herdr-test--require-interactive)
  (herdr-test-layout--terminal-message
   "UI-TEST START frame-view-isolation")
  (let* ((layout (herdr-layout-create 'layout-view-isolation))
         (frame-a (selected-frame))
         (frame-b (herdr-test-layout--new-frame
                   "herdr-frame-view-b"))
         (space-key-a
          (herdr-layout-space-key "core-test" "space-a"))
         (space-key-b
          (herdr-layout-space-key "core-test" "space-b"))
         (tab-key-a
          (herdr-layout-tab-key "core-test" "space-a" "t1")))
    (unwind-protect
        (progn
          (with-selected-frame frame-a
            (herdr-layout-activate-frame layout frame-a))
          ;; Collect and mutate both frame-views on one state copy, then
          ;; commit once.  The public reader returns a synchronized
          ;; snapshot, so writes must go through the state view records.
          (let* ((state
                  (herdr-layout--copy-state
                   (herdr-layout--state layout)))
                 (view-a
                  (herdr-layout--frame-view state frame-a))
                 (view-b
                  (herdr-layout--frame-view state frame-b)))
            (herdr-layout--frame-view-space-tab-put
             view-a space-key-a tab-key-a)
            (herdr-layout--frame-view-recent-insert
             view-a "Alpha" "/tmp/alpha")
            (herdr-layout--frame-view-space-tab-put
             view-b space-key-b
             (herdr-layout-tab-key
              "core-test" "space-b" "t9"))
            (setf (herdr-layout-state layout) state))
          (should
           (equal
            tab-key-a
            (herdr-layout-frame-view-active-tab-key
             (herdr-layout-frame-view layout frame-a)
             space-key-a)))
          (should-not
           (herdr-layout-frame-view-active-tab-key
            (herdr-layout-frame-view layout frame-b)
            space-key-a))
          (should
           (herdr-layout-frame-view-active-tab-key
            (herdr-layout-frame-view layout frame-b)
            space-key-b)))
      ;; Always release both activated frames before deleting the
      ;; auxiliary frame; frame-a is the current frame and is never
      ;; deleted.
      (herdr-layout-deactivate-frame frame-a)
      (herdr-layout-deactivate-frame frame-b)
      (herdr-test-layout--cleanup
       layout nil (list frame-b)))
    (herdr-test-layout--terminal-message
     "UI-TEST PASS frame-view-isolation")))

(ert-deftest herdr-test-layout-space-tab-ordinary-tab-switch ()
  "Space tabs and ordinary tabs coexist and switch without takeover."
  :tags '(real-frame)
  (herdr-test--require-interactive)
  (herdr-test-layout--terminal-message
   "UI-TEST START space-tab-ordinary-tab-switch")
  (let* ((layout (herdr-layout-create 'layout-tab-switch))
         (frame (selected-frame))
         (space-key
          (herdr-layout-space-key "core-test" "s1")))
    (unwind-protect
        (progn
          (tab-bar-mode 1)
          (with-selected-frame frame
            (switch-to-buffer "*scratch*")
            (herdr-layout-activate-frame layout frame))
          ;; An ordinary tab keeps its own buffer.
          (tab-bar-new-tab)
          (let ((ordinary (herdr-layout--current-tab frame)))
            (should-not (herdr-layout-tab-space-p ordinary))
            (should (equal "*scratch*" (buffer-name))))
          ;; Only the explicit reducer path creates Space tabs.
          (herdr-test-layout--commit
           layout
           (herdr-test-layout--space-intent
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
          (herdr-test-layout--space-loaded
           layout 2 4
           (list (herdr-test-layout--space-model-space)))
          (let* ((space-tab
                  (herdr-layout--tab-by-space-key
                   space-key frame))
                 (space-index
                  (and space-tab
                       (herdr-layout--tab-index space-tab frame)))
                 (ordinary-tab
                  (cl-find-if
                   (lambda (tab)
                     (not (herdr-layout-tab-space-p tab)))
                   (herdr-layout--tab-bar-entries frame)))
                 (ordinary-index
                  (and ordinary-tab
                       (herdr-layout--tab-index ordinary-tab frame))))
            (should space-tab)
            (should (equal "Alpha"
                           (herdr-layout-tab-name space-tab)))
            (should space-index)
            (should ordinary-index)
            (should (equal
                     space-key
                     (herdr-layout-active-space layout frame)))
            ;; Select by the marked Space tab's real index and an
            ;; unmarked ordinary tab's real index.
            (with-selected-frame frame
              (tab-bar-select-tab ordinary-index))
            (should (eq 'ordinary
                        (herdr-layout-frame-view-current-tab-key
                         (herdr-layout-frame-view layout frame))))
            (should-not
             (herdr-layout-active-space layout frame))
            (with-selected-frame frame
              (tab-bar-select-tab space-index))
            (should (equal
                     space-key
                     (herdr-layout-active-space layout frame))))
          (herdr-layout-deactivate-frame frame)
          (tab-bar-mode -1))
      (when (frame-live-p frame)
        (herdr-layout-deactivate-frame frame))
      (herdr-test-layout--cleanup layout nil nil)
      (ignore-errors (tab-bar-mode -1)))
    (herdr-test-layout--terminal-message
     "UI-TEST PASS space-tab-ordinary-tab-switch")))

(ert-deftest herdr-test-layout-cx2-cx3-register-real-windows ()
  "C-x 2 and C-x 3 register every resulting live window."
  :tags '(real-frame)
  (herdr-test--require-interactive)
  (herdr-test-layout--terminal-message
   "UI-TEST START cx2-cx3-register-real-windows")
  (let* ((layout (herdr-layout-create 'layout-split))
         (buffer (herdr-test-layout--make-buffer
                  " *Herdr terminal split*" nil 'ghostel-mode 'terminal))
         (frame
          (herdr-test-layout--new-frame "herdr-frame-split")))
    (unwind-protect
        (progn
          (herdr-layout-bind-terminal-buffer
           layout "t1" buffer)
          (herdr-layout-sync-terminals
           layout
           (list (herdr-test-layout--terminal
                  "t1" "/tmp/herdr-split"))
           :seq 1 :connection-generation 1
           :subscription-epoch 1)
          (with-selected-frame frame
            (select-window (frame-selected-window frame))
            (set-window-buffer (selected-window) buffer)
            (herdr-layout-activate-frame layout frame)
            (execute-kbd-macro (kbd "C-x 2"))
            (execute-kbd-macro (kbd "C-x 3"))
            (dolist (window (window-list frame 'no-minibuffer))
              (herdr-layout--on-window-change window)))
          (let* ((windows
                  (window-list frame 'no-minibuffer))
                 (registry
                  (herdr-layout-window-registry layout)))
            (should (= 3 (length windows)))
            (should (= 3 (length registry)))
            (dolist (window windows)
              (should
               (equal
                'terminal
                (herdr-layout-window-role layout window))))
            (herdr-test-layout--terminal-message
             "LAYOUT UI PASS windows=%d registry=%d split=2+3"
             (length windows) (length registry))))
      (herdr-test-layout--cleanup
       layout (list buffer) (list frame)))
    (herdr-test-layout--terminal-message
     "UI-TEST PASS cx2-cx3-register-real-windows")))

(ert-deftest herdr-test-layout-parallel-buffers-keep-major-modes ()
  "Terminal, tree, file roles stay peers and ordinary modes are untouched."
  :tags '(file-tree real-frame)
  (herdr-test--require-file-tree)
  (herdr-test--require-interactive)
  (herdr-test-layout--terminal-message
   "UI-TEST START parallel-buffers-keep-major-modes")
  (let* ((layout (herdr-layout-create 'layout-buffers))
         (root (herdr-test-layout--temp-directory))
         (cpp-file (expand-file-name "peer.cpp" root))
         (md-file (expand-file-name "notes.md" root))
         (terminal-buffer
          (herdr-test-layout--make-buffer
           " *Herdr terminal modes*" nil 'ghostel-mode 'terminal))
         (tree-buffer nil)
         (cpp-buffer nil)
         (md-buffer nil)
         (frame
          (herdr-test-layout--new-frame "herdr-frame-buffers")))
    (unwind-protect
        (progn
          (write-region "" nil cpp-file)
          (write-region "" nil md-file)
          (setq cpp-buffer (find-file-noselect cpp-file)
                md-buffer (find-file-noselect md-file))
          (with-current-buffer cpp-buffer
            (c++-mode))
          (with-current-buffer md-buffer
            (setq-local major-mode 'markdown-mode
                        mode-name "Markdown"))
          (herdr-layout-bind-terminal-buffer
           layout "t1" terminal-buffer)
          (herdr-layout-sync-terminals
           layout
           (list (herdr-test-layout--terminal "t1" root))
           :seq 1 :connection-generation 1
           :subscription-epoch 1)
          (setq tree-buffer
                (herdr-layout-show-tree layout root))
          ;; This legacy mixed-mode test places a second copy of the tree
          ;; explicitly.  Close the adapter-owned sidebar first so the
          ;; dedicated side window cannot be reused as a central slot.
          (herdr-layout-hide-tree layout)
          (with-selected-frame frame
            (let ((left (frame-selected-window frame)))
              (set-window-buffer left terminal-buffer)
              (select-window left)
              (herdr-layout-activate-frame layout frame)
              (let ((tree-window (split-window-right)))
                (set-window-buffer tree-window tree-buffer))
              (select-window
               (split-window-below))
              (set-window-buffer (selected-window) cpp-buffer)
              (select-window
               (split-window-right))
              (set-window-buffer (selected-window) md-buffer)
              (herdr-layout--refresh-frame-event layout frame)))
          (dolist (window (window-list frame 'no-minibuffer))
            (herdr-layout-register-window layout window frame))
          (let ((roles
                 (mapcar
                  (lambda (entry)
                    (cons (plist-get entry :role)
                          (plist-get entry :major-mode)))
                  (herdr-layout-window-registry layout))))
            (cl-labels
                ((entry-for
                  (name)
                  (cl-find-if
                   (lambda (entry)
                     (and (buffer-live-p
                           (plist-get entry :buffer))
                          (equal
                           name
                           (buffer-name
                            (plist-get entry :buffer)))))
                   (herdr-layout-window-registry layout))))
            (should (equal 'ghostel-mode
                           (alist-get 'terminal roles)))
            (should (equal 'alita-file-tree-mode
                           (alist-get 'tree roles)))
            (should (equal 'c++-mode
                           (plist-get
                            (entry-for (buffer-name cpp-buffer))
                            :major-mode)))
            (should (equal 'markdown-mode
                           (plist-get
                            (entry-for (buffer-name md-buffer))
                            :major-mode)))))
          (should (eq 'ghostel-mode
                      (buffer-local-value
                       'major-mode terminal-buffer)))
          (should (eq 'c++-mode
                      (buffer-local-value
                       'major-mode cpp-buffer)))
          (should (eq 'markdown-mode
                      (buffer-local-value
                       'major-mode md-buffer)))
          (should (eq 'alita-file-tree-mode
                      (buffer-local-value
                       'major-mode tree-buffer)))
          (dolist (buffer
                   (list terminal-buffer tree-buffer
                         cpp-buffer md-buffer))
            (should-not (buffer-base-buffer buffer))))
      (herdr-test-layout--cleanup
       layout (list terminal-buffer cpp-buffer md-buffer)
       (list frame))
      (when (file-directory-p root)
        (delete-directory root t)))
    (herdr-test-layout--terminal-message
     "UI-TEST PASS parallel-buffers-keep-major-modes")))

(ert-deftest herdr-test-layout-follow-pin-and-two-terminal-focus ()
  "Tree follows the focused terminal, not the last terminal event."
  :tags '(real-frame)
  (herdr-test--require-interactive)
  (herdr-test-layout--terminal-message
   "UI-TEST START follow-pin-and-two-terminal-focus")
  (let* ((layout (herdr-layout-create 'layout-follow))
         (root (herdr-test-layout--temp-directory))
         (alpha (expand-file-name "alpha" root))
         (bravo (expand-file-name "bravo" root))
         (charlie (expand-file-name "charlie" root))
         (delta (expand-file-name "delta" root))
         (golf (expand-file-name "golf" root))
         (t1-buffer
          (herdr-test-layout--make-buffer
           " *Herdr terminal follow 1*" nil 'ghostel-mode 'terminal))
         (t2-buffer
          (herdr-test-layout--make-buffer
           " *Herdr terminal follow 2*" nil 'ghostel-mode 'terminal))
         (file-buffer
          (herdr-test-layout--make-buffer
           "follow-notes.md"
           (expand-file-name "follow-notes.md" root)
           'markdown-mode))
         (frame
          (herdr-test-layout--new-frame "herdr-frame-follow")))
    (unwind-protect
        (progn
          (dolist (directory
                   (list alpha bravo charlie delta golf))
            (make-directory directory t))
          (herdr-layout-sync-terminals
           layout
           (list
            (herdr-test-layout--terminal "t1" alpha)
            (herdr-test-layout--terminal "t2" bravo))
           :seq 1 :connection-generation 1
           :subscription-epoch 1)
          (herdr-layout-bind-terminal-buffer
           layout "t1" t1-buffer)
          (herdr-layout-bind-terminal-buffer
           layout "t2" t2-buffer)
          (with-selected-frame frame
            (select-window (frame-selected-window frame))
            (set-window-buffer (selected-window) t1-buffer)
            (herdr-layout-activate-frame layout frame)
            (let ((t1-window (selected-window))
                  (t2-window (split-window-right))
                  (file-window (split-window-below)))
              (set-window-buffer t2-window t2-buffer)
              (set-window-buffer file-window file-buffer)
              (select-window t1-window)
              (herdr-layout-focus-window layout t1-window)
              (should
               (equal (file-name-as-directory alpha)
                      (herdr-layout-tree-root layout)))
              (herdr-test-layout--notification-terminal
               layout 2 '(:address "t1") 'foreground
               charlie 2)
              (should
               (equal (file-name-as-directory charlie)
                      (herdr-layout-tree-root layout)))
              (select-window file-window)
              (herdr-layout-focus-window layout file-window)
              (should
               (eq 'file
                   (plist-get
                    (herdr-layout-ui-focus
                     (herdr-layout--state layout))
                    :role)))
              (herdr-test-layout--notification-terminal
               layout 3 '(:address "t1") 'foreground
               delta 3)
              (should
               (equal (file-name-as-directory charlie)
                      (herdr-layout-tree-root layout)))
              (select-window t2-window)
              (herdr-layout-focus-window layout t2-window)
              (should
               (equal
                "t2"
                (plist-get
                 (herdr-layout-ui-focus
                  (herdr-layout--state layout))
                 :terminal-id)))
              (herdr-test-layout--notification-terminal
               layout 4 '(:address "t1") 'foreground
               delta 4)
              (should
               (equal (file-name-as-directory bravo)
                      (herdr-layout-tree-root layout)))
              (herdr-layout-pin layout)
              (select-window t1-window)
              (herdr-layout-focus-window layout t1-window)
              (herdr-test-layout--notification-terminal
               layout 5 '(:address "t1") 'foreground
               golf 5)
              (should (eq 'pinned
                          (herdr-layout-tree-follow-mode layout)))
              (should
               (equal (file-name-as-directory bravo)
                      (herdr-layout-tree-root layout)))
              (herdr-layout-resume-follow layout)
              (should (eq 'follow
                          (herdr-layout-tree-follow-mode layout)))
              (should
               (equal (file-name-as-directory golf)
                      (herdr-layout-tree-root layout))))))
      (herdr-test-layout--cleanup
       layout
       (list t1-buffer t2-buffer file-buffer)
       (list frame))
      (when (file-directory-p root)
        (delete-directory root t)))
    (herdr-test-layout--terminal-message
     "UI-TEST PASS follow-pin-and-two-terminal-focus")))

(ert-deftest herdr-test-layout-lifecycle-preserves-file-and-tree ()
  "lost/restarted retain views; ended cleans only terminal-owned UI."
  :tags '(file-tree real-frame)
  (herdr-test--require-file-tree)
  (herdr-test--require-interactive)
  (herdr-test-layout--terminal-message
   "UI-TEST START lifecycle-preserves-file-and-tree")
  (let* ((layout (herdr-layout-create 'layout-lifecycle))
         (root (herdr-test-layout--temp-directory))
         (alpha (expand-file-name "alpha" root))
         (terminal-buffer
          (herdr-test-layout--make-buffer
           " *Herdr terminal lifecycle*" nil 'ghostel-mode 'terminal))
         (file-buffer
          (herdr-test-layout--make-buffer
           "peer.c"
           (expand-file-name "peer.c" root)
           'c-mode))
         (frame
          (herdr-test-layout--new-frame "herdr-frame-lifecycle")))
    (unwind-protect
        (progn
          (setf (herdr-layout-effects-enabled-p layout) t)
          (make-directory alpha t)
          (write-region "" nil (expand-file-name "peer.c" root))
          (herdr-layout-sync-terminals
           layout
           (list (herdr-test-layout--terminal
                  "t1" alpha "live" "t1:100"))
           :seq 1 :connection-generation 1
           :subscription-epoch 1)
          (herdr-layout-bind-terminal-buffer
           layout "t1" terminal-buffer)
          (herdr-layout-show-tree layout alpha)
          (herdr-layout-hide-tree layout)
          (with-selected-frame frame
            (let ((terminal-window
                   (frame-selected-window frame))
                  file-window)
              (set-window-buffer terminal-window terminal-buffer)
              (select-window terminal-window)
              (herdr-layout-activate-frame layout frame)
              (setq file-window (split-window-right))
              (set-window-buffer file-window file-buffer)
              (select-window file-window)
              (herdr-layout-focus-window layout file-window)
              (herdr-test-layout--bridge
               layout 2 "t1" 'detach 'detached 2 "t1:100")
              (should (eq 'detached
                          (herdr-layout-terminal-state
                           layout "t1")))
              (herdr-test-layout--bridge
               layout 3 "t1" 'lost 'lost 3 "t1:100")
              (should (buffer-live-p terminal-buffer))
              (herdr-test-layout--bridge
               layout 4 "t1" 'restarted 'lost 4 "t1:100")
              (should (buffer-live-p terminal-buffer))
              (should
               (equal (file-name-as-directory alpha)
                      (herdr-layout-tree-root layout)))
              (should (buffer-live-p file-buffer))
              (let ((original-kill (symbol-function 'kill-buffer))
                    killed)
                (cl-letf
                    (((symbol-function 'kill-buffer)
                      (lambda (buffer &rest _arguments)
                        (when (eq buffer terminal-buffer)
                          (setq killed t))
                        (funcall original-kill buffer))))
                  (herdr-test-layout--bridge
                   layout 5 "t1" 'ended 'ended 5 "t1:100"))
                (should killed))
              (should (eq 'ended
                          (herdr-layout-terminal-state
                           layout "t1")))
              (should (buffer-live-p file-buffer))
              (should (eq 'c-mode
                          (buffer-local-value
                           'major-mode file-buffer)))
              (should
               (equal (file-name-as-directory alpha)
                      (herdr-layout-tree-root layout)))
              (herdr-test-layout--notification-terminal
               layout 6 '(:address "t1") 'removed nil 6)
              (should-not
               (herdr-layout-terminal-state layout "t1"))
              (should (buffer-live-p file-buffer))
              (should
               (equal (file-name-as-directory alpha)
                      (herdr-layout-tree-root layout))))))
      (herdr-test-layout--cleanup
       layout
       (list terminal-buffer file-buffer)
       (list frame))
      (when (file-directory-p root)
        (delete-directory root t)))
    (herdr-test-layout--terminal-message
     "UI-TEST PASS lifecycle-preserves-file-and-tree")))

(ert-deftest herdr-test-layout-file-notify-watch-structure ()
  "The existing file-tree watches its root while Layout owns no duplicate watch."
  :tags '(file-tree)
  (herdr-test--require-file-tree)
  (let* ((layout (herdr-layout-create 'layout-watches))
         (root (herdr-test-layout--temp-directory)))
    (unwind-protect
        (progn
          (let* ((tree-buffer (herdr-layout-show-tree layout root))
                 (window (get-buffer-window tree-buffer)))
            (should (buffer-live-p tree-buffer))
            (should (window-live-p window))
            (should
             (equal "*File Tree*"
                    (buffer-name (window-buffer window)))))
          (should
           (herdr-layout-file-tree-visible-p (selected-frame)))
          (with-current-buffer (herdr-layout-file-tree-buffer)
            (should (hash-table-p file-tree-watches))
            (should
             (gethash (file-name-as-directory root)
                      file-tree-watches)))
          (should-not
           (herdr-layout-active-watch-directories layout))
          (herdr-layout-hide-tree layout)
          (should-not (herdr-layout-file-tree-visible-p (selected-frame)))
          (should (window-live-p (selected-window)))
          (should
           (not (eq (window-buffer (selected-window))
                    (get-buffer herdr-layout-file-tree-buffer-name)))))
      (herdr-test-layout--cleanup layout nil nil)
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest herdr-test-layout-file-notify-only-dirties-tree ()
  "Filesystem notifications do not create a Session transition."
  :tags '(file-tree)
  (herdr-test--require-file-tree)
  (let* ((layout (herdr-layout-create 'layout-notify-event))
         (root (herdr-test-layout--temp-directory)))
    (unwind-protect
        (progn
          (herdr-layout-show-tree layout root)
          (let ((before
                 (herdr-layout-terminal-state layout "t1"))
                (event
                 (herdr-test-layout--event
                  99 'layout/file-notify
                  'emacs-file-notify
                  (list
                   :events
                   (list
                    (list :directory root
                          :path (expand-file-name "x" root)
                          :action 'created)))
                  (list :watch-generation 1))))
            (herdr-test-layout--commit layout event)
            (should
             (eq 'file-notify
                 (plist-get
                  (herdr-layout-ui-last-transition
                   (herdr-layout--state layout))
                  :kind)))
            (should (equal before
                           (herdr-layout-terminal-state
                            layout "t1")))
            (should (plist-get
                     (herdr-layout-ui-tree
                      (herdr-layout--state layout))
                     :last-batch))))
      (herdr-test-layout--cleanup layout nil nil)
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest herdr-test-layout-has-no-shared-document-parser ()
  "Layout owns no shared-document parser, updater or invented default."
  (let* ((file (locate-library "herdr-layout"))
         (source
          (with-temp-buffer
            (insert-file-contents file)
            (buffer-substring-no-properties
             (point-min) (point-max)))))
    (dolist (forbidden
             '("herdr-layout-doc-parse"
               "herdr-layout-doc-normalize"
               "herdr-layout-doc-roundtrip"
               "herdr-layout-default-doc"
               "space-main"
               "tab-main"
               "pane-main"))
      (should-not (string-match-p
                   (regexp-quote forbidden) source)))
    (should-not
     (string-match-p
      "(require[[:space:]]+'herdr-session-shared-model)"
      source))))

(ert-deftest herdr-test-layout-no-default-core-access ()
  "Layout source performs no Core JSON-RPC or process launch."
  (let* ((file (locate-library "herdr-layout"))
         (source
          (with-temp-buffer
            (insert-file-contents file)
            (buffer-substring-no-properties
             (point-min) (point-max)))))
    (dolist (forbidden
             '("hc connect" "json-rpc" "start-process"
               "make-process" "process-lines"))
      (should-not (string-match-p
                   (regexp-quote forbidden) source)))))

(ert-deftest herdr-test-layout-runtime-effects-are-typed ()
  "A visible tree returns only registered local effects."
  :tags '(file-tree)
  (herdr-test--require-file-tree)
  (let* ((runtime (herdr-test--runtime))
         (layout (herdr-layout-create 'layout-effects))
         (root (herdr-test-layout--temp-directory)))
    (unwind-protect
        (progn
          (herdr-layout-install-runtime-effects
           runtime layout)
          (herdr-layout-show-tree layout root)
          (let* ((event
                  (herdr-test-layout--event
                   1 'layout/file-notify
                   'emacs-file-notify
                   (list
                    :events
                    (list
                     (list :directory root
                           :path (expand-file-name "x" root)
                           :action 'created)))
                   (list :watch-generation 1)))
                 (result
                  (herdr-layout-submit-event layout event)))
            (should
             (equal '(layout/render-tree
                      layout/sync-watches)
                    (mapcar
                     (lambda (effect)
                       (plist-get effect :handler))
                     (plist-get result :effects))))
            (should
             (cl-every
              (lambda (effect)
                (eq 'local (plist-get effect :kind)))
              (plist-get result :effects)))))
      (herdr-test-layout--cleanup layout nil nil)
      (when (file-directory-p root)
        (delete-directory root t)))))

(defun herdr-test-layout--run-interactive-suite (command selector status marker)
  "Run COMMAND with SELECTOR, requiring exit STATUS and output MARKER."
  (let ((process-environment (copy-sequence process-environment))
        (buffer (generate-new-buffer " *Herdr layout interactive ERT*"))
        process)
    (setenv "HERDR_LAYOUT_INTERACTIVE_SELECTOR" selector)
    (unwind-protect
        (progn
          (setq process
                (make-process
                 :name "herdr-layout-interactive-ert"
                 :buffer buffer
                 :command command
                 :connection-type 'pipe
                 :noquery t))
          (let ((deadline (+ (float-time) 20)))
            (while (and (process-live-p process)
                        (< (float-time) deadline))
              (accept-process-output process 0.1)))
          (with-current-buffer buffer
            (let ((output (buffer-string)))
              (ert-info (output)
                (should (eq (process-status process) 'exit))
                (should (= (process-exit-status process) status))
                (should (string-match-p (regexp-quote marker) output)))
              output)))
      (when (process-live-p process)
        (delete-process process))
      (kill-buffer buffer))))

(ert-deftest herdr-test-layout-real-frame-suite-runs-in-tty ()
  "Run frame, split, focus and major-mode ERT cases in an interactive TTY."
  :tags '(file-tree real-tty)
  (herdr-test--require-file-tree)
  (skip-unless (and (fboundp 'make-process)
                    (executable-find "expect")))
  (let* ((project-root (herdr-test--project-root))
         (source-dir (expand-file-name "src" project-root))
         (layout-dir (expand-file-name "src/layout" project-root))
         (side-window-dir
          (expand-file-name "src/layout/side-window" project-root))
         (test-dir (expand-file-name "test" project-root))
         (test-layout-dir
          (expand-file-name "test/layout" project-root))
         (fixtures-dir
          (expand-file-name "test/fixtures" project-root))
         (expect-script
          (expand-file-name
           "test/layout/herdr-layout-expect.tcl"
           project-root))
         (expect (executable-find "expect"))
         (emacs
          (expand-file-name invocation-name
                            invocation-directory))
         (emacs-arguments
          (list emacs "-Q" "-nw"
                "--init-directory" herdr-ghostel-test-state-directory
                "--eval" "(setq native-comp-jit-compilation nil)"
                "-L" source-dir
                "-L" layout-dir
                "-L" side-window-dir
                "-L" test-layout-dir
                "-L" (file-name-directory (locate-library "alita-file-tree"))
                "-L" fixtures-dir
                ;; Loading the helper directly keeps test/compile.el from
                ;; shadowing Emacs's built-in compile library.
                "-l" (expand-file-name "herdr-test-helper.el" test-dir)
                "-l" "herdr-layout-interactive-runner"))
         (command
          (append
           (list expect expect-script)
           emacs-arguments)))
    (let ((output
           (herdr-test-layout--run-interactive-suite
            command nil 0 "LAYOUT INTERACTIVE PASS tests=8 expected=8 unexpected=0")))
      (should (string-match-p (regexp-quote "LAYOUT UI PASS windows=3 registry=3 split=2+3")
                              output)))
    (herdr-test-layout--run-interactive-suite
     command "^herdr-test-layout-space-tab-ordinary-tab-switch$" 0
     "LAYOUT INTERACTIVE PASS tests=1 expected=1 unexpected=0")
    (herdr-test-layout--run-interactive-suite
     command "^herdr-test-layout-no-such-case$" 1
     "LAYOUT INTERACTIVE FAIL tests=0 expected=0 unexpected=0")
    (message
     "LAYOUT REAL-TTY PASS frame-isolation frame-delete frame-view cx2-cx3 peer-buffers follow-pin lifecycle tab-switch")
    (message "LAYOUT SELECTOR PASS single-case and empty-selection exit codes")))

(ert-deftest herdr-test-layout-file-notify-interactive-tty-callback ()
  "An automatically exiting interactive TTY receives a directory callback."
  :tags '(file-tree real-tty)
  (herdr-test--require-file-tree)
  (skip-unless (and (fboundp 'make-process)
                    (executable-find "expect")))
  (let* ((project-root (herdr-test--project-root))
         (layout-dir (expand-file-name "src/layout" project-root))
         (side-window-dir
          (expand-file-name "src/layout/side-window" project-root))
         (probe
          (expand-file-name
           "test/layout/herdr-layout-tty-probe.el"
           project-root))
         (expect-script
          (expand-file-name
           "test/layout/herdr-layout-expect.tcl"
           project-root))
         (expect (executable-find "expect"))
         (output-buffer (generate-new-buffer
                         " *Herdr layout TTY evidence*"))
         (emacs
          (expand-file-name invocation-name
                            invocation-directory))
         (emacs-arguments
          (list emacs "-Q" "-nw"
                "--init-directory" herdr-ghostel-test-state-directory
                "--eval" "(setq native-comp-jit-compilation nil)"
                "-L" layout-dir
                "-L" side-window-dir
                "-L" (file-name-directory (locate-library "alita-file-tree"))
                "-l" probe))
         (command
          (append
           (list expect expect-script)
           emacs-arguments))
         process output)
    (unwind-protect
        (progn
          (setq process
                (make-process
                 :name "herdr-layout-file-notify"
                 :buffer output-buffer
                 :command command
                 :connection-type 'pipe
                 :noquery t))
          (let ((deadline (+ (float-time) 12)))
            (while (and (process-live-p process)
                        (< (float-time) deadline))
              (accept-process-output process 0.1)))
          (should (eq (process-status process) 'exit))
          (with-current-buffer output-buffer
            (setq output
                  (buffer-substring-no-properties
                   (point-min) (point-max))))
          (ert-info (output)
            (should (= (process-exit-status process) 0)))
          (should (string-match-p
                   "FILE-NOTIFY PASS marker=present watch=valid"
                   output))
          (message "FILE-NOTIFY PASS marker=present watch=valid"))
      (when (process-live-p process)
        (delete-process process))
      (when (buffer-live-p output-buffer)
        (kill-buffer output-buffer)))))

;;; herdr-layout-tests.el ends here
