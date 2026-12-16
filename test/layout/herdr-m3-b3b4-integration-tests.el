;;; herdr-m3-b3b4-integration-tests.el --- Joint B3/B4 wiring ERT -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the joint Space/Tab projection, Pane Host rendering, no-Space-tab
;; policy and central-window round trip without a real Core.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)

(defun herdr-m3-b3b4-test--pane (machine space tab pane)
  "Return a projected Terminal Pane for the stable IDs."
  (let ((terminal-key
         (list :core-id machine :address pane)))
    (list :node-id pane
          :type 'block
          :pane-p t
          :display-p t
          :hidden nil
          :children nil
          :floating nil
          :space-key
          (list :machine-id machine :space-id space)
          :tab-key
          (list :machine-id machine :space-id space :tab-id tab)
          :pane-key
          (list :machine-id machine :space-id space
                :tab-id tab :pane-id pane)
          :pane-id pane
          :display-title pane
          :content-type 'terminal
          :terminal-address pane
          :terminal-key terminal-key
          :binding-status 'missing)))

(defun herdr-m3-b3b4-test--tab (machine space tab panes)
  "Return a projected Tab containing PANES."
  (let* ((children
          (mapcar
           (lambda (pane)
             (herdr-m3-b3b4-test--pane
              machine space tab pane))
           panes))
         (root
          (if (= 1 (length children))
              (car children)
            (list :node-id tab
                  :type 'row
                  :pane-p nil
                  :display-p t
                  :hidden nil
                  :children children
                  :floating nil
                  :size nil))))
    (list :tab-key
          (list :machine-id machine :space-id space :tab-id tab)
          :tab-id tab
          :name tab
          :panes children
          :display-panes children
          :pane-count (length children)
          :terminal-count (length children)
          :agent-count 0
          :root root)))

(defun herdr-m3-b3b4-test--projection ()
  "Return a two-Space joint Session/Layout projection."
  (let* ((machine "core-test")
         (space-a
          (herdr-layout-space-key machine "space-a"))
         (space-b
          (herdr-layout-space-key machine "space-b"))
         (tab-a
          (herdr-m3-b3b4-test--tab
           machine "space-a" "tab-a" '("a1")))
         (tab-b
          (herdr-m3-b3b4-test--tab
           machine "space-b" "tab-b" '("b1" "b2")))
         (pane-projection
          (list
           :spaces
           (list
            (list :space-key space-a
                  :name "A"
                  :folder "/a"
                  :tab-count 1
                  :agent-count 0
                  :tabs (list tab-a))
            (list :space-key space-b
                  :name "B"
                  :folder "/b"
                  :tab-count 1
                  :agent-count 0
                  :tabs (list tab-b)))
           :agents nil
           :agent-paths nil)))
    (list
     :projection-version 1
     :routing
     (list :connection-generation 1
           :subscription-epoch 1
           :seq 10
           :state 'ready)
     :documents nil
     :terminals nil
     :agents nil
     :pane-projection pane-projection)))

(defmacro herdr-m3-b3b4-test--with-layout (&rest body)
  "Run BODY with LAYOUT, FRAME and PROJECTION bound."
  (declare (indent 0) (debug t))
  `(let* ((frame (selected-frame))
          (configuration (current-window-configuration))
          (layout (herdr-layout-create 'herdr-m3-b3b4-test))
          (projection (herdr-m3-b3b4-test--projection)))
     (unwind-protect
         (progn
           (delete-other-windows)
           (herdr-layout-activate-frame layout frame)
           (herdr-layout-sync-projection layout projection)
           ,@body)
       (when (frame-live-p frame)
         (ignore-errors
           (herdr-layout-pane-host-reset-frame frame))
         (ignore-errors
           (herdr-layout-deactivate-frame frame)))
       (set-window-configuration configuration)
       (dolist (buffer (buffer-list))
         (with-current-buffer buffer
           (when (eq herdr-layout-pane-host-placeholder-role
                     'placeholder)
             (kill-buffer buffer)))))))

(ert-deftest herdr-m3-b3b4-projection-selects-all-spaces-without-tabs ()
  "Projection selects the first Space and creates no Herdr Space Tab."
  (herdr-m3-b3b4-test--with-layout
    (let* ((view (herdr-layout-frame-view layout frame))
           (space-key
            (herdr-layout-frame-view-active-space view))
           (tab-key
            (herdr-layout-frame-view-active-tab-key
             view space-key))
           (state (herdr-layout--state layout))
           (engine
            (gethash frame
                     (herdr-layout-ui-space-states state))))
      (should
       (equal "space-a" (plist-get space-key :space-id)))
      (should (equal "tab-a" (plist-get tab-key :tab-id)))
      (should (= 2
                 (length
                  (herdr-layout-space-state-space-keys engine))))
      (herdr-layout-remove-space-tabs frame)
      (should-not
       (herdr-layout-space-tab-entries frame)))))

(ert-deftest herdr-m3-b3b4-pane-projection-keeps-tabs-isolated ()
  "Projecting a later multi-Pane Tab cannot mutate an earlier Tab's Panes."
  (let* ((machine "proj-machine")
         (leaf
          (lambda (id)
            (list :id id :type 'block
                  :content (list :type 'terminal :terminal id)
                  :children nil :floating nil)))
         (tab-one
          (list :id "one" :name "one" :root (funcall leaf "p1")))
         (tab-two
          (list :id "two" :name "two"
                :root
                (list :id "root" :type 'row
                      :children
                      (list (funcall leaf "p2")
                            (list :id "col" :type 'column
                                  :children
                                  (list (funcall leaf "p3")
                                        (funcall leaf "p4")))))))
         (document
          (list :machine-id machine :name "herdr-app"
                :status 'ready :version 1
                :shared-model
                (list :spaces
                      (list
                       (list :id "space" :name "Space"
                             :folder "/tmp"
                             :tabs (list tab-one tab-two))))))
         (projection
          (herdr-session-pane-projection-build
           (list document) nil nil))
         (tabs
          (plist-get
           (car (plist-get projection :spaces))
           :tabs)))
    (should
     (equal '("p1")
            (mapcar (lambda (pane) (plist-get pane :pane-id))
                    (plist-get (nth 0 tabs) :panes))))
    (should
     (equal '("p2" "p3" "p4")
            (mapcar (lambda (pane) (plist-get pane :pane-id))
                    (plist-get (nth 1 tabs) :panes))))))

(ert-deftest herdr-m3-b3b4-space-switch-round-trips-pane-host ()
  "A one-Pane Space and two-Pane Space restore their window trees."
  (herdr-m3-b3b4-test--with-layout
    (let* ((view (herdr-layout-frame-view layout frame))
           (a-space
            (herdr-layout-frame-view-active-space view))
           (a-tab
            (herdr-layout-frame-view-active-tab-key
             view a-space))
           (b-space
            (herdr-layout-space-key "core-test" "space-b"))
           (b-tab
            (herdr-layout-tab-key
             "core-test" "space-b" "tab-b")))
      (herdr-layout-sync-pane-host layout frame)
      (should (= 1
                 (length
                  (herdr-layout-pane-host-windows frame))))
      (herdr-layout-perform-b3b4-switch
       layout frame b-space b-tab)
      (should (= 2
                 (length
                  (herdr-layout-pane-host-windows frame))))
      (herdr-layout-perform-b3b4-switch
       layout frame a-space a-tab)
      (should (= 1
                 (length
                  (herdr-layout-pane-host-windows frame)))))))

(ert-deftest herdr-m3-b3b4-single-window-space-is-capturable ()
  "A live central leaf is capturable when it is also the frame root."
  (let ((frame (selected-frame))
        (configuration (current-window-configuration))
        (engine nil))
    (unwind-protect
        (progn
          (delete-other-windows)
          (setq engine (herdr-layout-space-state-create frame))
          (let ((space
                 (herdr-layout-space-key "core-test" "single"))
                (tab
                 (herdr-layout-tab-key
                  "core-test" "single" "tab")))
            (herdr-layout-space-state-create-space
             engine space "single" "/tmp")
            (should
             (herdr-layout-space-state-capture-tab
              engine frame space tab))
            (should
             (herdr-layout-space-state-tab-workspace
              engine space tab))))
      (when engine
        (herdr-layout-space-state-cleanup engine))
      (set-window-configuration configuration))))

(ert-deftest herdr-m3-b3b4-restores-user-tab-bar-setting ()
  "Temporary legacy Space Tab adoption does not keep tab-bar forced on."
  (when (fboundp 'tab-bar-mode)
    (let ((frame (selected-frame))
          (layout (herdr-layout-create 'tab-bar-setting)))
      (unwind-protect
          (progn
            (tab-bar-mode -1)
            (herdr-layout-activate-frame layout frame)
            (should tab-bar-mode)
            (herdr-layout--remove-legacy-space-tabs)
            (should-not tab-bar-mode))
        (ignore-errors
          (herdr-layout-deactivate-frame frame))
        (tab-bar-mode -1)))))

(ert-deftest herdr-m3-b3b4-passive-sync-preserves-file-and-minibuffer-focus ()
  "Passive Pane Host sync never steals focus from a file or the minibuffer."
  (herdr-m3-b3b4-test--with-layout
    (let* ((selected (frame-selected-window frame))
           (pane-key
            (herdr-layout-pane-host-window-pane-key selected))
           (user (generate-new-buffer " *b3b4-user-file*"))
           (user-window (split-window selected nil 'right)))
      (unwind-protect
          (progn
            (set-window-dedicated-p user-window nil)
            (set-window-buffer user-window user)
            (select-window user-window)
            ;; A remembered Pane focus must not make passive rendering
            ;; select that Pane behind the user's back.
            (let* ((copy
                    (herdr-layout--copy-state
                     (herdr-layout--state layout)))
                   (copy-view
                    (herdr-layout--frame-view copy frame)))
              (setf (herdr-layout-frame-view-focused-pane copy-view)
                    (copy-tree pane-key t)
                    (herdr-layout-state layout) copy))
            (herdr-layout-sync-pane-host layout frame)
            (should (eq user-window (frame-selected-window frame)))
            (should (eq user (window-buffer user-window)))
            ;; M-x selects the minibuffer window; a passive document/focus
            ;; refresh must leave it selected.
            (select-window (minibuffer-window frame))
            (herdr-layout-sync-pane-host layout frame)
            (should (eq (minibuffer-window frame)
                        (frame-selected-window frame))))
        (when (window-live-p user-window)
          (select-window user-window))
        (when (buffer-live-p user)
          (kill-buffer user))))))

(ert-deftest herdr-m3-b3b4-side-window-pane-intent-selects-pane ()
  "A Side Window Pane hit reaches the same explicit selection reducer."
  (herdr-m3-b3b4-test--with-layout
    (let* ((b-space
            (herdr-layout-space-key "core-test" "space-b"))
           (b-tab
            (herdr-layout-tab-key
             "core-test" "space-b" "tab-b"))
           (target
            (herdr-layout-pane-key
             "core-test" "space-b" "tab-b" "b2"))
           (event
            (list :payload
                  (list :kind 'pane
                        :key target
                        :pane-key target
                        :space-key b-space
                        :tab-key b-tab
                        :frame frame)))
           (result
            (herdr-layout--apply-interaction-intent
             layout (herdr-layout--state layout) event)))
      (should
       (equal target
              (plist-get
               (herdr-layout-ui-last-transition (car result))
               :pane-key)))
      (herdr-layout-perform-b3b4-switch
       layout frame b-space b-tab target)
      (should
       (equal target
              (herdr-layout-pane-host-focused-pane-key frame)))
      (should
       (equal target
              (herdr-layout-frame-view-focused-pane
               (herdr-layout-frame-view layout frame)))))))

(ert-deftest herdr-m3-b3b4-explicit-pane-intent-selects-pane ()
  "Only an explicit Pane selection intent selects a Pane Host window."
  (herdr-m3-b3b4-test--with-layout
    (let* ((b-space
            (herdr-layout-space-key "core-test" "space-b"))
           (b-tab
            (herdr-layout-tab-key
             "core-test" "space-b" "tab-b"))
           (target
            (herdr-layout-pane-key
             "core-test" "space-b" "tab-b" "b2")))
      (herdr-layout-perform-b3b4-switch
       layout frame b-space b-tab target)
      (should
       (equal target
              (herdr-layout-pane-host-focused-pane-key frame)))
      (should
       (equal target
              (herdr-layout-frame-view-focused-pane
               (herdr-layout-frame-view layout frame)))))))

(ert-deftest herdr-m3-b3b4-visible-terminal-keys-are-not-requests ()
  "Visible Terminal state survives a render whose attach requests are empty."
  (herdr-m3-b3b4-test--with-layout
    (let* ((first (herdr-layout-sync-pane-host layout frame))
           (terminal-key
            (plist-get (car (plist-get first :requests))
                       :terminal-key))
           (live (generate-new-buffer " *b3b4-live-terminal*")))
      (unwind-protect
          (progn
            (should terminal-key)
            (should (equal (list terminal-key)
                           (plist-get first
                                      :visible-terminal-keys)))
            ;; Make the resolver return a live Terminal buffer.  The next
            ;; passive render has no attach request but the same visibility.
            (let* ((copy
                    (herdr-layout--copy-state
                     (herdr-layout--state layout)))
                   (terminals (herdr-layout-ui-terminals copy)))
              (puthash
               (plist-get terminal-key :address)
               (list :terminal-key (copy-tree terminal-key t)
                     :buffer live)
               terminals)
              (setf (herdr-layout-state layout) copy))
            (let ((second
                   (herdr-layout-sync-pane-host layout frame)))
              (should-not (plist-get second :requests))
              (should
               (equal (list terminal-key)
                      (plist-get second :visible-terminal-keys)))))
        (when (buffer-live-p live)
          (kill-buffer live))))))

(provide 'herdr-m3-b3b4-integration-tests)
;;; herdr-m3-b3b4-integration-tests.el ends here
