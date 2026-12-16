;;; herdr-m3-b2-side-window-tests.el --- M3-B2 Side Window contracts -*- lexical-binding: t; -*-

;;; Commentary:

;; Frozen M3-B2 coverage for the per-frame right-side Herdr window.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-commands)
(require 'herdr-layout)
(require 'herdr-test-helper)

(defconst herdr-m3-b2--context
  '(:connection-generation 1 :subscription-epoch 1))

(defun herdr-m3-b2--event (event-id type source payload)
  "Return a Layout control EVENT."
  (list :event-id event-id
        :type type
        :source source
        :session-id 's1
        :payload payload
        :context herdr-m3-b2--context))

(defun herdr-m3-b2--notification (event-id type data)
  "Return a Session notification EVENT."
  (herdr-m3-b2--event
   event-id 'session/notification 'session
   (list :notification-type type :data data)))

(defun herdr-m3-b2--commit (layout event)
  "Submit and commit EVENT to LAYOUT."
  (let ((result (herdr-layout-submit-event layout event)))
    (herdr-layout--commit-result layout result)
    result))

(defun herdr-m3-b2--root ()
  "Return a normalized root containing one terminal."
  (list :id "root"
        :type 'row
        :content nil
        :children nil
        :pane-p nil
        :raw nil
        :unknown nil))

(defun herdr-m3-b2--space (id name &optional terminal)
  "Return normalized Space ID named NAME."
  (list :id id
        :name name
        :folder (format "/tmp/%s" id)
        :tabs
        (list
         (list :id (concat id "-tab")
               :name "main"
               :root
               (list :id "root"
                     :type 'row
                     :content nil
                     :children
                     (and terminal
                          (list
                           (list :id "p1"
                                 :type 'block
                                 :content
                                 (list :type 'terminal
                                       :terminal terminal)
                                 :children nil)))
                     :pane-p nil
                     :raw nil
                     :unknown nil)
               :raw nil
               :unknown nil))
        :raw nil
        :unknown nil))

(defun herdr-m3-b2--loaded (layout event-id spaces &optional seq)
  "Commit an authoritative loaded document containing SPACES."
  (let ((seq (or seq 1)))
    (herdr-m3-b2--commit
     layout
     (herdr-m3-b2--notification
      event-id 'session-document-loaded
      (list :machine nil
            :machine-id "core-b2"
            :name "herdr-app"
            :status 'ready
            :version seq
            :dirty nil
            :loading nil
            :error nil
            :seq seq
            :shared-model
            (list :schema 'herdr-app-document
                  :raw-value '(("spaces" . []))
                  :spaces (copy-tree spaces t)
                  :unknown nil))))))

(defun herdr-m3-b2--space-tabs (frame)
  "Return FRAME's Space tabs."
  (cl-remove-if-not
   #'herdr-layout-tab-space-p
   (herdr-layout--tab-bar-entries frame)))

(defun herdr-m3-b2--ordinary-tab (frame)
  "Return FRAME's first ordinary tab."
  (cl-find-if
   (lambda (tab)
     (not (herdr-layout-tab-space-p tab)))
   (herdr-layout--tab-bar-entries frame)))

(defun herdr-m3-b2--side-window (frame)
  "Return FRAME's Herdr side window."
  (cl-find-if
   (lambda (window)
     (eq (window-parameter window 'window-side) 'right))
   (window-list frame 'no-minibuf)))

(defun herdr-m3-b2--with-app (body)
  "Run BODY with an active Layout and single Space."
  (let* ((app (herdr-app-start 'b2 'b2-layout))
         (layout (herdr-app-layout app))
         (frame (selected-frame)))
    (unwind-protect
        (progn
          (tab-bar-mode 1)
          (when (null (frame-parameter frame 'tabs))
            (tab-bar-tabs frame))
          (herdr-m3-b2--loaded
           layout 1
           (list (herdr-m3-b2--space
                  "s1" "Alpha" "term-alpha")))
          (funcall body app layout frame))
      (ignore-errors (herdr-app-stop))
      (ignore-errors (tab-bar-mode -1))
      (set-frame-parameter frame 'tabs nil))))

(defun herdr-m3-b2--agent (address title status)
  "Return an Agent projection for ADDRESS."
  (list :key address
        :terminal-address address
        :status status
        :status-word status
        :status-ms 1
        :turn 1
        :turn-state 'working
        :labels nil
        :title title
        :cwd "/tmp"
        :terminal-state 'live))

(ert-deftest herdr-m3-b2-view-model-filters-current-space ()
  "The model contains current Space Tabs and matching Agents only."
  (let* ((space-key
          (herdr-layout-space-key "core-b2" "s1"))
         (entry
          (list :machine-id "core-b2"
                :space-id "s1"
                :name "Alpha"
                :folder "/tmp/alpha"
                :tabs
                (list
                 (list :tab-id "t1" :name "main"
                       :panes
                       (list (list :key "p1"
                                   :content
                                   (list :type 'terminal
                                         :terminal "term-alpha"))))
                 (list :tab-id "t2" :name "dev"
                       :panes nil))))
         (active-tab
          (herdr-layout-tab-key "core-b2" "s1" "t2"))
         (agents
          (list
           (herdr-m3-b2--agent "term-alpha" "Build" "working")
           (herdr-m3-b2--agent "term-other" "Other" "idle")))
         (model
          (herdr-layout-side-window-view-model
           space-key entry active-tab agents)))
    (should (equal "Alpha" (plist-get model :space-name)))
    (should (equal active-tab (plist-get model :active-tab-key)))
    (should (= 2 (length (plist-get model :tabs))))
    (should (equal '("main" "dev")
                   (mapcar (lambda (tab) (plist-get tab :name))
                           (plist-get model :tabs))))
    (should-not
     (plist-get (car (plist-get model :tabs)) :active))
    (should
     (plist-get (cadr (plist-get model :tabs)) :active))
    (should (= 1 (length (plist-get model :agents))))
    (should (equal "term-alpha"
                   (plist-get
                    (car (plist-get model :agents))
                    :terminal-address)))))

(ert-deftest herdr-m3-b2-render-is-read-only ()
  "Rendering produces a read-only visible summary."
  (let* ((model
          (list :space-key
                (herdr-layout-space-key "core-b2" "s1")
                :space-name "Alpha"
                :active-tab-key nil
                :tabs
                (list (list :tab-key "tab-key"
                            :name "main"
                            :active t))
                :agents
                (list (herdr-m3-b2--agent
                       "term-alpha" "Build" "working"))))
         (buffer (generate-new-buffer " *herdr-b2-render*")))
    (unwind-protect
        (progn
          (herdr-layout-side-window-render buffer model)
          (with-current-buffer buffer
            (should (equal "Alpha"
                           (buffer-substring-no-properties
                            (point-min) (line-end-position))))
            (should (string-match-p "main" (buffer-string)))
            (should (string-match-p "Build" (buffer-string)))
            (should (string-match-p "working" (buffer-string)))
            (should buffer-read-only)))
      (kill-buffer buffer))))

(ert-deftest herdr-m3-b2-space-tab-shows-right-side-window ()
  "Selecting a Space Tab displays one right-side window without focus theft."
  (herdr-m3-b2--with-app
   (lambda (_app layout frame)
     (let* ((focused (selected-window))
            (space-tab (car (herdr-m3-b2--space-tabs frame)))
            (space-index
             (herdr-layout--tab-index space-tab frame)))
       (tab-bar-select-tab space-index)
       (herdr-layout-side-window-sync-frame layout frame)
       (let ((side (herdr-m3-b2--side-window frame)))
         (should side)
         (should (eq focused (selected-window)))
         (should (= 1
                    (length
                     (cl-remove-if-not
                      (lambda (window)
                        (eq (window-parameter
                             window 'window-side)
                            'right))
                      (window-list frame 'no-minibuf))))))))))

(ert-deftest herdr-m3-b2-ordinary-tab-hides-without-manual-state ()
  "An ordinary Tab hides the window but does not become manual-hidden."
  (herdr-m3-b2--with-app
   (lambda (_app layout frame)
     (let* ((space-tab (car (herdr-m3-b2--space-tabs frame)))
            (space-index (herdr-layout--tab-index space-tab frame))
            (ordinary (herdr-m3-b2--ordinary-tab frame))
            (ordinary-index
             (herdr-layout--tab-index ordinary frame))
            (view (herdr-layout-frame-view layout frame)))
       (tab-bar-select-tab space-index)
       (herdr-layout-side-window-sync-frame layout frame)
       (should (herdr-m3-b2--side-window frame))
       (tab-bar-select-tab ordinary-index)
       (herdr-layout-side-window-sync-frame layout frame)
       (should-not (herdr-m3-b2--side-window frame))
       (should-not
        (plist-get
         (herdr-layout-frame-view-side-window view)
         :manual-hidden))
       (tab-bar-select-tab space-index)
       (herdr-layout-side-window-sync-frame layout frame)
       (should (herdr-m3-b2--side-window frame))))))

(ert-deftest herdr-m3-b2-manual-hidden-survives-tab-switch ()
  "Manual hidden state survives ordinary and Space Tab changes."
  (herdr-m3-b2--with-app
   (lambda (_app layout frame)
     (let* ((space-tab (car (herdr-m3-b2--space-tabs frame)))
            (space-index (herdr-layout--tab-index space-tab frame))
            (ordinary (herdr-m3-b2--ordinary-tab frame))
            (ordinary-index
             (herdr-layout--tab-index ordinary frame))
            (view (herdr-layout-frame-view layout frame)))
       (tab-bar-select-tab space-index)
       (herdr-layout-side-window-sync-frame layout frame)
       (herdr-layout-side-window-toggle layout frame)
       (should-not (herdr-m3-b2--side-window frame))
       (should
        (plist-get
         (herdr-layout-frame-view-side-window view)
         :manual-hidden))
       (tab-bar-select-tab ordinary-index)
       (herdr-layout-side-window-sync-frame layout frame)
       (tab-bar-select-tab space-index)
       (herdr-layout-side-window-sync-frame layout frame)
       (should-not (herdr-m3-b2--side-window frame))
       (herdr-layout-side-window-toggle layout frame)
       (should (herdr-m3-b2--side-window frame))
       (should-not
        (plist-get
         (herdr-layout-frame-view-side-window view)
         :manual-hidden))))))

(ert-deftest herdr-m3-b2-toggle-command-is-registered ()
  "The toggle command exists and routes through the Commands layer."
  (should (commandp 'alita-herdr-sidebar-toggle))
  (let ((entry
         (herdr-commands-registry-entry
          'herdr-side-window-toggle)))
    (should
     (eq 'commands/side-window-toggle
         (plist-get entry :effect-handler)))))

(ert-deftest herdr-m3-b2-stop-clears-side-window-only ()
  "Stopping clears the Side Window and buffer but leaves ordinary Tab."
  (let ((buffer nil)
        (ordinary nil))
    (herdr-m3-b2--with-app
     (lambda (app layout frame)
       (let* ((space-tab (car (herdr-m3-b2--space-tabs frame)))
              (space-index
               (herdr-layout--tab-index space-tab frame)))
         (setq ordinary (herdr-m3-b2--ordinary-tab frame))
         (tab-bar-select-tab space-index)
         (herdr-layout-side-window-sync-frame layout frame)
         (when-let* ((window (herdr-m3-b2--side-window frame)))
           (setq buffer (window-buffer window)))
         (should (buffer-live-p buffer))
         (herdr-app-stop)
         (should-not (buffer-live-p buffer))
         (should
          (cl-find-if
           (lambda (tab) (eq tab ordinary))
           (herdr-layout--tab-bar-entries frame)))
         (should-not (herdr-m3-b2--side-window frame))
         (setq app nil)
         (ignore app layout))))))

(provide 'herdr-m3-b2-side-window-tests)
;;; herdr-m3-b2-side-window-tests.el ends here
