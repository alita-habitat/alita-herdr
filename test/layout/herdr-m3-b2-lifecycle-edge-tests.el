;;; herdr-m3-b2-lifecycle-edge-tests.el --- Side Window lifecycle edges -*- lexical-binding: t; -*-

;;; Commentary:

;; Lifecycle edge coverage uses explicit renderer stubs until the parallel
;; renderer branch is merged.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-app)
(require 'herdr-commands)
(require 'herdr-layout)
(require 'herdr-test-helper)

(declare-function herdr-layout-side-window-view-model
                  "herdr-layout-frame-view"
                  (space-key space-entry active-tab-key agents))
(declare-function herdr-layout-side-window-render
                  "herdr-layout-frame-view"
                  (buffer model))

;; The renderer branch owns the real definitions.  These compile-time
;; fallbacks keep the frozen renderer-dependent test file byte-compilable
;; before that branch is merged; every edge test overrides them locally.
(eval-when-compile
  (unless (fboundp 'herdr-layout-side-window-view-model)
    (defun herdr-layout-side-window-view-model (&rest _arguments)
      nil))
  (unless (fboundp 'herdr-layout-side-window-render)
    (defun herdr-layout-side-window-render (&rest _arguments)
      nil)))

(defconst herdr-m3-b2-edge--context
  '(:connection-generation 1 :subscription-epoch 1))

(defmacro herdr-m3-b2-edge--with-renderer (&rest body)
  "Run BODY with deterministic Side Window renderer stubs."
  (declare (indent 0) (debug t))
  `(let ((renderer-calls 0)
         (renderer-model nil))
     (cl-letf
         (((symbol-function
            'herdr-layout-side-window-view-model)
           (lambda (space-key entry active-tab-key agents)
             (list
              :space-key space-key
              :space-name (plist-get entry :name)
              :active-tab-key active-tab-key
              :tabs
              (mapcar
               (lambda (tab)
                 (list :tab-key
                       (herdr-layout-tab-key
                        (plist-get entry :machine-id)
                        (plist-get entry :space-id)
                        (plist-get tab :tab-id))
                       :name (plist-get tab :name)
                       :active nil))
               (plist-get entry :tabs))
              :agents (copy-tree agents t))))
          ((symbol-function
            'herdr-layout-side-window-render)
           (lambda (buffer model)
             (setq renderer-calls (1+ renderer-calls)
                   renderer-model model)
             (with-current-buffer buffer
               (let ((inhibit-read-only t))
                 (erase-buffer)
                 (insert
                  (or (plist-get model :space-name)
                      "Herdr Side Window")))))))
       (ignore renderer-calls renderer-model)
       ,@body)))

(defun herdr-m3-b2-edge--space (id name)
  "Return a normalized Space ID named NAME with one Terminal."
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
                     (list
                      (list :id "p1"
                            :type 'block
                            :content
                            (list :type 'terminal
                                  :terminal
                                  (format "term-%s" id))
                            :children nil))
                     :pane-p nil
                     :raw nil
                     :unknown nil)
               :raw nil
               :unknown nil))
        :raw nil
        :unknown nil))

(defun herdr-m3-b2-edge--loaded
    (layout event-id &optional spaces)
  "Commit an authoritative loaded document to LAYOUT at EVENT-ID.
SPACES defaults to one test Space."
  (let ((event
         (list
          :event-id event-id
          :type 'session/notification
          :source 'session
          :session-id 'edge-session
          :context herdr-m3-b2-edge--context
          :payload
          (list
           :notification-type 'session-document-loaded
           :data
           (list :machine nil
                 :machine-id "core-edge"
                 :name "herdr-app"
                 :status 'ready
                 :version event-id
                 :dirty nil
                 :loading nil
                 :error nil
                 :seq event-id
                 :shared-model
                 (list
                  :schema 'herdr-app-document
                  :raw-value '(("spaces" . []))
                  :spaces
                  (or spaces
                      (list
                       (herdr-m3-b2-edge--space
                        "s1" "Edge Space")))
                  :unknown nil))))))
    (herdr-layout--commit-result
     layout (herdr-layout-submit-event layout event))))

(defun herdr-m3-b2-edge--space-tabs (frame)
  "Return FRAME's Space tabs."
  (cl-remove-if-not
   #'herdr-layout-tab-space-p
   (herdr-layout--tab-bar-entries frame)))

(defun herdr-m3-b2-edge--ordinary-tab (frame)
  "Return FRAME's first ordinary tab."
  (cl-find-if
   (lambda (tab)
     (not (herdr-layout-tab-space-p tab)))
   (herdr-layout--tab-bar-entries frame)))

(defun herdr-m3-b2-edge--side-windows (frame)
  "Return FRAME's right Side Windows."
  (cl-remove-if-not
   (lambda (window)
     (eq (window-parameter window 'window-side) 'right))
   (window-list frame 'no-minibuf)))

(defun herdr-m3-b2-edge--with-app (body)
  "Run BODY with an active App, Layout and one loaded Space."
  (let* ((app
          (herdr-app-start
           'edge-session 'edge-layout))
         (layout (herdr-app-layout app))
         (frame (selected-frame)))
    (unwind-protect
        (progn
          (tab-bar-mode 1)
          (when (null (frame-parameter frame 'tabs))
            (tab-bar-tabs frame))
          (herdr-m3-b2-edge--loaded layout 1)
          (funcall body app layout frame))
      (ignore-errors (herdr-app-stop))
      (ignore-errors (tab-bar-mode -1))
      (set-frame-parameter frame 'tabs nil))))

(ert-deftest herdr-m3-b2-edge-show-preserves-focus ()
  "Showing the Side Window keeps the selected window unchanged."
  (herdr-m3-b2-edge--with-renderer
   (herdr-m3-b2-edge--with-app
     (lambda (_app layout frame)
       (let ((focused (selected-window))
             (space-tab
              (car (herdr-m3-b2-edge--space-tabs frame))))
         (tab-bar-select-tab
          (herdr-layout--tab-index space-tab frame))
         (herdr-layout-side-window-sync-frame layout frame)
         (should (eq focused (selected-window)))
         (should (= 1
                    (length
                     (herdr-m3-b2-edge--side-windows frame))))
         (should (> renderer-calls 0)))))))

(ert-deftest herdr-m3-b2-edge-repeated-sync-is-idempotent ()
  "Repeated synchronization reuses one buffer and one Side Window."
  (herdr-m3-b2-edge--with-renderer
   (herdr-m3-b2-edge--with-app
     (lambda (_app layout frame)
       (let* ((space-tab
               (car (herdr-m3-b2-edge--space-tabs frame))))
         (tab-bar-select-tab
          (herdr-layout--tab-index space-tab frame))
         (herdr-layout-side-window-sync-frame layout frame)
         (let* ((first-window
                 (car
                  (herdr-m3-b2-edge--side-windows frame)))
                (first-buffer (window-buffer first-window)))
           (herdr-layout-side-window-sync-frame layout frame)
           (herdr-layout-side-window-sync-frame layout frame)
           (let ((windows
                  (herdr-m3-b2-edge--side-windows frame)))
             (should (= 1 (length windows)))
             (should (eq first-window (car windows)))
             (should (eq first-buffer
                         (window-buffer (car windows))))
             (should (eq (buffer-local-value
                          'herdr-layout-buffer-role
                          first-buffer)
                         'side-window)))))))))

(ert-deftest herdr-m3-b2-edge-manual-hidden-survives-switches ()
  "Ordinary and Space tab switches preserve the manual hide choice."
  (herdr-m3-b2-edge--with-renderer
   (herdr-m3-b2-edge--with-app
     (lambda (_app layout frame)
       (let* ((space-tab
               (car (herdr-m3-b2-edge--space-tabs frame)))
              (ordinary
               (herdr-m3-b2-edge--ordinary-tab frame))
              (view
               (herdr-layout-frame-view layout frame)))
         (tab-bar-select-tab
          (herdr-layout--tab-index space-tab frame))
         (herdr-layout-side-window-sync-frame layout frame)
         (herdr-layout-side-window-toggle layout frame)
         (should-not
          (herdr-m3-b2-edge--side-windows frame))
         (should
          (plist-get
           (herdr-layout-frame-view-side-window view)
           :manual-hidden))
         (tab-bar-select-tab
          (herdr-layout--tab-index ordinary frame))
         (herdr-layout-side-window-refresh layout frame)
         (should-not
          (herdr-m3-b2-edge--side-windows frame))
         (should
          (plist-get
           (herdr-layout-frame-view-side-window view)
           :manual-hidden))
         (tab-bar-select-tab
          (herdr-layout--tab-index space-tab frame))
         (herdr-layout-side-window-sync-frame layout frame)
         (should-not
          (herdr-m3-b2-edge--side-windows frame))
         (should
          (plist-get
           (herdr-layout-frame-view-side-window view)
           :manual-hidden))
         (herdr-layout-side-window-toggle layout frame)
         (should
          (herdr-m3-b2-edge--side-windows frame))
         (should-not
          (plist-get
           (herdr-layout-frame-view-side-window view)
           :manual-hidden)))))))

(ert-deftest herdr-m3-b2-edge-stop-clears-only-side-resources ()
  "Stopping kills the dedicated buffer and leaves ordinary tabs alone."
  (herdr-m3-b2-edge--with-renderer
   (herdr-m3-b2-edge--with-app
     (lambda (app layout frame)
       (let ((space-tab
              (car (herdr-m3-b2-edge--space-tabs frame)))
             ordinary
             side-buffer)
         (setq ordinary
               (herdr-m3-b2-edge--ordinary-tab frame))
         (tab-bar-select-tab
          (herdr-layout--tab-index space-tab frame))
         (herdr-layout-side-window-sync-frame layout frame)
         (setq side-buffer
               (window-buffer
                (car
                 (herdr-m3-b2-edge--side-windows frame))))
         (should (buffer-live-p side-buffer))
         (herdr-app-stop)
         (should-not (buffer-live-p side-buffer))
         (should-not
          (herdr-m3-b2-edge--side-windows frame))
         (should
          (memq ordinary
                (herdr-layout--tab-bar-entries frame)))
         (ignore app layout))))))

(ert-deftest herdr-m3-b2-edge-fixed-width-across-toggle-and-space-tabs ()
  "The Side Window stays 26 columns across toggle and Space Tab switches."
  (herdr-m3-b2-edge--with-renderer
   (herdr-m3-b2-edge--with-app
     (lambda (_app layout frame)
       (herdr-m3-b2-edge--loaded
        layout 2
        (list
         (herdr-m3-b2-edge--space "s1" "First")
         (herdr-m3-b2-edge--space "s2" "Second")))
       (let* ((space-tabs
               (herdr-m3-b2-edge--space-tabs frame))
              (first-tab
               (cl-find-if
                (lambda (tab)
                  (equal
                   (herdr-layout-space-key "core-edge" "s1")
                   (herdr-layout-tab-space-key tab)))
                space-tabs))
              (second-tab
               (cl-find-if
                (lambda (tab)
                  (equal
                   (herdr-layout-space-key "core-edge" "s2")
                   (herdr-layout-tab-space-key tab)))
                space-tabs)))
         (tab-bar-select-tab
          (herdr-layout--tab-index first-tab frame))
         (herdr-layout-side-window-sync-frame layout frame)
         (should
          (= herdr-layout-side-window-width
             (window-total-width
              (car
               (herdr-m3-b2-edge--side-windows frame)))))
         (herdr-layout-side-window-toggle layout frame)
         (herdr-layout-side-window-toggle layout frame)
         (should
          (= herdr-layout-side-window-width
             (window-total-width
              (car
               (herdr-m3-b2-edge--side-windows frame)))))
         (tab-bar-select-tab
          (herdr-layout--tab-index second-tab frame))
         (herdr-layout-side-window-sync-frame layout frame)
         (should
          (= herdr-layout-side-window-width
             (window-total-width
              (car
               (herdr-m3-b2-edge--side-windows frame)))))
         (tab-bar-select-tab
          (herdr-layout--tab-index first-tab frame))
         (herdr-layout-side-window-sync-frame layout frame)
         (should
          (= herdr-layout-side-window-width
             (window-total-width
              (car
               (herdr-m3-b2-edge--side-windows frame))))))))))

(provide 'herdr-m3-b2-lifecycle-edge-tests)
;;; herdr-m3-b2-lifecycle-edge-tests.el ends here
