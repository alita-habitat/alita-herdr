;;; herdr-m3-b2-active-tab-tests.el --- M3-B2 active Herdr Tab regression -*- lexical-binding: t; -*-

;;; Commentary:

;; Regression coverage for frame-local active Herdr Tab adoption and
;; fallback after authoritative document loads.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)

(defconst herdr-m3-b2-active--context
  '(:connection-generation 1 :subscription-epoch 1))

(defun herdr-m3-b2-active--event (event-id type payload)
  "Return a Layout control EVENT."
  (list :event-id event-id
        :type type
        :source 'session
        :session-id 'active-tab-session
        :payload payload
        :context herdr-m3-b2-active--context))

(defun herdr-m3-b2-active--notification (event-id type data)
  "Return a Session notification EVENT."
  (herdr-m3-b2-active--event
   event-id 'session/notification
   (list :notification-type type :data data)))

(defun herdr-m3-b2-active--commit (layout event)
  "Submit and commit EVENT to LAYOUT."
  (let ((result (herdr-layout-submit-event layout event)))
    (herdr-layout--commit-result layout result)
    result))

(defun herdr-m3-b2-active--tab (id name)
  "Return a normalized Herdr Tab ID named NAME."
  (list :id id
        :name name
        :root
        (list :id (concat id "-root")
              :type 'row
              :content nil
              :children nil
              :pane-p nil
              :raw nil
              :unknown nil)
        :raw nil
        :unknown nil))

(defun herdr-m3-b2-active--space (id tabs)
  "Return normalized Space ID containing TABS."
  (list :id id
        :name (format "Space %s" id)
        :folder (format "/tmp/%s" id)
        :tabs (copy-tree tabs t)
        :raw nil
        :unknown nil))

(defun herdr-m3-b2-active--loaded
    (layout event-id version spaces)
  "Commit an authoritative loaded document to LAYOUT."
  (herdr-m3-b2-active--commit
   layout
   (herdr-m3-b2-active--notification
    event-id 'session-document-loaded
    (list :machine nil
          :machine-id "core-active"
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
                :unknown nil)))))

(defun herdr-m3-b2-active--space-key ()
  "Return the test Space key."
  (herdr-layout-space-key "core-active" "s1"))

(defun herdr-m3-b2-active--tab-key (tab-id)
  "Return the test Herdr Tab key for TAB-ID."
  (herdr-layout-tab-key "core-active" "s1" tab-id))

(defun herdr-m3-b2-active--active-tab-key (layout frame)
  "Return LAYOUT's active Herdr Tab for FRAME's test Space."
  (herdr-layout-frame-view-active-tab-key
   (herdr-layout-frame-view layout frame)
   (herdr-m3-b2-active--space-key)))

(defun herdr-m3-b2-active--select-tab
    (layout frame tab-id)
  "Set LAYOUT's active Herdr Tab for FRAME to TAB-ID."
  (let ((state
         (herdr-layout--copy-state
          (herdr-layout--state layout))))
    (herdr-layout--frame-view-space-tab-put
     (herdr-layout--frame-view state frame)
     (herdr-m3-b2-active--space-key)
     (herdr-m3-b2-active--tab-key tab-id))
    (setf (herdr-layout-state layout) state)))

(defmacro herdr-m3-b2-active--with-layout (&rest body)
  "Run BODY with one active standalone Layout."
  (declare (indent 0) (debug t))
  `(let* ((frame (selected-frame))
          (layout
           (herdr-layout-create 'm3-b2-active-layout)))
     (unwind-protect
         (progn
           (with-selected-frame frame
             (switch-to-buffer "*scratch*")
             (herdr-layout-activate-frame layout frame))
           ,@body)
       (ignore-errors
         (herdr-layout-side-window-clear layout))
       (ignore-errors
         (herdr-layout-clear-space-tabs layout))
       (when (frame-live-p frame)
         (ignore-errors
           (herdr-layout-deactivate-frame frame)))
       (ignore-errors (tab-bar-mode -1))
       (set-frame-parameter frame 'tabs nil)
       (setq alita-herdr-layout-mode nil)
       (herdr-layout--remove-hooks))))

(defun herdr-m3-b2-active--space-tab (frame)
  "Return FRAME's test Space tab."
  (herdr-layout--tab-by-space-key
   (herdr-m3-b2-active--space-key) frame))

(defun herdr-m3-b2-active--right-side-window (frame)
  "Return FRAME's right Side Window, or nil."
  (cl-find-if
   (lambda (window)
     (eq (window-parameter window 'window-side) 'right))
   (window-list frame 'no-minibuf)))

(defun herdr-m3-b2-active--active-marker-count (text)
  "Return the number of active Tab marker lines in TEXT."
  (cl-loop
   for line in (split-string text "\n" t)
   count (string-prefix-p "  * " line)))

(ert-deftest herdr-m3-b2-active-adoption-selects-first-document-tab ()
  "Adopting a Space initializes the first authoritative Tab."
  (herdr-m3-b2-active--with-layout
    (herdr-m3-b2-active--loaded
     layout 1 1
     (list
      (herdr-m3-b2-active--space
       "s1"
       (list
        (herdr-m3-b2-active--tab "main" "main")
        (herdr-m3-b2-active--tab "dev" "dev")))))
    (should
     (equal
      (herdr-m3-b2-active--tab-key "main")
      (herdr-m3-b2-active--active-tab-key layout frame)))))

(ert-deftest herdr-m3-b2-active-repeated-loaded-preserves-selection ()
  "A repeated authoritative load preserves an existing valid selection."
  (herdr-m3-b2-active--with-layout
    (let ((spaces
           (list
            (herdr-m3-b2-active--space
             "s1"
             (list
              (herdr-m3-b2-active--tab "main" "main")
              (herdr-m3-b2-active--tab "dev" "dev"))))))
      (herdr-m3-b2-active--loaded layout 1 1 spaces)
      (herdr-m3-b2-active--select-tab layout frame "dev")
      (herdr-m3-b2-active--loaded layout 2 2 spaces)
      (should
       (equal
        (herdr-m3-b2-active--tab-key "dev")
        (herdr-m3-b2-active--active-tab-key layout frame))))))

(ert-deftest herdr-m3-b2-active-removed-tab-falls-back-to-first ()
  "Removing the active Tab falls back to the first remaining Tab."
  (herdr-m3-b2-active--with-layout
    (herdr-m3-b2-active--loaded
     layout 1 1
     (list
      (herdr-m3-b2-active--space
       "s1"
       (list
        (herdr-m3-b2-active--tab "main" "main")
        (herdr-m3-b2-active--tab "dev" "dev")))))
    (herdr-m3-b2-active--select-tab layout frame "dev")
    (herdr-m3-b2-active--loaded
     layout 2 2
     (list
      (herdr-m3-b2-active--space
       "s1"
       (list
        (herdr-m3-b2-active--tab "main" "main")))))
    (should
     (equal
      (herdr-m3-b2-active--tab-key "main")
      (herdr-m3-b2-active--active-tab-key layout frame)))))

(ert-deftest herdr-m3-b2-active-no-tabs-clears-mapping ()
  "Removing every Tab clears the Space's active Tab mapping."
  (herdr-m3-b2-active--with-layout
    (herdr-m3-b2-active--loaded
     layout 1 1
     (list
      (herdr-m3-b2-active--space
       "s1"
       (list
        (herdr-m3-b2-active--tab "main" "main")))))
    (herdr-m3-b2-active--loaded
     layout 2 2
     (list (herdr-m3-b2-active--space "s1" nil)))
    (let ((view
           (herdr-layout-frame-view layout frame)))
      (should-not
       (herdr-layout-frame-view-active-tab-key
        view (herdr-m3-b2-active--space-key)))
      (should-not
       (gethash
        (herdr-m3-b2-active--space-key)
        (herdr-layout-frame-view-space-tabs view))))))

(ert-deftest herdr-m3-b2-active-side-window-marks-exactly-one-tab ()
  "The rendered Side Window marks exactly the adopted active Tab."
  (herdr-m3-b2-active--with-layout
    (herdr-m3-b2-active--loaded
     layout 1 1
     (list
      (herdr-m3-b2-active--space
       "s1"
       (list
        (herdr-m3-b2-active--tab "main" "main")
        (herdr-m3-b2-active--tab "dev" "dev")))))
    (let* ((space-tab
            (herdr-m3-b2-active--space-tab frame))
           (index
            (herdr-layout--tab-index space-tab frame)))
      (should space-tab)
      (tab-bar-select-tab index)
      (herdr-layout-side-window-sync-frame layout frame)
      (let* ((window
              (herdr-m3-b2-active--right-side-window frame))
             (buffer
              (and window (window-buffer window)))
             (text
              (and buffer
                   (with-current-buffer buffer
                     (buffer-substring-no-properties
                      (point-min) (point-max))))))
        (should window)
        (should (= 1
                   (herdr-m3-b2-active--active-marker-count
                    text)))
        (should (string-match-p "^  \\* main$" text))
        (should (string-match-p "^    dev$" text))))))

(provide 'herdr-m3-b2-active-tab-tests)
;;; herdr-m3-b2-active-tab-tests.el ends here
