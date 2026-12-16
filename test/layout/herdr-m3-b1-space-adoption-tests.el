;;; herdr-m3-b1-space-adoption-tests.el --- M3-B1 Space adoption contract -*- lexical-binding: t; -*-

;;; Commentary:

;; Freeze the all-or-none startup adoption of every Space in the first
;; authoritative herdr-app document.  No selective-open command participates.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)
(require 'herdr-test-helper)

(defun herdr-m3-b1-layout--event
    (event-id type source payload &optional context)
  "Return a Layout control EVENT."
  (list :event-id event-id
        :type type
        :source source
        :session-id 's1
        :payload payload
        :context context))

(defun herdr-m3-b1-layout--notification
    (event-id notification-type data &optional context)
  "Return a Session notification EVENT."
  (herdr-m3-b1-layout--event
   event-id 'session/notification 'session
   (list :notification-type notification-type
         :data data)
   context))

(defun herdr-m3-b1-layout--commit (layout event)
  "Submit and commit EVENT to LAYOUT."
  (let ((result (herdr-layout-submit-event layout event)))
    (herdr-layout--commit-result layout result)
    result))

(defun herdr-m3-b1-layout--root ()
  "Return an empty normalized tab root."
  (list :id "root"
        :type 'row
        :content nil
        :children nil
        :pane-p nil
        :raw '(("id" . "root")
               ("type" . "row")
               ("children" . []))
        :unknown nil))

(defun herdr-m3-b1-layout--space (id name)
  "Return a normalized Space ID named NAME with one empty Tab."
  (list :id id
        :name name
        :folder (format "/tmp/%s" id)
        :tabs
        (list
         (list :id (concat id "-tab")
               :name "main"
               :root (herdr-m3-b1-layout--root)
               :raw nil
               :unknown nil))
        :raw nil
        :unknown nil))

(defun herdr-m3-b1-layout--document
    (version spaces &optional status)
  "Return document notification DATA at VERSION with SPACES and STATUS."
  (let ((status (or status 'ready)))
    (list :machine nil
        :machine-id "core-test"
        :name "herdr-app"
        :status status
        :version version
        :dirty nil
        :loading nil
        :error nil
        :seq version
        :shared-model
        (and (eq status 'ready)
             (list :schema 'herdr-app-document
                   :raw-value '(("spaces" . []))
                   :spaces (copy-tree spaces t)
                   :unknown nil)))))

(defun herdr-m3-b1-layout--loaded
    (layout event-id version spaces)
  "Submit authoritative document-loaded to LAYOUT."
  (herdr-m3-b1-layout--commit
   layout
   (herdr-m3-b1-layout--notification
    event-id 'session-document-loaded
    (herdr-m3-b1-layout--document version spaces)
    '(:connection-generation 1 :subscription-epoch 1))))

(defun herdr-m3-b1-layout--space-tabs (frame)
  "Return FRAME's Space tabs."
  (cl-remove-if-not
   #'herdr-layout-tab-space-p
   (herdr-layout--tab-bar-entries frame)))

(defun herdr-m3-b1-layout--tab-for-space (frame machine-id space-id)
  "Return FRAME's Space tab for MACHINE-ID and SPACE-ID."
  (let ((key (herdr-layout-space-key machine-id space-id)))
    (cl-find-if
     (lambda (tab)
       (equal key (herdr-layout-tab-space-key tab)))
     (herdr-m3-b1-layout--space-tabs frame))))

(defun herdr-m3-b1-layout--cleanup (layout frame)
  "Release LAYOUT and FRAME test state."
  (when (frame-live-p frame)
    (herdr-layout-deactivate-frame frame))
  (when layout
    (ignore-errors (herdr-layout-close-tree layout)))
  (when (boundp 'tab-bar-mode)
    (ignore-errors (tab-bar-mode -1)))
  (setq alita-herdr-layout-mode nil)
  (herdr-layout--remove-hooks))

(defmacro herdr-m3-b1-layout--with-active-layout (&rest body)
  "Run BODY with one active Layout on the selected frame."
  `(let* ((frame (selected-frame))
          (layout (herdr-layout-create 'm3-b1-layout)))
     (unwind-protect
         (progn
           (with-selected-frame frame
             (switch-to-buffer "*scratch*")
             (herdr-layout-activate-frame layout frame))
           ,@body)
       (herdr-m3-b1-layout--cleanup layout frame))))

(ert-deftest herdr-m3-b1-layout-activation-enables-tab-bar ()
  "Activating Layout makes Space tabs visible instead of silently absent."
  (herdr-m3-b1-layout--with-active-layout
   (should (boundp 'tab-bar-mode))
   (should tab-bar-mode)))

(ert-deftest herdr-m3-b1-first-authoritative-document-adopts-all-spaces ()
  "One authoritative loaded model materializes every Space without stealing focus."
  (herdr-m3-b1-layout--with-active-layout
   (let* ((frame (selected-frame))
          (ordinary (herdr-layout--current-tab frame))
          (ordinary-buffer (window-buffer (selected-window))))
     (should-not (herdr-layout-tab-space-key ordinary))
     (herdr-m3-b1-layout--loaded
      layout
      1
      1
      (list
       (herdr-m3-b1-layout--space "s1" "Alpha")
       (herdr-m3-b1-layout--space "s2" "Bravo")
       (herdr-m3-b1-layout--space "s3" "")))
     (should (= 3
                (length
                 (herdr-m3-b1-layout--space-tabs frame))))
     (should
      (herdr-m3-b1-layout--tab-for-space
       frame "core-test" "s1"))
     (should
      (herdr-m3-b1-layout--tab-for-space
       frame "core-test" "s2"))
     (should
      (herdr-m3-b1-layout--tab-for-space
       frame "core-test" "s3"))
     (should
      (equal "Alpha"
             (herdr-layout-tab-name
              (herdr-m3-b1-layout--tab-for-space
               frame "core-test" "s1"))))
     (should
      (equal "Bravo"
             (herdr-layout-tab-name
              (herdr-m3-b1-layout--tab-for-space
               frame "core-test" "s2"))))
     (should
      (equal "Space"
             (herdr-layout-tab-name
              (herdr-m3-b1-layout--tab-for-space
               frame "core-test" "s3"))))
     ;; Startup adoption is not an open/select request.
     (should-not
      (herdr-layout-tab-space-key
       (herdr-layout--current-tab frame)))
     (should (eq frame (selected-frame)))
     (should
      (eq ordinary-buffer (window-buffer (selected-window)))))))

(ert-deftest herdr-m3-b1-authoritative-document-reconcile-is-idempotent ()
  "Repeated, renamed, added and deleted Spaces reconcile without duplicates."
  (herdr-m3-b1-layout--with-active-layout
   (let ((frame (selected-frame))
         (alpha (herdr-m3-b1-layout--space "s1" "Alpha"))
         (bravo (herdr-m3-b1-layout--space "s2" "Bravo"))
         (charlie (herdr-m3-b1-layout--space "s3" "Charlie")))
     (herdr-m3-b1-layout--loaded layout 1 1 (list alpha bravo))
     (should (= 2
                (length
                 (herdr-m3-b1-layout--space-tabs frame))))
     ;; Same authoritative model must not duplicate Space tabs.
     (herdr-m3-b1-layout--loaded layout 2 1 (list alpha bravo))
     (should (= 2
                (length
                 (herdr-m3-b1-layout--space-tabs frame))))
     ;; Rename and add.
     (setq alpha
           (herdr-m3-b1-layout--space "s1" "Alpha renamed"))
     (herdr-m3-b1-layout--loaded
      layout 3 2 (list alpha bravo charlie))
     (should (= 3
                (length
                 (herdr-m3-b1-layout--space-tabs frame))))
     (should
      (equal "Alpha renamed"
             (herdr-layout-tab-name
              (herdr-m3-b1-layout--tab-for-space
               frame "core-test" "s1"))))
     (should
      (herdr-m3-b1-layout--tab-for-space
       frame "core-test" "s3"))
     ;; External delete.
     (herdr-m3-b1-layout--loaded
      layout 4 3 (list alpha charlie))
     (should (= 2
                (length
                 (herdr-m3-b1-layout--space-tabs frame))))
     (should-not
      (herdr-m3-b1-layout--tab-for-space
       frame "core-test" "s2")))))

(ert-deftest herdr-m3-b1-state-only-ready-never-publishes-partial-spaces ()
  "A ready document state without a loaded model creates no Space tabs."
  (herdr-m3-b1-layout--with-active-layout
   (let ((frame (selected-frame)))
     (herdr-m3-b1-layout--commit
      layout
      (herdr-m3-b1-layout--notification
       1 'session-document-state
       (herdr-m3-b1-layout--document 1 nil 'ready)
       '(:connection-generation 1 :subscription-epoch 1)))
     (should (= 0
                (length
                 (herdr-m3-b1-layout--space-tabs frame)))))))

(provide 'herdr-m3-b1-space-adoption-tests)
;;; herdr-m3-b1-space-adoption-tests.el ends here
