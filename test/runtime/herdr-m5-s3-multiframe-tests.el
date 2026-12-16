;;; herdr-m5-s3-multiframe-tests.el --- M5-S3 item 5 tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 5 coverage for the first-version multi-frame singleton: Layout has
;; one instance and one local View.  A second frame appearing creates no
;; second View and steals no focus, closing a frame keeps the View, and the
;; next frame that becomes the Layout frame adopts that same View instead
;; of starting a divergent one.  Two frames can therefore never hold
;; different Space or Tab selections.
;;
;; The batch harness cannot create real terminal frames, so second-frame
;; appearance and frame deletion are driven through the same hooks Emacs
;; calls (`after-make-frame-functions' and `delete-frame-functions') with
;; the live batch frame standing in for the Layout frame.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)
(require 'herdr-session-pane-projection)

(defconst herdr-m5-s3-multiframe--machine "core-mf"
  "Machine id shared by the multi-frame tests.")

(defun herdr-m5-s3-multiframe--pane (id terminal)
  "Return a normalized Terminal Pane node ID using TERMINAL."
  (list :id id
        :type 'block
        :content (list :type 'terminal :terminal terminal)
        :children nil))

(defun herdr-m5-s3-multiframe--model ()
  "Return the shared model used by the multi-frame tests."
  (list :spaces
        (list
         (list :id "space-a"
               :name "space-a"
               :folder "/tmp/space-a"
               :tabs
               (list
                (list :id "tab-a"
                      :name "tab-a"
                      :root
                      (list :id "tab-a-root"
                            :type 'row
                            :children
                            (list
                             (herdr-m5-s3-multiframe--pane
                              "p-a1" "term-a1"))))))
         (list :id "space-b"
               :name "space-b"
               :folder "/tmp/space-b"
               :tabs
               (list
                (list :id "tab-b"
                      :name "tab-b"
                      :root
                      (list :id "tab-b-root"
                            :type 'row
                            :children
                            (list
                             (herdr-m5-s3-multiframe--pane
                              "p-b1" "term-b1")))))))))

(defun herdr-m5-s3-multiframe--document ()
  "Return the ready Herdr App document used by the multi-frame tests."
  (list :machine nil
        :machine-id herdr-m5-s3-multiframe--machine
        :name "herdr-app"
        :status 'ready
        :version 1
        :shared-model
        (list :schema 'herdr-app-document
              :raw-value '(("spaces" . []))
              :spaces (plist-get (herdr-m5-s3-multiframe--model) :spaces)
              :unknown nil)))

(defun herdr-m5-s3-multiframe--projection (&optional seq)
  "Return a Session projection for the multi-frame tests at SEQ."
  (let ((document (herdr-m5-s3-multiframe--document)))
    (list :projection-version 1
          :session-id 'herdr-m5-s3-multiframe-session
          :core (list :id herdr-m5-s3-multiframe--machine)
          :routing (list :connection-generation 1
                         :subscription-epoch 1
                         :seq (or seq 1)
                         :state 'ready)
          :terminals nil
          :documents (list document)
          :references nil
          :pane-projection
          (herdr-session-pane-projection-build
           (list document) nil nil))))

(defun herdr-m5-s3-multiframe--space-key (space-id)
  "Return the stable Space key for SPACE-ID."
  (herdr-layout-space-key
   herdr-m5-s3-multiframe--machine space-id))

(defun herdr-m5-s3-multiframe--tab-key (space-id tab-id)
  "Return the stable Tab key for SPACE-ID and TAB-ID."
  (herdr-layout-tab-key
   herdr-m5-s3-multiframe--machine space-id tab-id))

(defun herdr-m5-s3-multiframe--pane-key (space-id tab-id pane-id)
  "Return the stable Pane key for SPACE-ID, TAB-ID and PANE-ID."
  (herdr-layout-pane-key
   herdr-m5-s3-multiframe--machine space-id tab-id pane-id))

(defun herdr-m5-s3-multiframe--with-layout (function)
  "Call FUNCTION with an activated LAYOUT and its installed projection."
  (let ((layout (herdr-layout-create 'herdr-m5-s3-multiframe-layout))
        (frame (selected-frame)))
    (unwind-protect
        (progn
          (set-frame-parameter frame 'tabs nil)
          (tab-bar-mode 1)
          (herdr-layout-activate-frame layout frame)
          (herdr-layout-sync-projection
           layout (herdr-m5-s3-multiframe--projection))
          (funcall function layout frame))
      (when (and (frame-live-p frame)
                 (herdr-layout-frame-mode-active-p frame))
        (herdr-layout-deactivate-frame frame))
      (when (frame-live-p frame)
        (set-frame-parameter frame 'tabs nil))
      (ignore-errors (tab-bar-mode -1))
      (setq alita-herdr-layout-mode nil))))

(defun herdr-m5-s3-multiframe--seed (layout frame)
  "Give LAYOUT a complete selection on FRAME."
  (let* ((state (herdr-layout--copy-state (herdr-layout--state layout)))
         (view (herdr-layout--frame-view state frame))
         (space-a (herdr-m5-s3-multiframe--space-key "space-a"))
         (space-b (herdr-m5-s3-multiframe--space-key "space-b"))
         (tab-a (herdr-m5-s3-multiframe--tab-key "space-a" "tab-a"))
         (tab-b (herdr-m5-s3-multiframe--tab-key "space-b" "tab-b"))
         (pane-b1 (herdr-m5-s3-multiframe--pane-key
                   "space-b" "tab-b" "p-b1")))
    (herdr-layout--frame-view-space-tab-put view space-a tab-a)
    (herdr-layout--frame-view-space-tab-put view space-b tab-b)
    (setf (herdr-layout-frame-view-active-space view)
          (copy-tree space-b t)
          (herdr-layout-frame-view-current-tab-key view)
          (copy-tree tab-b t)
          (herdr-layout-frame-view-focused-pane view)
          (copy-tree pane-b1 t))
    (herdr-layout--frame-view-set-tab-focus view tab-b pane-b1)
    (herdr-layout--frame-view-recent-insert view "Alpha" "/tmp/alpha")
    (setf (herdr-layout-state layout) state)))

(defun herdr-m5-s3-multiframe--view-count (layout)
  "Return the number of View records held by LAYOUT."
  (hash-table-count
   (herdr-layout-ui-frame-views (herdr-layout--state layout))))

;;; Second frame

(ert-deftest herdr-m5-s3-second-frame-keeps-one-view ()
  "A second frame appearing creates no second View and steals no focus."
  (herdr-m5-s3-multiframe--with-layout
   (lambda (layout frame)
     (herdr-m5-s3-multiframe--seed layout frame)
     (let ((space-b (herdr-m5-s3-multiframe--space-key "space-b"))
           (second 'herdr-m5-s3-second-frame))
       (should (= 1 (herdr-m5-s3-multiframe--view-count layout)))
       (should (= 1 (hash-table-count herdr-layout--active-frames)))
       ;; The real frame-creation hook runs for the new frame.
       (herdr-layout--on-frame-created second)
       (should (= 1 (herdr-m5-s3-multiframe--view-count layout)))
       (should (= 1 (hash-table-count herdr-layout--active-frames)))
       (should-not
        (gethash
         second
         (herdr-layout-ui-frame-views (herdr-layout--state layout))))
       (should-not (herdr-layout-frame-mode-active-p second))
       ;; The one View keeps its selection and stays owned by FRAME.
       (let ((views (herdr-layout-frame-views layout)))
         (should (= 1 (length views)))
         (should (eq frame (plist-get (car views) :frame))))
       (should (equal space-b (herdr-layout-active-space layout frame)))
       (should (eq frame (selected-frame)))))))

;;; Closing and reopening

(ert-deftest herdr-m5-s3-closing-frame-retains-view ()
  "Closing the Layout frame keeps the View instead of dropping it."
  (herdr-m5-s3-multiframe--with-layout
   (lambda (layout frame)
     (herdr-m5-s3-multiframe--seed layout frame)
     (let ((space-b (herdr-m5-s3-multiframe--space-key "space-b"))
           (tab-b (herdr-m5-s3-multiframe--tab-key "space-b" "tab-b"))
           (pane-b1 (herdr-m5-s3-multiframe--pane-key
                     "space-b" "tab-b" "p-b1")))
       ;; The real frame-deletion hook runs before the frame disappears.
       (herdr-layout--on-frame-deleted frame)
       (should (zerop (herdr-m5-s3-multiframe--view-count layout)))
       (let ((retained (herdr-layout-retained-view layout)))
         (should retained)
         (should (equal space-b
                        (herdr-layout-frame-view-active-space retained)))
         (should (equal tab-b
                        (herdr-layout-frame-view-active-tab-key
                         retained space-b)))
         (should (equal pane-b1
                        (herdr-layout-frame-view-focused-pane retained)))
         (should (equal '("Alpha")
                        (mapcar
                         (lambda (entry) (plist-get entry :name))
                         (herdr-layout-frame-view-recent-spaces
                          retained))))
         ;; Reopening a frame adopts the retained View rather than a
         ;; second, divergent one.
         (herdr-layout-activate-frame layout frame)
         (should (= 1 (herdr-m5-s3-multiframe--view-count layout)))
         (should-not (herdr-layout-retained-view layout))
         (let* ((views (herdr-layout-frame-views layout))
                (view (herdr-layout-frame-view layout frame)))
           (should (= 1 (length views)))
           (should (eq frame (plist-get (car views) :frame)))
           (should (eq frame (herdr-layout-frame-view-frame view)))
           (should (equal space-b
                          (herdr-layout-frame-view-active-space view)))
           (should (equal tab-b
                          (herdr-layout-frame-view-active-tab-key
                           view space-b)))
           (should (equal pane-b1
                          (herdr-layout-frame-view-focused-pane view)))
           (should (equal '("Alpha")
                          (mapcar
                           (lambda (entry) (plist-get entry :name))
                           (herdr-layout-frame-view-recent-spaces
                            view))))))))))

(ert-deftest herdr-m5-s3-second-frame-never-diverges ()
  "No code path leaves two frames with different Space/Tab selections."
  (herdr-m5-s3-multiframe--with-layout
   (lambda (layout frame)
     (herdr-m5-s3-multiframe--seed layout frame)
     (let ((space-a (herdr-m5-s3-multiframe--space-key "space-a"))
           (second 'herdr-m5-s3-divergent-frame))
       (herdr-layout--on-frame-created second)
       ;; A second frame cannot become a second Layout owner.
       (should-error (herdr-layout-activate-frame layout second)
                     :type 'herdr-layout-error)
       (should (= 1 (herdr-m5-s3-multiframe--view-count layout)))
       (should (= 1 (hash-table-count herdr-layout--active-frames)))
       (should-not (herdr-layout-frame-view layout second))
       ;; Adopting the retained View never forks the selection either:
       ;; the seed only changes the single View.
       (let* ((state (herdr-layout--copy-state
                      (herdr-layout--state layout)))
              (view (herdr-layout--frame-view state frame)))
         (herdr-layout--frame-view-space-tab-put
          view space-a
          (herdr-m5-s3-multiframe--tab-key "space-a" "tab-a"))
         (setf (herdr-layout-state layout) state))
       (dolist (row (herdr-layout-frame-views layout))
         (should (eq frame (plist-get row :frame))))))))

;;; herdr-m5-s3-multiframe-tests.el ends here
