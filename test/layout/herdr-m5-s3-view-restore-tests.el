;;; herdr-m5-s3-view-restore-tests.el --- M5-S3 item 4 tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 4 coverage for the local Herdr Layout View file: what is written,
;; what is restored, and every degraded case.  The local View holds only
;; the selected Space, each Space's selected Tab, each Tab's focused Pane
;; and the recent-Space list.  It never carries zoom, settled state, Pane
;; structure or Pane sizes, and it is filtered against the shared
;; document so targets that do not exist are neither saved nor restored.
;;
;; A missing, corrupt or version-mismatched file falls back to the default
;; View state without raising and without inventing structure.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)
(require 'herdr-session-pane-projection)

(defconst herdr-m5-s3-restore--machine "core-test"
  "Machine id shared by the View restore tests.")

(defun herdr-m5-s3-restore--pane (id terminal)
  "Return a normalized Terminal Pane node ID using TERMINAL."
  (list :id id
        :type 'block
        :content (list :type 'terminal :terminal terminal)
        :children nil))

(defun herdr-m5-s3-restore--tab (tab-id panes)
  "Return a normalized Tab TAB-ID carrying PANES."
  (list :id tab-id
        :name tab-id
        :root (list :id (format "%s-root" tab-id)
                    :type 'row
                    :children panes)))

(defun herdr-m5-s3-restore--space (space-id tabs)
  "Return a normalized Space SPACE-ID carrying TABS."
  (list :id space-id
        :name space-id
        :folder (format "/tmp/%s" space-id)
        :tabs tabs))

(defun herdr-m5-s3-restore--model ()
  "Return the shared model used by the View restore tests."
  (list :spaces
        (list
         (herdr-m5-s3-restore--space
          "space-a"
          (list
           (herdr-m5-s3-restore--tab
            "tab-a"
            (list (herdr-m5-s3-restore--pane "p-a1" "term-a1")))))
         (herdr-m5-s3-restore--space
          "space-b"
          (list
           (herdr-m5-s3-restore--tab
            "tab-b"
            (list (herdr-m5-s3-restore--pane "p-b1" "term-b1")
                  (herdr-m5-s3-restore--pane "p-b2" "term-b2"))))))))

(defun herdr-m5-s3-restore--projection ()
  "Return a Session projection carrying one ready Herdr App document."
  (let* ((document
          (list :machine nil
                :machine-id herdr-m5-s3-restore--machine
                :name "herdr-app"
                :status 'ready
                :version 1
                :shared-model
                (list :schema 'herdr-app-document
                      :raw-value '(("spaces" . []))
                      :spaces (plist-get (herdr-m5-s3-restore--model)
                                         :spaces)
                      :unknown nil)))
         (pane-projection
          (herdr-session-pane-projection-build (list document) nil nil)))
    (list :projection-version 1
          :session-id 'herdr-m5-s3-session
          :core (list :id herdr-m5-s3-restore--machine)
          :routing (list :connection-generation 1
                         :subscription-epoch 1
                         :seq 1
                         :state 'ready)
          :terminals nil
          :documents (list document)
          :references nil
          :pane-projection pane-projection)))

(defun herdr-m5-s3-restore--space-key (space-id)
  "Return the stable Space key for SPACE-ID."
  (herdr-layout-space-key herdr-m5-s3-restore--machine space-id))

(defun herdr-m5-s3-restore--tab-key (space-id tab-id)
  "Return the stable Tab key for SPACE-ID and TAB-ID."
  (herdr-layout-tab-key
   herdr-m5-s3-restore--machine space-id tab-id))

(defun herdr-m5-s3-restore--pane-key (space-id tab-id pane-id)
  "Return the stable Pane key for SPACE-ID, TAB-ID and PANE-ID."
  (herdr-layout-pane-key
   herdr-m5-s3-restore--machine space-id tab-id pane-id))

(defun herdr-m5-s3-restore--with-layout (function &optional no-projection)
  "Call FUNCTION with an activated LAYOUT and its installed projection.
NO-PROJECTION leaves the layout without a document so a deferred restore
can be observed before the document arrives."
  (let* ((layout (herdr-layout-create 'herdr-m5-s3-restore-layout))
         (frame (selected-frame)))
    (unwind-protect
        (progn
          (set-frame-parameter frame 'tabs nil)
          (tab-bar-mode 1)
          (herdr-layout-activate-frame layout frame)
          (unless no-projection
            (herdr-layout-sync-projection
             layout (herdr-m5-s3-restore--projection)))
          (funcall function layout frame))
      (when (frame-live-p frame)
        (herdr-layout-deactivate-frame frame)
        (set-frame-parameter frame 'tabs nil))
      (ignore-errors (tab-bar-mode -1))
      (setq alita-herdr-layout-mode nil))))

(defun herdr-m5-s3-restore--view (layout frame)
  "Return LAYOUT's mutable View record for FRAME on a state copy."
  (herdr-layout--frame-view
   (herdr-layout--copy-state (herdr-layout--state layout))
   frame))

(defun herdr-m5-s3-restore--commit-view (layout frame function)
  "Apply FUNCTION to a copied View for FRAME and commit the copy."
  (let* ((state (herdr-layout--copy-state (herdr-layout--state layout)))
         (view (herdr-layout--frame-view state frame)))
    (funcall function view)
    (setf (herdr-layout-state layout) state)
    view))

(defun herdr-m5-s3-restore--seed (layout frame)
  "Seed LAYOUT's View for FRAME with a complete selection."
  (herdr-m5-s3-restore--commit-view
   layout frame
   (lambda (view)
     (let ((space-a (herdr-m5-s3-restore--space-key "space-a"))
           (space-b (herdr-m5-s3-restore--space-key "space-b"))
           (tab-a (herdr-m5-s3-restore--tab-key "space-a" "tab-a"))
           (tab-b (herdr-m5-s3-restore--tab-key "space-b" "tab-b"))
           (pane-b1 (herdr-m5-s3-restore--pane-key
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
       (herdr-layout--frame-view-recent-insert
        view "Alpha" "/tmp/alpha")
       (herdr-layout--frame-view-recent-insert
        view "Beta" "/tmp/beta")))))

(defun herdr-m5-s3-restore--temp-file (name)
  "Return a fresh temporary file path named NAME."
  (expand-file-name
   name (make-temp-file "herdr-m5-s3-view-" t)))

(defmacro herdr-m5-s3-restore--with-file (variable file &rest body)
  "Bind VARIABLE to FILE and remove the file afterwards."
  (declare (indent 2))
  `(let ((,variable ,file))
     (unwind-protect
         (progn ,@body)
       (when (file-exists-p ,file)
         (ignore-errors (delete-file ,file))))))

;;; Written content

(ert-deftest herdr-m5-s3-view-state-file-content ()
  "The written View holds only Space, Tab, Pane focus and recent data."
  (let ((file (herdr-m5-s3-restore--temp-file "view.eld")))
    (herdr-m5-s3-restore--with-file herdr-layout-view-state-file file
      (herdr-m5-s3-restore--with-layout
       (lambda (layout frame)
         (herdr-m5-s3-restore--seed layout frame)
         ;; Targets absent from the shared document are never saved.
         (herdr-m5-s3-restore--commit-view
          layout frame
          (lambda (view)
            (herdr-layout--frame-view-space-tab-put
             view
             (herdr-m5-s3-restore--space-key "ghost-space")
             (herdr-m5-s3-restore--tab-key "ghost-space" "ghost-tab"))
            (herdr-layout--frame-view-set-tab-focus
             view
             (herdr-m5-s3-restore--tab-key "space-a" "tab-a")
             (herdr-m5-s3-restore--pane-key
              "space-a" "tab-a" "ghost-pane"))))
         (should (equal file
                        (herdr-layout-save-view-state layout)))
         (should (file-exists-p file))
         (with-temp-buffer
           (insert-file-contents file)
           (goto-char (point-min))
           (should (equal herdr-layout-view-state-version
                          (plist-get (read (current-buffer)) :version))))
         (let ((data (herdr-layout-view-state-read)))
           (should data)
           (should (equal (herdr-m5-s3-restore--space-key "space-b")
                          (plist-get data :active-space)))
           (should
            (equal
             (list (herdr-m5-s3-restore--space-key "space-a")
                   (herdr-m5-s3-restore--space-key "space-b"))
             (sort
              (mapcar (lambda (entry) (plist-get entry :space-key))
                      (plist-get data :space-tabs))
              (lambda (left right)
                (string< (plist-get left :space-id)
                         (plist-get right :space-id))))))
           (should
            (equal
             (list
              (herdr-m5-s3-restore--tab-key "space-a" "tab-a")
              (herdr-m5-s3-restore--tab-key "space-b" "tab-b"))
             (sort
              (mapcar (lambda (entry) (plist-get entry :tab-key))
                      (plist-get data :space-tabs))
              (lambda (left right)
                (string< (plist-get left :space-id)
                         (plist-get right :space-id))))))
           ;; Only the real Tab's focused Pane survives filtering.
           (should (= 1 (length (plist-get data :tab-focus))))
           (should (equal (herdr-m5-s3-restore--tab-key "space-b" "tab-b")
                          (plist-get
                           (car (plist-get data :tab-focus))
                           :tab-key)))
           (should (equal (herdr-m5-s3-restore--pane-key
                           "space-b" "tab-b" "p-b1")
                          (plist-get
                           (car (plist-get data :tab-focus))
                           :pane-key)))
           (should (equal '("Beta" "Alpha")
                          (mapcar (lambda (entry)
                                    (plist-get entry :name))
                                  (plist-get data :recent-spaces)))))
         ;; Zoom, settled state, Pane structure and Pane sizes stay out.
         (let ((text (with-temp-buffer
                       (insert-file-contents file)
                       (buffer-string))))
           (should-not (string-match-p
                        "zoomed\\|settled\\|pane-host-root\\|pane-size\\|weight"
                        text))))))))

;;; Restore

(ert-deftest herdr-m5-s3-view-state-restore-hits-document-targets ()
  "A saved View restores Space, Tab, focused Pane and recent Spaces."
  (let ((file (herdr-m5-s3-restore--temp-file "view.eld")))
    (herdr-m5-s3-restore--with-file herdr-layout-view-state-file file
      (herdr-m5-s3-restore--with-layout
       (lambda (layout frame)
         (herdr-m5-s3-restore--seed layout frame)
         (should (herdr-layout-save-view-state layout))
         (ignore frame)))
      ;; Restore before the document arrives: nothing is invented yet.
      (herdr-m5-s3-restore--with-layout
       (lambda (layout frame)
         (herdr-layout-restore-view-state layout)
         (should (herdr-layout-pending-view-restore layout))
         ;; Delivering the projection consumes the pending restore.
         (herdr-layout-sync-projection
          layout
          (plist-put (herdr-m5-s3-restore--projection)
                     :routing
                     (list :connection-generation 1
                           :subscription-epoch 1
                           :seq 2
                           :state 'ready)))
         (should-not (herdr-layout-pending-view-restore layout))
         (let ((view (herdr-layout-frame-view layout frame)))
           (should (equal (herdr-m5-s3-restore--space-key "space-b")
                          (herdr-layout-frame-view-active-space view)))
           (should
            (equal (herdr-m5-s3-restore--tab-key "space-b" "tab-b")
                   (herdr-layout-frame-view-active-tab-key
                    view (herdr-m5-s3-restore--space-key "space-b"))))
           (should
            (equal (herdr-m5-s3-restore--tab-key "space-a" "tab-a")
                   (herdr-layout-frame-view-active-tab-key
                    view (herdr-m5-s3-restore--space-key "space-a"))))
           (should (equal (herdr-m5-s3-restore--pane-key
                           "space-b" "tab-b" "p-b1")
                          (herdr-layout-frame-view-focused-pane view)))
           (should (equal '("Beta" "Alpha")
                          (mapcar
                           (lambda (entry) (plist-get entry :name))
                           (herdr-layout-frame-view-recent-spaces
                            view)))))
         t)
       t))))

(ert-deftest herdr-m5-s3-view-state-restore-ignores-missing-targets ()
  "Restored targets absent from the document are ignored without error."
  (let ((file (herdr-m5-s3-restore--temp-file "view.eld")))
    (herdr-m5-s3-restore--with-file herdr-layout-view-state-file file
      (let ((ghost-space (herdr-m5-s3-restore--space-key "ghost-space"))
            (ghost-tab
             (herdr-m5-s3-restore--tab-key "ghost-space" "ghost-tab"))
            (ghost-pane
             (herdr-m5-s3-restore--pane-key
              "space-a" "tab-a" "ghost-pane"))
            (space-a (herdr-m5-s3-restore--space-key "space-a"))
            (tab-a (herdr-m5-s3-restore--tab-key "space-a" "tab-a")))
        (with-temp-file file
          (let ((print-length nil)
                (print-level nil))
            (prin1 (list :version herdr-layout-view-state-version
                         :active-space ghost-space
                         :space-tabs
                         (list (list :space-key ghost-space
                                     :tab-key ghost-tab)
                               (list :space-key space-a
                                     :tab-key tab-a))
                         :tab-focus
                         (list (list :tab-key tab-a
                                     :pane-key ghost-pane))
                         :recent-spaces '((:name "Alpha"
                                                :folder "/tmp/alpha")))
                   (current-buffer))))
        (herdr-m5-s3-restore--with-layout
         (lambda (layout frame)
           (herdr-layout-restore-view-state layout)
           ;; Restoring and reconciling must not signal on stale targets.
           (herdr-layout-sync-projection
            layout
            (plist-put (herdr-m5-s3-restore--projection)
                       :routing
                       (list :connection-generation 1
                             :subscription-epoch 1
                             :seq 2
                             :state 'ready)))
           (should-not (herdr-layout-pending-view-restore layout))
           (let ((view (herdr-layout-frame-view layout frame)))
             ;; The ghost Space is replaced by the document's first Space.
             (should (equal space-a
                            (herdr-layout-frame-view-active-space view)))
             (should (equal tab-a
                            (herdr-layout-frame-view-active-tab-key
                             view space-a)))
             ;; The ghost Pane focus is dropped instead of invented.
             (should-not (herdr-layout-frame-view-focused-pane view))
             (should-not
              (herdr-layout--frame-view-tab-focus view tab-a))
             (should-not
              (herdr-layout--frame-view-space-tab
               view ghost-space))
             (should (equal '("Alpha")
                            (mapcar
                             (lambda (entry) (plist-get entry :name))
                             (herdr-layout-frame-view-recent-spaces
                              view)))))))))))

(ert-deftest herdr-m5-s3-view-state-restore-applies-when-document-loaded ()
  "A restore requested after the document loaded applies immediately."
  (let ((file (herdr-m5-s3-restore--temp-file "view.eld")))
    (herdr-m5-s3-restore--with-file herdr-layout-view-state-file file
      (herdr-m5-s3-restore--with-layout
       (lambda (layout frame)
         (herdr-m5-s3-restore--seed layout frame)
         (should (herdr-layout-save-view-state layout))
         ;; Reset the View to the document default first.
         (herdr-m5-s3-restore--commit-view
          layout frame
          (lambda (view)
            (let ((space-a
                   (herdr-m5-s3-restore--space-key "space-a")))
              (setf (herdr-layout-frame-view-active-space view)
                    (copy-tree space-a t)
                    (herdr-layout-frame-view-recent-spaces view) nil))))
         (should (equal (herdr-m5-s3-restore--space-key "space-a")
                        (herdr-layout-active-space layout frame)))
         (herdr-layout-restore-view-state layout)
         (should-not (herdr-layout-pending-view-restore layout))
         (let ((view (herdr-layout-frame-view layout frame)))
           (should (equal (herdr-m5-s3-restore--space-key "space-b")
                          (herdr-layout-frame-view-active-space view)))
           (should (equal '("Beta" "Alpha")
                          (mapcar
                           (lambda (entry) (plist-get entry :name))
                           (herdr-layout-frame-view-recent-spaces
                            view))))))))))

(ert-deftest herdr-m5-s3-view-state-restore-corrupt-file-falls-back ()
  "A corrupt View file leaves the default View and never blocks startup."
  (let ((file (herdr-m5-s3-restore--temp-file "view.eld")))
    (herdr-m5-s3-restore--with-file herdr-layout-view-state-file file
      (with-temp-file file
        (insert "(((( this is not a readable View"))
      (should-not (herdr-layout-view-state-read))
      (herdr-m5-s3-restore--with-layout
       (lambda (layout frame)
         (herdr-layout-restore-view-state layout)
         (should-not (herdr-layout-pending-view-restore layout))
         (herdr-layout-sync-projection
          layout
          (plist-put (herdr-m5-s3-restore--projection)
                     :routing
                     (list :connection-generation 1
                           :subscription-epoch 1
                           :seq 2
                           :state 'ready)))
         (let ((view (herdr-layout-frame-view layout frame)))
           (should (equal (herdr-m5-s3-restore--space-key "space-a")
                          (herdr-layout-frame-view-active-space view)))
           (should-not
            (herdr-layout-frame-view-recent-spaces view))))))))

(ert-deftest herdr-m5-s3-view-state-restore-missing-file-falls-back ()
  "A missing View file leaves the default View without an error."
  (let ((file (herdr-m5-s3-restore--temp-file "view.eld")))
    (herdr-m5-s3-restore--with-file herdr-layout-view-state-file file
      (should-not (file-exists-p file))
      (should-not (herdr-layout-view-state-read))
      (herdr-m5-s3-restore--with-layout
       (lambda (layout frame)
         (should (herdr-layout-restore-view-state layout))
         (should-not (herdr-layout-pending-view-restore layout))
         (should-not
          (herdr-layout-frame-view-recent-spaces
           (herdr-layout-frame-view layout frame))))))))

(ert-deftest herdr-m5-s3-view-state-restore-version-mismatch-falls-back ()
  "A View file written by another version is ignored wholesale."
  (let ((file (herdr-m5-s3-restore--temp-file "view.eld")))
    (herdr-m5-s3-restore--with-file herdr-layout-view-state-file file
      (with-temp-file file
        (let ((print-length nil)
              (print-level nil))
          (prin1 (list :version (1+ herdr-layout-view-state-version)
                       :active-space
                       (herdr-m5-s3-restore--space-key "space-b")
                       :space-tabs nil
                       :tab-focus nil
                       :recent-spaces '((:name "Alpha"
                                              :folder "/tmp/alpha")))
                 (current-buffer))))
      (should-not (herdr-layout-view-state-read))
      (herdr-m5-s3-restore--with-layout
       (lambda (layout frame)
         (herdr-layout-restore-view-state layout)
         (should-not (herdr-layout-pending-view-restore layout))
         (herdr-layout-sync-projection
          layout
          (plist-put (herdr-m5-s3-restore--projection)
                     :routing
                     (list :connection-generation 1
                           :subscription-epoch 1
                           :seq 2
                           :state 'ready)))
         (let ((view (herdr-layout-frame-view layout frame)))
           (should (equal (herdr-m5-s3-restore--space-key "space-a")
                          (herdr-layout-frame-view-active-space view)))
           (should-not
            (herdr-layout-frame-view-recent-spaces view))))))))

;;; herdr-m5-s3-view-restore-tests.el ends here
