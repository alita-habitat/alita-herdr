;;; herdr-m5-s3-view-persistence-tests.el --- M5-S3 app View wiring tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 4 application wiring: `herdr-app-stop' writes Layout's local View
;; and `herdr-app-start' (the entry point used by the local configuration's
;; start command) reads it back.  The file lives outside the Core document
;; and outside the Vault, and restore only happens once the shared document
;; is available, so nothing absent from the document is restored.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-app)
(require 'herdr-layout)
(require 'herdr-session-pane-projection)

(defconst herdr-m5-s3-persist--machine "core-persist"
  "Machine id shared by the View persistence tests.")

(defun herdr-m5-s3-persist--pane (id terminal)
  "Return a normalized Terminal Pane node ID using TERMINAL."
  (list :id id
        :type 'block
        :content (list :type 'terminal :terminal terminal)
        :children nil))

(defun herdr-m5-s3-persist--model ()
  "Return the shared model used by the View persistence tests."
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
                             (herdr-m5-s3-persist--pane
                              "p-a1" "term-persist-a1"))))))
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
                             (herdr-m5-s3-persist--pane
                              "p-b1" "term-persist-b1")))))))))

(defun herdr-m5-s3-persist--document ()
  "Return the ready Herdr App document used by the persistence tests."
  (list :machine nil
        :machine-id herdr-m5-s3-persist--machine
        :name "herdr-app"
        :status 'ready
        :version 1
        :shared-model
        (list :schema 'herdr-app-document
              :raw-value '(("spaces" . []))
              :spaces (plist-get (herdr-m5-s3-persist--model) :spaces)
              :unknown nil)))

(defun herdr-m5-s3-persist--projection (&optional seq)
  "Return a Session projection for the persistence tests at SEQ."
  (let ((document (herdr-m5-s3-persist--document)))
    (list :projection-version 1
          :session-id 'herdr-m5-s3-persist-session
          :core (list :id herdr-m5-s3-persist--machine)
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

(defun herdr-m5-s3-persist--space-key (space-id)
  "Return the stable Space key for SPACE-ID."
  (herdr-layout-space-key herdr-m5-s3-persist--machine space-id))

(defun herdr-m5-s3-persist--tab-key (space-id tab-id)
  "Return the stable Tab key for SPACE-ID and TAB-ID."
  (herdr-layout-tab-key
   herdr-m5-s3-persist--machine space-id tab-id))

(defun herdr-m5-s3-persist--pane-key (space-id tab-id pane-id)
  "Return the stable Pane key for SPACE-ID, TAB-ID and PANE-ID."
  (herdr-layout-pane-key
   herdr-m5-s3-persist--machine space-id tab-id pane-id))

(defun herdr-m5-s3-persist--seed (layout frame)
  "Give LAYOUT's View for FRAME a complete non-default selection."
  (let* ((state (herdr-layout--copy-state (herdr-layout--state layout)))
         (view (herdr-layout--frame-view state frame))
         (space-a (herdr-m5-s3-persist--space-key "space-a"))
         (space-b (herdr-m5-s3-persist--space-key "space-b"))
         (tab-a (herdr-m5-s3-persist--tab-key "space-a" "tab-a"))
         (tab-b (herdr-m5-s3-persist--tab-key "space-b" "tab-b"))
         (pane-b1 (herdr-m5-s3-persist--pane-key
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

(defun herdr-m5-s3-persist--temp-file ()
  "Return a fresh temporary View file path."
  (expand-file-name
   "view.eld" (make-temp-file "herdr-m5-s3-persist-" t)))

(defmacro herdr-m5-s3-persist--with-app (layout-variable &rest body)
  "Start a Herdr App, bind LAYOUT-VARIABLE to it and always stop it."
  (declare (indent 1))
  `(unwind-protect
       (let ((app (herdr-app-start
                   'herdr-m5-s3-persist-session
                   'herdr-m5-s3-persist-layout)))
         (setq ,layout-variable (herdr-app-layout app))
         ,@body)
     (ignore-errors (tab-bar-mode -1))
     (setq alita-herdr-layout-mode nil)))

;;; Stop writes the local View

(ert-deftest herdr-m5-s3-app-stop-saves-local-view ()
  "Stopping the App writes Layout's local View to the local file."
  (let* ((file (herdr-m5-s3-persist--temp-file))
         (herdr-layout-view-state-file file)
         layout)
    (unwind-protect
        (progn
          (herdr-m5-s3-persist--with-app layout
            (herdr-layout-sync-projection
             layout (herdr-m5-s3-persist--projection))
            (herdr-m5-s3-persist--seed layout (selected-frame))
            (should-not (file-exists-p file))
            (herdr-app-stop))
          (should (file-exists-p file))
          (let ((data (herdr-layout-view-state-read file)))
            (should data)
            (should (equal (herdr-m5-s3-persist--space-key "space-b")
                           (plist-get data :active-space)))
            (should
             (equal (herdr-m5-s3-persist--tab-key "space-a" "tab-a")
                    (plist-get
                     (cl-find-if
                      (lambda (entry)
                        (equal (herdr-m5-s3-persist--space-key "space-a")
                               (plist-get entry :space-key)))
                      (plist-get data :space-tabs))
                     :tab-key)))
            (should
             (equal
              (herdr-m5-s3-persist--pane-key "space-b" "tab-b" "p-b1")
              (plist-get
               (cl-find-if
                (lambda (entry)
                  (equal (herdr-m5-s3-persist--tab-key "space-b" "tab-b")
                         (plist-get entry :tab-key)))
                (plist-get data :tab-focus))
               :pane-key)))
            (should (equal '("Alpha")
                           (mapcar
                            (lambda (entry) (plist-get entry :name))
                            (plist-get data :recent-spaces))))))
      (when (file-exists-p file)
        (ignore-errors (delete-file file))))))

;;; Start restores the local View

(ert-deftest herdr-m5-s3-app-start-restores-local-view ()
  "Starting the App restores the saved local View once the document loads."
  (let* ((file (herdr-m5-s3-persist--temp-file))
         (herdr-layout-view-state-file file)
         layout)
    (unwind-protect
        (progn
          ;; Write a View the way an earlier session would have left it.
          (let ((view (herdr-layout--frame-view-create nil))
                (space-a (herdr-m5-s3-persist--space-key "space-a"))
                (space-b (herdr-m5-s3-persist--space-key "space-b"))
                (tab-a (herdr-m5-s3-persist--tab-key "space-a" "tab-a"))
                (tab-b (herdr-m5-s3-persist--tab-key "space-b" "tab-b"))
                (pane-b1
                 (herdr-m5-s3-persist--pane-key
                  "space-b" "tab-b" "p-b1")))
            (herdr-layout--frame-view-space-tab-put view space-a tab-a)
            (herdr-layout--frame-view-space-tab-put view space-b tab-b)
            (setf (herdr-layout-frame-view-active-space view)
                  (copy-tree space-b t)
                  (herdr-layout-frame-view-current-tab-key view)
                  (copy-tree tab-b t)
                  (herdr-layout-frame-view-focused-pane view)
                  (copy-tree pane-b1 t))
            (herdr-layout--frame-view-set-tab-focus
             view tab-b pane-b1)
            (herdr-layout--frame-view-recent-insert
             view "Alpha" "/tmp/alpha")
            (should (herdr-layout-view-state-write view file)))
          (herdr-m5-s3-persist--with-app layout
            ;; The App start reads the file and keeps it pending until a
            ;; document arrives; nothing is invented before that.
            (should (herdr-layout-pending-view-restore layout))
            (herdr-layout-sync-projection
             layout (herdr-m5-s3-persist--projection 2))
            (should-not (herdr-layout-pending-view-restore layout))
            (let ((view (herdr-layout-frame-view layout (selected-frame))))
              (should (equal (herdr-m5-s3-persist--space-key "space-b")
                             (herdr-layout-frame-view-active-space view)))
              (should
               (equal (herdr-m5-s3-persist--tab-key "space-b" "tab-b")
                      (herdr-layout-frame-view-active-tab-key
                       view (herdr-m5-s3-persist--space-key "space-b"))))
              (should
               (equal (herdr-m5-s3-persist--tab-key "space-a" "tab-a")
                      (herdr-layout-frame-view-active-tab-key
                       view (herdr-m5-s3-persist--space-key "space-a"))))
              (should (equal (herdr-m5-s3-persist--pane-key
                              "space-b" "tab-b" "p-b1")
                             (herdr-layout-frame-view-focused-pane view)))
              (should (equal '("Alpha")
                             (mapcar
                              (lambda (entry) (plist-get entry :name))
                              (herdr-layout-frame-view-recent-spaces
                               view)))))
            (herdr-app-stop)))
      (when (file-exists-p file)
        (ignore-errors (delete-file file))))))

(ert-deftest herdr-m5-s3-app-start-without-view-file-uses-defaults ()
  "Starting with no View file keeps the default View and starts cleanly."
  (let* ((file (herdr-m5-s3-persist--temp-file))
         (herdr-layout-view-state-file file)
         layout)
    (unwind-protect
        (progn
          (should-not (file-exists-p file))
          (herdr-m5-s3-persist--with-app layout
            (should-not (herdr-layout-pending-view-restore layout))
            (herdr-layout-sync-projection
             layout (herdr-m5-s3-persist--projection))
            (let ((view (herdr-layout-frame-view layout (selected-frame))))
              (should (equal (herdr-m5-s3-persist--space-key "space-a")
                             (herdr-layout-frame-view-active-space view)))
              (should-not
               (herdr-layout-frame-view-recent-spaces view)))
            (herdr-app-stop)))
      (when (file-exists-p file)
        (ignore-errors (delete-file file))))))

;;; herdr-m5-s3-view-persistence-tests.el ends here
