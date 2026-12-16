;;; herdr-m3-b1-startup-readiness-tests.el --- M3-B1 startup readiness -*- lexical-binding: t; -*-

;;; Commentary:

;; Regression coverage for all-or-none Space adoption across every relevant
;; Herdr App document already present in the Session projection.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)
(require 'herdr-test-helper)

(defconst herdr-m3-b1-readiness--context
  '(:connection-generation 1 :subscription-epoch 1))

(defun herdr-m3-b1-readiness--event
    (event-id type source payload)
  "Return a Layout control EVENT."
  (list :event-id event-id
        :type type
        :source source
        :session-id 's1
        :payload payload
        :context herdr-m3-b1-readiness--context))

(defun herdr-m3-b1-readiness--notification
    (event-id notification-type data)
  "Return a Session notification EVENT."
  (herdr-m3-b1-readiness--event
   event-id 'session/notification 'session
   (list :notification-type notification-type
         :data data)))

(defun herdr-m3-b1-readiness--commit (layout event)
  "Submit and commit EVENT to LAYOUT."
  (let ((result (herdr-layout-submit-event layout event)))
    (herdr-layout--commit-result layout result)
    result))

(defun herdr-m3-b1-readiness--root ()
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

(defun herdr-m3-b1-readiness--space (id name)
  "Return a normalized Space ID named NAME with one empty Tab."
  (list :id id
        :name name
        :folder (format "/tmp/%s" id)
        :tabs
        (list
         (list :id (concat id "-tab")
               :name "main"
               :root (herdr-m3-b1-readiness--root)
               :raw nil
               :unknown nil))
        :raw nil
        :unknown nil))

(defun herdr-m3-b1-readiness--document
    (machine machine-id version seq status spaces &optional name)
  "Return document notification DATA.
MACHINE and NAME identify the document, while MACHINE-ID is its stable
machine scope.  SPACES participate only for a ready loaded model."
  (list :machine machine
        :machine-id machine-id
        :name name
        :status status
        :version version
        :dirty nil
        :loading (eq status 'loading)
        :error nil
        :seq seq
        :shared-model
        (and (eq status 'ready)
             (list :schema 'herdr-app-document
                   :raw-value '(("spaces" . []))
                   :spaces (copy-tree spaces t)
                   :unknown nil))))

(defun herdr-m3-b1-readiness--state
    (layout event-id machine machine-id version seq status
            &optional name)
  "Submit document state STATUS for MACHINE."
  (herdr-m3-b1-readiness--commit
   layout
   (herdr-m3-b1-readiness--notification
    event-id 'session-document-state
    (herdr-m3-b1-readiness--document
     machine machine-id version seq status nil name))))

(defun herdr-m3-b1-readiness--loaded
    (layout event-id machine machine-id version seq spaces
            &optional name)
  "Submit authoritative loaded model for MACHINE."
  (herdr-m3-b1-readiness--commit
   layout
   (herdr-m3-b1-readiness--notification
    event-id 'session-document-loaded
    (herdr-m3-b1-readiness--document
     machine machine-id version seq 'ready spaces name))))

(defun herdr-m3-b1-readiness--space-tabs (frame)
  "Return FRAME's Space tabs."
  (cl-remove-if-not
   #'herdr-layout-tab-space-p
   (herdr-layout--tab-bar-entries frame)))

(defun herdr-m3-b1-readiness--tab-for-space
    (frame machine-id space-id)
  "Return FRAME's Space tab for MACHINE-ID and SPACE-ID."
  (let ((key (herdr-layout-space-key machine-id space-id)))
    (cl-find-if
     (lambda (tab)
       (equal key (herdr-layout-tab-space-key tab)))
     (herdr-m3-b1-readiness--space-tabs frame))))

(defun herdr-m3-b1-readiness--cleanup (layout frame)
  "Release LAYOUT and FRAME test state."
  (when (frame-live-p frame)
    (herdr-layout-deactivate-frame frame))
  (when layout
    (ignore-errors (herdr-layout-close-tree layout)))
  (when (boundp 'tab-bar-mode)
    (ignore-errors (tab-bar-mode -1)))
  (setq alita-herdr-layout-mode nil)
  (herdr-layout--remove-hooks))

(defmacro herdr-m3-b1-readiness--with-active-layout (&rest body)
  "Run BODY with one active Layout on the selected frame."
  `(let* ((frame (selected-frame))
          (layout (herdr-layout-create 'm3-b1-readiness)))
     (unwind-protect
         (progn
           (with-selected-frame frame
             (switch-to-buffer "*scratch*")
             (herdr-layout-activate-frame layout frame))
           ,@body)
       (herdr-m3-b1-readiness--cleanup layout frame))))

(ert-deftest herdr-m3-b1-startup-waits-for-all-relevant-documents ()
  "A loaded document does not publish while another app document loads."
  (herdr-m3-b1-readiness--with-active-layout
   (let* ((frame (selected-frame))
          (ordinary (herdr-layout--current-tab frame))
          (ordinary-buffer (window-buffer (selected-window))))
     (herdr-m3-b1-readiness--state
      layout 1 "core-m3b1" "core-m3b1" 0 1 'loading "herdr-app")
     (herdr-m3-b1-readiness--state
      layout 2 "core-remote" "core-remote" 0 2 'loading "herdr-app")
     (herdr-m3-b1-readiness--loaded
      layout 3 "core-m3b1" "core-m3b1" 1 3
      (list (herdr-m3-b1-readiness--space "s1" "Alpha"))
      "herdr-app")
     (should (= 0
                (length
                 (herdr-m3-b1-readiness--space-tabs frame))))
     (should (herdr-layout--current-tab frame))
     (should-not
      (herdr-layout-tab-space-key
       (herdr-layout--current-tab frame)))
     ;; The second loaded document releases the gate with the full union.
     (herdr-m3-b1-readiness--loaded
      layout 4 "core-remote" "core-remote" 1 4
      (list (herdr-m3-b1-readiness--space "r1" "Remote"))
      "herdr-app")
     (should (= 2
                (length
                 (herdr-m3-b1-readiness--space-tabs frame))))
     (should
      (herdr-m3-b1-readiness--tab-for-space frame "core-m3b1" "s1"))
     (should
      (herdr-m3-b1-readiness--tab-for-space frame "core-remote" "r1"))
     (should
      (equal "Alpha"
             (herdr-layout-tab-name
              (herdr-m3-b1-readiness--tab-for-space
               frame "core-m3b1" "s1"))))
     (should-not
      (herdr-layout-tab-space-key
       (herdr-layout--current-tab frame)))
     (should (equal ordinary (herdr-layout--current-tab frame)))
     (should (eq frame (selected-frame)))
     (should
      (eq ordinary-buffer (window-buffer (selected-window))))
     ;; Repeated authority remains idempotent.
     (herdr-m3-b1-readiness--loaded
      layout 5 "core-remote" "core-remote" 1 5
      (list (herdr-m3-b1-readiness--space "r1" "Remote"))
      "herdr-app")
     (should (= 2
                (length
                 (herdr-m3-b1-readiness--space-tabs frame))))
     (should-not
      (herdr-layout-tab-space-key
       (herdr-layout--current-tab frame))))))

(ert-deftest herdr-m3-b1-unavailable-unrelated-document-preserves-tabs ()
  "Unavailable or errored machines retain their previously adopted Tabs."
  (herdr-m3-b1-readiness--with-active-layout
   (let ((frame (selected-frame)))
     (herdr-m3-b1-readiness--loaded
      layout 1 "core-m3b1" "core-m3b1" 1 1
      (list (herdr-m3-b1-readiness--space "s1" "Alpha")))
     (herdr-m3-b1-readiness--loaded
      layout 2 "core-remote" "core-remote" 1 2
      (list (herdr-m3-b1-readiness--space "r1" "Remote")))
     (should (= 2
                (length
                 (herdr-m3-b1-readiness--space-tabs frame))))
     ;; An unavailable peer no longer contributes entries, but its tab is
     ;; outside the ready deletion authority and must survive.
     (herdr-m3-b1-readiness--state
      layout 3 "core-remote" "core-remote" 1 3 'unavailable
      "herdr-app")
     (herdr-m3-b1-readiness--loaded
      layout 4 "core-m3b1" "core-m3b1" 2 4
      (list
       (herdr-m3-b1-readiness--space "s1" "Alpha renamed")
       (herdr-m3-b1-readiness--space "s2" "Second")))
     (should (= 3
                (length
                 (herdr-m3-b1-readiness--space-tabs frame))))
     (should
      (herdr-m3-b1-readiness--tab-for-space frame "core-remote" "r1"))
     (should
      (herdr-m3-b1-readiness--tab-for-space frame "core-m3b1" "s2"))
     ;; Error uses the same preservation rule.
     (herdr-m3-b1-readiness--state
      layout 5 "core-remote" "core-remote" 1 5 'error
      "herdr-app")
     (herdr-m3-b1-readiness--loaded
      layout 6 "core-m3b1" "core-m3b1" 3 6
      (list
       (herdr-m3-b1-readiness--space "s1" "Alpha latest")
       (herdr-m3-b1-readiness--space "s2" "Second")))
     (should (= 3
                (length
                 (herdr-m3-b1-readiness--space-tabs frame))))
     (should
      (herdr-m3-b1-readiness--tab-for-space frame "core-remote" "r1"))
     (should
      (equal "Alpha latest"
             (herdr-layout-tab-name
              (herdr-m3-b1-readiness--tab-for-space
               frame "core-m3b1" "s1"))))
     ;; Replaying authority does not duplicate any surviving tab.
     (herdr-m3-b1-readiness--loaded
      layout 7 "core-m3b1" "core-m3b1" 3 7
      (list
       (herdr-m3-b1-readiness--space "s1" "Alpha latest")
       (herdr-m3-b1-readiness--space "s2" "Second")))
     (should (= 3
                (length
                 (herdr-m3-b1-readiness--space-tabs frame)))))))

(provide 'herdr-m3-b1-startup-readiness-tests)
;;; herdr-m3-b1-startup-readiness-tests.el ends here
