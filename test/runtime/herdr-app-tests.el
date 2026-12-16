;;; herdr-app-tests.el --- Manifest and singleton app tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Test the only cross-layer manifest and the composition-root lifecycle.

;;; Code:

(require 'ert)
(require 'herdr-app)
(require 'herdr-test-helper)

(ert-deftest herdr-test-binding-manifest-is-unique-and-complete ()
  "The manifest contains each required control edge exactly once."
  (let ((ids (mapcar (lambda (spec) (plist-get spec :id))
                     herdr-app-binding-manifest)))
    (should (= (length ids) (length (delete-dups (copy-sequence ids)))))
    (dolist (expected
             '(transport-message transport-closed transport-error
               session-notification bridge-lifecycle layout-focus-hook
               layout-file-notify command-submit))
      (should (memq expected ids)))
    (dolist (spec herdr-app-binding-manifest)
      (should (herdr-app-binding-valid-p spec)))
    (should (herdr-app-edge-allowed-p 'transport 'session
                                      'transport/message))
    (should-not (herdr-app-edge-allowed-p 'transport 'layout
                                          'transport/message))))

(ert-deftest herdr-test-binding-rejects-invalid-specs ()
  "Unknown IDs, bad edges and unauthorized types are rejected."
  (should-error
   (herdr-app-validate-binding
    '(:id unknown :source transport :target session
      :lifecycle connection :event-types (transport/message)))
   :type 'herdr-binding-unregistered)
  (let ((wrong-target
         '(:id transport-message :source transport :target layout
           :lifecycle connection :event-types (transport/message)))
        (wrong-source
         '(:id transport-message :source commands :target session
           :lifecycle connection :event-types (transport/message)))
        (wrong-type
         '(:id transport-message :source transport :target session
           :lifecycle connection :event-types (command/submit))))
    (should-error (herdr-app-validate-binding wrong-target)
                  :type 'herdr-binding-error)
    (should-error (herdr-app-validate-binding wrong-source)
                  :type 'herdr-binding-error)
    (should-error (herdr-app-validate-binding wrong-type)
                  :type 'herdr-binding-error)))

(ert-deftest herdr-test-binding-lifecycle-and-stale-generation ()
  "Duplicate installation, stale callbacks and scoped unbinding are enforced."
  (let* ((runtime (herdr-test--runtime))
         (event (herdr-fixture-event
                 1 'transport/message 'transport '(:message hello) 's1
                 '(:connection-generation 2))))
    (herdr-runtime-register-dispatch
     runtime 'transport/message 'session (lambda (_event) nil))
    (herdr-app-install-binding runtime 'transport-message 2 'connection-1)
    (should-error
     (herdr-app-install-binding runtime 'transport-message 2 'connection-1)
     :type 'herdr-binding-duplicate)
    (should-error
     (herdr-app-dispatch-binding
      runtime 'transport-message event 1 'connection-1)
     :type 'herdr-binding-stale)
    (should (equal
             (herdr-app-dispatch-binding
              runtime 'transport-message event 2 'connection-1)
             event))
    (should-error
     (herdr-app-dispatch-binding
      runtime 'transport-message
      (herdr-fixture-event
       3 'transport/message 'transport nil 's1
       '(:connection-generation 3))
      2 'connection-1)
     :type 'herdr-binding-stale)
    (herdr-app-install-binding runtime 'transport-message 1 'connection-2)
    (let ((accepted
           (herdr-fixture-event
            4 'transport/message 'transport '(:message hello) 's1
            '(:connection-generation 1))))
      (should (equal (herdr-app-dispatch-binding
                      runtime 'transport-message accepted 1 'connection-2)
                     accepted))
      (should-error
       (herdr-app-dispatch-binding
        runtime 'transport-message
        (herdr-fixture-event
         5 'transport/message 'transport nil 's1
         '(:connection-generation 2))
        1 'connection-2)
       :type 'herdr-binding-stale))
    (should (= (herdr-app-unbind-lifecycle
                runtime 'connection 'connection-1)
               1))
    (should (= (length (herdr-runtime-bindings runtime)) 1))
    (herdr-app-unbind-lifecycle runtime 'connection 'connection-2)
    (should-not (herdr-runtime-bindings runtime))))

(ert-deftest herdr-test-app-single-runtime-session-layout ()
  "Start creates exactly one runtime, session and active layout."
  (unwind-protect
      (let ((app (herdr-app-start 'app-session 'app-layout)))
        (should (herdr-app-active-p))
        (should (herdr-runtime-p (herdr-app-runtime app)))
        (should (eq (herdr-session-id (herdr-app-session app))
                    'app-session))
        (should (eq (herdr-layout-id (herdr-app-layout app))
                    'app-layout))
        (should-error (herdr-app-start 'other-session 'other-layout)
                      :type 'herdr-app-already-initialized))
    (herdr-app-stop)
    (should-not (herdr-app-active-p))))

(ert-deftest herdr-test-app-command-rejects-unregistered-command ()
  "An unregistered command is rejected by the Runtime command dispatcher."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (runtime (herdr-app-runtime app))
             (session (herdr-app-session app))
             (layout (herdr-app-layout app)))
        (let ((layout-event (herdr-layout-last-event layout))
              (layout-state (herdr-layout-ui-state layout)))
          (herdr-command-submit 'test-command '(:arg value) 'corr-1
                                '(:window-id 3))
          (should-not (herdr-session-last-event session))
          (should (equal (herdr-layout-last-event layout) layout-event))
          (should (eq (herdr-layout-ui-state layout) layout-state))
          (should (= (length (herdr-runtime-last-result runtime)) 1))
          (should (= (length (herdr-runtime-errors runtime)) 1))
          (should (eq (plist-get (car (herdr-runtime-errors runtime))
                                 :condition)
                      'herdr-commands-unknown-command))))
    (herdr-app-stop)))

;;; herdr-app-tests.el ends here

(ert-deftest herdr-test-document-with-tab-appends-one-tab ()
  "Tab creation appends a real Tab and preserves existing document data."
  (let* ((raw
          (list
           (cons "version" 7)
           (cons "spaces"
                 (vector
                  (list (cons "id" "space-a")
                        (cons "name" "Alpha")
                        (cons "folder" "/tmp/a")
                        (cons "tabs"
                              (vector
                               (list (cons "id" "tab-old")
                                     (cons "name" "main")
                                     (cons "root"
                                           (list (cons "id" "root-old")
                                                 (cons "type" "row")
                                                 (cons "children" []))))))
                        (cons "future" "kept"))))))
         (updated
          (herdr-app--document-with-tab
           raw "space-a" "tab-new" "Docs" "pane-new" "term-9"))
         (spaces (cdr (assoc-string "spaces" updated)))
         (space (aref spaces 0))
         (tabs (cdr (assoc-string "tabs" space)))
         (tab (aref tabs 1))
         (root (cdr (assoc-string "root" tab)))
         (block (aref (cdr (assoc-string "children" root)) 0)))
    (should (= 2 (length tabs)))
    (should (equal "tab-old" (cdr (assoc-string "id" (aref tabs 0)))))
    (should (equal "tab-new" (cdr (assoc-string "id" tab))))
    (should (equal "Docs" (cdr (assoc-string "name" tab))))
    (should (equal "pane-new" (cdr (assoc-string "id" block))))
    (should (equal "term-9"
                   (cdr (assoc-string "terminal"
                                      (cdr (assoc-string "content" block))))))
    (should (equal "kept" (cdr (assoc-string "future" space))))
    (should (= 7 (cdr (assoc-string "version" updated))))
    ;; The original raw value is not mutated.
    (should (= 1 (length (cdr (assoc-string "tabs" (aref (cdr (assoc-string "spaces" raw)) 0))))))))



(ert-deftest herdr-test-tab-new-effect-uses-terminal-run-and-document ()
  "tab-new starts a Terminal and writes a Tab; it never simulates a split."
  (let* ((app (herdr-app--make :session 'session
                              :transport 'transport))
         (space-key '(:machine-id "core-1" :space-id "space-a"))
         (space (list :space-key space-key
                      :name "Alpha"
                      :folder "/tmp/alpha"
                      :tabs nil))
         (raw
          (list
           (cons "version" 4)
           (cons "spaces"
                 (vector
                  (list
                   (cons "id" "space-a")
                   (cons "name" "Alpha")
                   (cons "folder" "/tmp/alpha")
                   (cons "tabs"
                         (vector
                          (list (cons "id" "tab-old")
                                (cons "name" "main")
                                (cons "root"
                                      (list (cons "id" "r")
                                            (cons "type" "row")
                                            (cons "children" [])))))))))))
         (slot (herdr-session-app-document-create :name "herdr-app"))
         (written nil)
         (pending nil)
         (cwd nil)
         (killed nil))
    (setf (herdr-session-app-document-raw-value slot) raw
          (herdr-session-app-document-version slot) 4
          (herdr-session-app-document-status slot) 'ready)
    (cl-letf
        (((symbol-function 'herdr-app--ensure-active)
          (lambda (app) app))
         ((symbol-function 'herdr-layout-frame-mode-active-p)
          (lambda (_frame) t))
         ((symbol-function 'herdr-session-pane-projection)
          (lambda (_session)
            (list :spaces (list space))))
         ((symbol-function 'herdr-session-pane-projection-space)
          (lambda (_projection _key) space))
         ((symbol-function 'herdr-app--pane-slot-for-machine-id)
          (lambda (_session _machine) slot))
         ((symbol-function 'herdr-app--new-space-id)
          (lambda (kind)
            (if (equal kind "tab") "tab-new" "pane-new")))
         ((symbol-function 'herdr-app--pane-run-terminal)
          (lambda (_app target)
            (setq cwd (plist-get target :cwd))
            "term-new"))
         ((symbol-function 'herdr-app--kill-terminal)
          (lambda (&rest _arguments) (setq killed t)))
         ((symbol-function 'herdr-session-request-document-set)
          (lambda (_session machine name value version)
            (setq written
                  (list :machine machine :name name
                        :value value :version version))))
         ((symbol-function 'herdr-app--pending-tab-select-add)
          (lambda (_app machine space-id tab-id frame)
            (setq pending (list machine space-id tab-id frame))))
         ((symbol-function 'herdr-app-pane-split)
          (lambda (&rest _arguments)
            (error "tab-new must not call pane-split"))))
      (herdr-app--command-effect-tab-new
       app (list :space-key space-key :name "Docs"))
      (should written)
      (should-not killed)
      (should (equal (expand-file-name "/tmp/alpha") cwd))
      (should (= 4 (plist-get written :version)))
      (should (equal "herdr-app" (plist-get written :name)))
      (should (equal "core-1" (plist-get written :machine)))
      (should (equal (list "core-1" "space-a" "tab-new")
                     (list (nth 0 pending) (nth 1 pending) (nth 2 pending))))
      (let* ((spaces
              (cdr (assoc-string "spaces" (plist-get written :value))))
             (tabs
              (cdr (assoc-string "tabs" (aref spaces 0))))
             (tab (aref tabs 1))
             (root (cdr (assoc-string "root" tab)))
             (block (aref (cdr (assoc-string "children" root)) 0)))
        (should (= 2 (length tabs)))
        (should (equal "tab-new" (cdr (assoc-string "id" tab))))
        (should (equal "Docs" (cdr (assoc-string "name" tab))))
        (should (equal "pane-new" (cdr (assoc-string "id" block))))
        (should (equal "term-new"
                       (cdr (assoc-string
                             "terminal"
                             (cdr (assoc-string "content" block))))))))))

(ert-deftest herdr-test-pending-tab-select-resolves-after-loaded ()
  "A new Tab is selected only after its authoritative document arrives."
  (let* ((frame (selected-frame))
         (pending (list :machine-id "core-1"
                        :space-id "space-a"
                        :tab-id "tab-new"
                        :frame frame))
         (app (herdr-app--make
               :pending-tab-selects (list pending)))
         (data
          (list :machine-id "core-1"
                :shared-model
                (list :spaces
                      (list (list :id "space-a"
                                  :tabs
                                  (list (list :id "tab-old")
                                        (list :id "tab-new")))))))
         (selected nil))
    (cl-letf
        (((symbol-function 'herdr-app--submit-layout-interaction)
          (lambda (_app kind key space-key target-frame)
            (setq selected (list kind key space-key target-frame)))))
      (herdr-app--resolve-pending-tab-selects app data)
      (should (eq 'tab (nth 0 selected)))
      (should (equal "tab-new" (plist-get (nth 1 selected) :tab-id)))
      (should (equal "space-a" (plist-get (nth 2 selected) :space-id)))
      (should (eq frame (nth 3 selected)))
      (should-not (herdr-app-pending-tab-selects app))
      ;; A document without the Tab leaves the intent pending.
      (setf (herdr-app-pending-tab-selects app) (list pending))
      (setq selected nil)
      (herdr-app--resolve-pending-tab-selects
       app (list :machine-id "core-1"
                 :shared-model
                 (list :spaces
                       (list (list :id "space-a"
                                   :tabs
                                   (list (list :id "tab-old")))))))
      (should-not selected)
      (should (= 1 (length (herdr-app-pending-tab-selects app)))))))

(ert-deftest herdr-test-document-rename-preserves-objects ()
  "Renaming changes only the name cell and keeps IDs and root structure."
  (let* ((raw
          (herdr-app--document-with-space
           (list (cons "spaces" []))
           "space-a" "Old Space" "/tmp/a"
           "tab-a" "Old Tab" "pane-a" "term-a"))
         (space
          (aref (cdr (assoc-string "spaces" raw)) 0))
         (tab
          (aref (cdr (assoc-string "tabs" space)) 0))
         (root-before (copy-tree
                       (cdr (assoc-string "root" tab)) t))
         (_ (nconc space (list (cons "unknown" "kept"))))
         (space-renamed
          (herdr-app--document-rename-space raw "space-a" "New Space"))
         (tab-renamed
          (herdr-app--document-rename-tab raw "space-a" "tab-a" "New Tab"))
         (renamed-space
          (aref (cdr (assoc-string "spaces" space-renamed)) 0))
         (renamed-tab
          (aref (cdr (assoc-string "tabs" renamed-space)) 0))
         (tab-in-place
          (aref
           (cdr (assoc-string
                 "tabs"
                 (aref (cdr (assoc-string "spaces" tab-renamed)) 0)))
           0)))
    (should (equal "New Space"
                   (cdr (assoc-string "name" renamed-space))))
    (should (equal "space-a"
                   (cdr (assoc-string "id" renamed-space))))
    (should (equal "/tmp/a"
                   (cdr (assoc-string "folder" renamed-space))))
    (should (equal "kept"
                   (cdr (assoc-string "unknown" renamed-space))))
    (should (equal "New Tab"
                   (cdr (assoc-string "name" tab-in-place))))
    (should (equal "tab-a"
                   (cdr (assoc-string "id" tab-in-place))))
    (should (equal root-before
                   (cdr (assoc-string "root" tab-in-place))))
    (should (equal root-before
                   (cdr (assoc-string "root" renamed-tab))))
    ;; Original raw is untouched after the rename copy.
    (should (equal "Old Space"
                   (cdr (assoc-string "name" space))))
    (should (equal "Old Tab"
                   (cdr (assoc-string "name" tab))))))

(provide 'herdr-app-tests)
