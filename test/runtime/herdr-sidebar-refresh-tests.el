;;; herdr-sidebar-refresh-tests.el --- Session to sidebar regression -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'herdr-emacs)

(defun herdr-test-sidebar-record (title status)
  "Return live Terminal facts with TITLE and STATUS."
  (list :key (herdr-session-terminal-key "core" "t1")
        :address "t1" :unqualified-address "t1" :core-id "core"
        :turn 1 :state 'live :availability 'available :status status :title title))

(defun herdr-test-sidebar-start (app &optional raw routing)
  "Show one working terminal in APP with RAW document data and ROUTING."
  (let* ((record (herdr-test-sidebar-record "Initial" "working"))
         (documents
          (list (list :machine-id "core" :name "herdr-app" :status 'ready
                      :version 1 :raw-value raw :shared-model
                      (herdr-session-shared-model-normalize
                       (concat "{\"spaces\":[{\"id\":\"space\",\"name\":\"Alpha\","
                               "\"tabs\":[{\"id\":\"tab\",\"name\":\"main\","
                               "\"root\":{\"id\":\"pane\",\"type\":\"block\","
                               "\"content\":{\"terminal\":\"t1\"}}}]}]}")))))
         (terminals (list (list :key (plist-get record :key) :record record)))
         (agents (list (herdr-session-terminal-agent record))))
    (herdr-layout-sync-projection
     (herdr-app-layout app)
     (list :projection-version 1 :routing (or routing '(:seq 1 :state ready))
           :documents documents :terminals terminals :agents agents
           :pane-projection (herdr-session-pane-projection-build
                             documents terminals agents)))))

(defun herdr-test-sidebar-send (app seq kind title status)
  "Deliver SEQ, KIND, TITLE and STATUS via APP's notification binding."
  (let* ((record (herdr-test-sidebar-record title status))
         (agent (herdr-session-terminal-agent record))
         (data (list :transition (list :kind kind) :terminal "t1"
                     :key (plist-get record :key) :seq seq :record record
                     :agent agent :agent-present (and agent t))))
    (herdr-app-dispatch-descriptor
     (herdr-app-runtime app) 'session-notification
     (list :type 'session/notification :source 'session :session-id 'sidebar
           :payload (list :notification-type 'session-terminal-transition
                          :data data))
     1 'sidebar)))

(ert-deftest herdr-test-sidebar-sync-stall-snapshot-scope ()
  "Only a fresh routing scope can restart the sequence."
  (save-window-excursion
    (let* ((app (herdr-app-start 'sidebar 'sidebar))
           (layout (herdr-app-layout app)))
      (unwind-protect
          (cl-labels ((snapshot (generation epoch seq)
                        (herdr-test-sidebar-start
                         app nil (list :connection-generation generation
                                       :subscription-epoch epoch :seq seq :state 'ready)))
                      (sequence-number ()
                        (herdr-layout-ui-session-seq (herdr-layout-ui-state layout))))
            (snapshot 1 1 10)
            (snapshot 2 2 10)
            (should (= 2 (herdr-layout-ui-connection-generation
                          (herdr-layout-ui-state layout))))
            (snapshot 1 1 100)
            (should (= 10 (sequence-number)))
            (snapshot 3 3 0)
            (should (zerop (sequence-number)))
            (herdr-test-sidebar-send app 1 'title "Fresh" "working")
            (snapshot 3 3 1)
            (snapshot 3 2 100)
            (with-current-buffer herdr-layout-side-window-buffer-name
              (should (string-match-p "Fresh" (buffer-string))))
            (snapshot 3 4 0)
            (should (zerop (sequence-number))))
        (herdr-app-stop)))))

(ert-deftest herdr-test-sidebar-title-allocation-scales-with-one-snapshot ()
  "An unrelated document extension should cost less than two full copies."
  (save-window-excursion
    (let ((size 10000))
      (cl-labels
          ((measure (raw)
             (let ((app (herdr-app-start 'sidebar 'sidebar)))
               (unwind-protect
                   (progn
                     (herdr-test-sidebar-start app raw)
                     (herdr-test-sidebar-send app 2 'title "Warm" "working")
                     (let* ((before (car (memory-use-counts)))
                            (_ (herdr-test-sidebar-send app 3 'title "Next" "working"))
                            (cost (- (car (memory-use-counts)) before)))
                       (should-not (herdr-runtime-errors (herdr-app-runtime app)))
                       (with-current-buffer herdr-layout-side-window-buffer-name
                         (should (string-match-p "Next" (buffer-string))))
                       cost))
                 (herdr-app-stop)))))
        (let ((small (measure nil))
              (large (measure (list (cons 'extension (make-list size 1))))))
          (should (< (- large small) (* 2 size))))))))

(ert-deftest herdr-test-sidebar-title-updates-both-hits-in-place ()
  (save-window-excursion
    (let (touched
          (builds 0)
          (app (herdr-app-start 'sidebar 'sidebar))
          (zones (list herdr-layout-side-window-buffer-name
                       herdr-layout-side-window-agents-buffer-name)))
      (unwind-protect
          (progn
            (herdr-test-sidebar-start app)
            (dolist (zone zones)
              (with-current-buffer zone
                (should (string-match-p "Initial" (buffer-string)))
                (add-hook 'before-change-functions
                          (lambda (beg _end)
                            (when (= beg 1) (push (buffer-name) touched)))
                          nil t)))
            (let ((counter (lambda (&rest _) (cl-incf builds))))
              (advice-add 'herdr-layout-side-window-model :before counter)
              (unwind-protect
                  (progn
                    (herdr-test-sidebar-send app 2 'title "Spin" "working")
                    (herdr-test-sidebar-send app 3 'title "Final" "working")
                    (herdr-test-sidebar-send app 2 'title "Stale" "working"))
                (advice-remove 'herdr-layout-side-window-model counter)))
            (should (zerop builds))
            (should-not (herdr-runtime-errors (herdr-app-runtime app)))
            (should-not touched)
            (dolist (zone zones)
              (with-current-buffer zone
                (goto-char (point-min))
                (should (search-forward "Final" nil t))
                (should (equal "pane" (plist-get (plist-get
                                                 (herdr-layout-side-window-hit-at-pos
                                                  (1- (point))) :pane-key)
                                                :pane-id))))))
        (herdr-app-stop)))))

(ert-deftest herdr-test-sidebar-done-survives-title ()
  "Same-turn completion stays visible across titles until seen."
  (dolist (herdr-layout-side-window-width '(40 22))
    (save-window-excursion
      (let ((app (herdr-app-start 'sidebar 'sidebar)))
        (unwind-protect
            (cl-labels ((check (title face)
                          (with-current-buffer herdr-layout-side-window-agents-buffer-name
                            (goto-char (point-min))
                            (should (search-forward title nil t))
                            (should (memq face (flatten-tree
                                                (get-text-property
                                                 (+ 2 (line-beginning-position)) 'face))))
                            (should (string-match-p
                                     (if (eq face 'herdr-layout-side-window-done-face)
                                         "DONE  1" "IDLE  1")
                                     (buffer-string)))
                            (should (eq (and (string-match-p " · Done" (buffer-string)) t)
                                        (and (> herdr-layout-side-window-width 22)
                                             (eq face 'herdr-layout-side-window-done-face)))))))
              (herdr-test-sidebar-start app)
              (herdr-test-sidebar-send app 2 'status "Initial" "idle")
              (check "Initial" 'herdr-layout-side-window-done-face)
              (herdr-test-sidebar-send app 3 'title "Final" "idle")
              (check "Final" 'herdr-layout-side-window-done-face)
              (herdr-layout-side-window--mark-agent-seen
               (herdr-session-terminal-key "core" "t1") 1)
              (check "Final" 'herdr-layout-side-window-idle-face))
          (herdr-app-stop))))))

(ert-deftest herdr-test-sidebar-error-visible-in-waiting-group ()
  "A blocked Agent that fails stays in Waiting and visibly reports Error."
  (dolist (herdr-layout-side-window-width '(40 22))
    (save-window-excursion
      (let ((app (herdr-app-start 'sidebar 'sidebar)))
        (unwind-protect
            (progn
              (herdr-test-sidebar-start app)
              (herdr-test-sidebar-send app 2 'status "Initial" "blocked")
              (with-current-buffer herdr-layout-side-window-agents-buffer-name
                (let ((blocked (buffer-substring-no-properties (point-min) (point-max))))
                  (should (string-match-p "WAITING" blocked))
                  (should-not (string-match-p "Error" blocked))
                  (herdr-test-sidebar-send app 3 'status "Initial" "error")
                  (should (string-match-p "WAITING" (buffer-string)))
                  (should (string-match-p "Error.*Initial" (buffer-string)))
                  (should-not (equal blocked (buffer-string))))))
          (herdr-app-stop))))))

(ert-deftest herdr-test-sidebar-title-carries-agent-changes ()
  "A title can also change status, remove an Agent or introduce one."
  (save-window-excursion
    (let ((app (herdr-app-start 'sidebar 'sidebar)))
      (unwind-protect
          (progn
            (herdr-test-sidebar-start app)
            (herdr-test-sidebar-send app 2 'title "Broken" "error")
            (with-current-buffer herdr-layout-side-window-agents-buffer-name
              (should (string-match-p "WAITING" (buffer-string)))
              (should (string-match-p "Error: Broken" (buffer-string)))
              (should-not (string-match-p "WORKING" (buffer-string)))
              (herdr-test-sidebar-send app 3 'title "Shell" nil)
              (should (string-match-p "no agents" (buffer-string)))
              (herdr-test-sidebar-send app 4 'title "New" "working")
              (should (string-match-p "WORKING" (buffer-string)))
              (should (string-match-p "New" (buffer-string))))
            (should-not (herdr-runtime-errors (herdr-app-runtime app))))
        (herdr-app-stop)))))

(ert-deftest herdr-test-sidebar-status-moves-and-removes-agents ()
  (save-window-excursion
    (let ((app (herdr-app-start 'sidebar 'sidebar)))
      (unwind-protect
          (progn
            (herdr-test-sidebar-start app)
            (let* ((settings (get-buffer herdr-layout-side-window-settings-buffer-name))
                   (tick (buffer-modified-tick settings))
                   (focus (selected-window))
                   (seq 1))
              (dolist (step '(("blocked" "WAITING") ("error" "Error: Initial")
                              ("working" "WORKING") ("done" "DONE")
                              (nil "no agents") ("working" "WORKING")))
                (herdr-test-sidebar-send app (cl-incf seq) 'status "Initial" (car step))
                (should-not (herdr-runtime-errors (herdr-app-runtime app)))
                (with-current-buffer herdr-layout-side-window-agents-buffer-name
                  (should (string-match-p (cadr step) (buffer-string)))
                  (should (= (if (car step) 1 0)
                             (how-many "Initial" (point-min) (point-max)))))
                (should (eq focus (selected-window)))
                (should (= tick (buffer-modified-tick settings))))))
        (herdr-app-stop)))))

(provide 'herdr-sidebar-refresh-tests)
;;; herdr-sidebar-refresh-tests.el ends here
