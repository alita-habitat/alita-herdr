;;; herdr-refresh-benchmark.el --- Isolated sidebar workload -*- lexical-binding: t; -*-

;;; Code:

(require 'herdr-emacs)
(require 'herdr-core-test-env)
(require 'herdr-ghostel-test-env)

(defun herdr-refresh-sidebar ()
  "Return visible text in both zones."
  (mapcar (lambda (name)
            (with-current-buffer name
              (buffer-substring-no-properties (point-min) (point-max))))
          (list herdr-layout-side-window-buffer-name
                herdr-layout-side-window-agents-buffer-name)))

(defun herdr-refresh-check-layout (app doc focus)
  "Compare APP's DOC with Core and ensure FOCUS still owns selection."
  (let ((core (herdr-transport-call (herdr-app-transport app) "doc.get"
                                    '(("name" . "herdr-app")))))
    (should (equal (alist-get 'version core)
                   (herdr-session-app-document-version doc)))
    (should (equal (alist-get 'value core)
                   (herdr-session-app-document-raw-value doc)))
    (should (eq focus (selected-window)))
    (message "layout %S v%s" (herdr-core-test-pane-addresses) (alist-get 'version core))))

(defun herdr-refresh-engine (app id)
  "Return APP's attached terminal engine for ID."
  (herdr-terminal-bridge-engine
   (herdr-app-attachment-bridge (herdr-app-terminal-attachment app id))))

(defun herdr-refresh-check-lines (chunks index count)
  "Check all COUNT numbered lines from child INDEX across feed CHUNKS."
  (let ((text (apply #'concat (nreverse chunks))) (pos 0) lines)
    (while (string-match "line[0-9]+-[0-9]+" text pos)
      (push (match-string 0 text) lines)
      (setq pos (match-end 0)))
    (should (equal (nreverse lines)
                   (cl-loop for tick from 1 to count
                            collect (format "line%d-%d" index tick))))))

(defun herdr-refresh-sample (app main children mode count)
  "Measure COUNT updates per child in CHILDREN for APP and MODE, probing MAIN."
  (let* ((echo (herdr-refresh-engine app main))
         (streams (mapcar (lambda (id) (list (herdr-refresh-engine app id))) children))
         (pending "") sent latencies counters hooks
         (observe
          (lambda (engine bytes)
            (if (eq engine echo)
                (save-match-data
                  (setq pending (concat pending bytes))
                  (while (string-match "ack[0-9]+\r?\n" pending)
                    (should (equal (string-trim (match-string 0 pending))
                                   (format "ack%d" (1+ (length latencies)))))
                    (setq pending (substring pending (match-end 0)))
                    (push (- (float-time) (pop sent)) latencies)))
              (when-let* ((stream (assq engine streams)))
                (push bytes (cdr stream)))))))
    (dolist (id children)
      (herdr-app-send-terminal-input
       app id (format "%s %d\r" mode count) 'user))
    (sleep-for 0.3)
    (unwind-protect
        (progn
          (dolist (fn '(herdr-layout-side-window-render-all-spaces
                        herdr-layout-side-window-render-agents
                        herdr-layout-side-window-render-settings
                        herdr-layout--sync-file-tree-ui
                        herdr-layout--sync-pane-host-all-frames))
            (let* ((cell (cons fn 0))
                   (hook (lambda (&rest _) (cl-incf (cdr cell)))))
              (push cell counters)
              (push (cons fn hook) hooks)
              (advice-add fn :before hook)))
          (advice-add #'herdr-terminal-engine-feed :after observe)
          (garbage-collect)
          (let* ((gc gcs-done) (seconds gc-elapsed)
                 (seq (herdr-session-seq (herdr-app-session app)))
                 (cpu (float-time (current-cpu-time))) (start (float-time))
                 (last start) (gap 0.0) (gap-gc 0.0) (prev-gc seconds)
                 (probes 0) (total (max 1 (/ count 2))))
            (write-region "" nil "go" nil 'silent)
            (while (or (not (and (file-exists-p "end0") (file-exists-p "end1")))
                       (< (- (float-time) start) (* count 0.04)))
              (when (and (< probes total)
                         (>= (- (float-time) start) (* (+ probes 0.5) 0.06)))
                (setq sent (nconc sent (list (float-time))))
                (herdr-app-send-terminal-input
                 app main (format "%d\r" (cl-incf probes)) 'user))
              (accept-process-output nil 0.01)
              (let ((now (float-time)))
                (when (> (- now last) gap)
                  (setq gap (- now last) gap-gc (- gc-elapsed prev-gc)))
                (setq last now prev-gc gc-elapsed)
                (when (> (- now start) 20) (error "PTY timeout"))))
            (sleep-for 0.2)
            (message "SAMPLE %S"
                     (list mode count :cpu (- (float-time (current-cpu-time)) cpu)
                           :wall (- (float-time) start) :gc (- gcs-done gc)
                           :gc-sec (- gc-elapsed seconds) :max-gap gap :gap-gc gap-gc
                           :input-sec (sort (copy-sequence latencies) #'<)
                           :events (- (herdr-session-seq (herdr-app-session app)) seq)
                           :calls counters :sidebar (herdr-refresh-sidebar)))
            (should (= probes total))
            (should-not sent)
            (cl-loop for stream in streams for index from 0 do
                     (herdr-refresh-check-lines
                      (cdr stream) index (if (eq mode 'title) 0 count)))
            (unless (eq mode 'text)
              (dolist (zone (herdr-refresh-sidebar))
                (dotimes (i 2)
                  (should (string-match-p (format "T%d-%d " i count) zone)))))
            (dolist (file '("go" "end0" "end1")) (delete-file file))))
      (advice-remove #'herdr-terminal-engine-feed observe)
      (dolist (entry hooks) (advice-remove (car entry) (cdr entry))))))

(defun herdr-refresh-finish-pulses (app main output)
  "Stop APP's MAIN probe and validate its Engine OUTPUT."
  (let ((total (herdr-core-test-finish-pulses app main output)))
    (should (= total (herdr-core-test-check-pulse-feed (funcall output) nil)))
    (message "Verified %d consecutive main Engine pulses" total)
    total))

(defun herdr-refresh-benchmark (&optional count)
  "Exercise two child shells in an isolated Core with COUNT ticks each."
  (herdr-ghostel-test-isolate-state)
  (herdr-ghostel-test-prepare-environment)
  (let* ((root (make-temp-file "herdr-refresh-" t))
         (socket (format "/tmp/%s.sock" (file-name-nondirectory root)))
         (env (herdr-core-test-prepare-environment
               :root root :session (file-name-nondirectory root) :socket socket))
         (process-environment
          (herdr-core-test-apply-environment (plist-get env :variables)))
         (default-directory (file-name-as-directory root))
         (herdr-layout-view-state-file (expand-file-name "view.eld" root))
         (hc (executable-find "hc"))
         (editor (find-file-noselect "unsaved.txt"))
         (focus (selected-window))
         app main children generation echo chunks error-visible
         (observe (lambda (engine bytes)
                    (when (eq engine echo) (push bytes chunks))))
         (output (lambda () (apply #'concat (reverse chunks)))))
    (unwind-protect
        (progn
          (switch-to-buffer editor)
          (insert "unsaved")
          (setq app (herdr-app-start 'refresh 'refresh))
          (herdr-app-connect app :hc-path hc :timeout 20)
          (setq generation (herdr-transport-connection-generation (herdr-app-transport app)))
          (let* ((session (herdr-app-session app))
                 (doc (herdr-session-document session nil "herdr-app")))
            (herdr-core-test-wait
             (lambda () (eq (herdr-session-app-document-status doc) 'ready))
             10 "initial document")
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Bench")))
              (call-interactively #'alita-herdr-space-new))
            (select-window focus)
            (dotimes (i 3)
              (let ((before (herdr-core-test-pane-addresses)))
                (when (> i 0)
                  (herdr-app-pane-split
                   app 'down (herdr-layout-pane-host-window-pane-key
                              (car (herdr-layout-pane-host-windows)))))
                (herdr-core-test-wait
                 (lambda ()
                   (and (= (1+ i) (length (herdr-core-test-pane-addresses)))
                        (cl-every (lambda (id) (herdr-app-terminal-attachment app id))
                                  (herdr-core-test-pane-addresses))))
                 10 "attached panes")
                (sleep-for 0.3)
                (herdr-refresh-check-layout app doc focus)
                (when (zerop i)
                  (setq main (car (herdr-core-test-pane-addresses))
                        echo (herdr-refresh-engine app main))
                  (advice-add #'herdr-terminal-engine-feed :after observe)
                  (herdr-core-test-start-pulses app main)
                  (herdr-core-test-wait
                   (lambda () (string-match-p "pulse1" (funcall output)))
                   5 "first main output before split"))
                (when (> i 0)
                  (push (car (cl-set-difference (herdr-core-test-pane-addresses) before
                                                :test #'equal)) children))))
            (cl-loop for id in children for index from 0 do
                     (herdr-app-send-terminal-input
                      app id
                      (format "cd %s; stty -echo; exec %s %s %d\r"
                              (shell-quote-argument root)
                              (shell-quote-argument (executable-find "python3"))
                              (shell-quote-argument herdr-refresh-source) index)
                      'user))
            (sleep-for 0.5)
            (message "Emacs %s GC %S frame %S panes %S initial %S" emacs-version
                     (list gc-cons-threshold gc-cons-percentage)
                     (list (frame-width) (frame-height))
                     (mapcar #'window-edges (herdr-layout-pane-host-windows))
                     (herdr-refresh-sidebar))
            (dolist (mode '(text title mixed))
              (herdr-refresh-sample app main children mode (or count 80)))
            (dolist (word '("blocked" "error" "working" "done"))
              (herdr-app-send-terminal-input
               app (car children) (format "status %s\r" word) 'user)
              (sleep-for 0.25)
              (when (equal word "error")
                (setq error-visible (string-match-p "Error: " (cadr (herdr-refresh-sidebar)))))
              (message "STATUS %s %S" word (herdr-refresh-sidebar))
              (should (equal word (herdr-session-terminal-status-word
                                   (herdr-session-terminal session (car children)))))
              (should (string-match-p
                       (if (member word '("blocked" "error")) "WAITING" (upcase word))
                       (cadr (herdr-refresh-sidebar)))))
            ;; Keep the sibling spinning during the first close and verify
            ;; that the last title survives the intervening document change.
            (herdr-app-send-terminal-input app (cadr children) "title 23\r" 'user)
            (write-region "" nil "go" nil 'silent)
            (sleep-for 0.12)
            (dolist (id children)
              (herdr-app-send-terminal-input app id "exit\r" 'user)
              (herdr-core-test-wait
               (lambda () (not (member id (herdr-core-test-pane-addresses)))) 10 "exit")
              (herdr-refresh-check-layout app doc focus)
              (when (equal id (car children))
                (herdr-core-test-wait
                 (lambda ()
                   (cl-every (lambda (zone) (string-match-p "T1-23 " zone))
                             (herdr-refresh-sidebar)))
                 5 "final sibling title after close"))
              (message "after exit %S" (herdr-refresh-sidebar)))
            (herdr-refresh-finish-pulses app main output)
            (should (= generation (herdr-transport-connection-generation
                                   (herdr-app-transport app))))
            (should (equal (list main) (herdr-core-test-pane-addresses)))
            (should error-visible)
            (should (string-match-p "no agents" (cadr (herdr-refresh-sidebar))))
            (should-not (herdr-runtime-errors (herdr-app-runtime app)))
            (should (eq focus (selected-window)))
            (should (equal (buffer-string) "unsaved"))
            (should-not (herdr-app-last-error app))))
      (advice-remove #'herdr-terminal-engine-feed observe)
      (when app (herdr-app-stop))
      (herdr-core-test-stop-core hc socket)
      (with-current-buffer editor (set-buffer-modified-p nil))
      (kill-buffer editor)
      (delete-directory root t))))

(provide 'herdr-refresh-benchmark)
;;; herdr-refresh-benchmark.el ends here
