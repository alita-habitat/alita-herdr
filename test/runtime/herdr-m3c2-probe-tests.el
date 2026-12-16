;;; herdr-m3c2-probe-tests.el --- M3-C2 acceptance coverage promoted to ERT -*- lexical-binding: t; -*-

;;; Commentary:

;; Four M3-C2 behaviour-equivalence items that were originally verified by
;; stand-alone acceptance probes.  They now run as part of `make test':
;;
;;   1  attaching bridges are skipped by the visible pass
;;   2  ending a Terminal never harms an ordinary file-visiting buffer
;;   3  Host stop clears the staging root and is idempotent
;;   4  a real terminal.attach failure produces a diagnostic, never silent success
;;
;; The helpers below are local copies so this file neither depends on the
;; load order of other test files nor on the archived probe runner.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-app)
(require 'herdr-terminal-host)
(require 'herdr-terminal-engine)

;;; Local fixtures: App / Pane Host transport stubs

(defun herdr-m3c2--set-connected-transport (app)
  "Prepare APP's local transport record as connected generation 1."
  (let ((transport (herdr-app-transport app)))
    (setf (herdr-transport-state transport) 'connected
          (herdr-transport-phase transport) 'framed
          (herdr-transport-connection-generation transport) 1
          (herdr-transport-hello transport)
          '(("features" . ["automatic_input" "resize_notifications"])))
    transport))

(defun herdr-m3c2--ready-app (app terminal-address &optional columns rows)
  "Prepare APP as ready generation 1 with live TERMINAL-ADDRESS.
COLUMNS and ROWS are Terminal facts and default to 80 by 24."
  (let* ((transport (herdr-m3c2--set-connected-transport app))
         (session (herdr-app-session app)))
    (herdr-session-set-core session "core-pane-host-test" "pane-test")
    (setf (herdr-session-state session) 'ready
          (herdr-session-subscribed session) t
          (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1
          (herdr-session-snapshot-count session) 1)
    (let* ((snapshot
            `(("address" . ,terminal-address)
              ("state" . "live")
              ("pid" . 4242)
              ("cwd" . "/tmp")
              ("cols" . ,(or columns 80))
              ("rows" . ,(or rows 24))
              ("title" . "pane-host-test")
              ("created_ms" . 1)))
           (terminal
            (herdr-session--snapshot-terminal session snapshot 1)))
      (herdr-session--index-terminal session terminal)
      (herdr-session--refresh-model session))
    transport))

(defun herdr-m3c2--engine-adapter ()
  "Return a lightweight live Terminal Engine adapter."
  (list
   :create (lambda (_engine) '(:buffer nil))
   :feed (lambda (&rest _arguments) nil)
   :send (lambda (engine _backend bytes source)
           (funcall (herdr-terminal-engine-input-callback engine)
                    bytes source))
   :resize (lambda (&rest _arguments) nil)
   :close (lambda (&rest _arguments) nil)))

(defun herdr-m3c2--transport-recorder ()
  "Return a mutable plist recording stubbed Transport calls."
  (list :attach-calls 0
        :attach-params nil
        :close-channel-calls 0
        :closed-channels nil
        :resize-calls 0
        :resizes nil
        :frames nil))

(defun herdr-m3c2--with-transport-stubs (recorder function)
  "Call FUNCTION with Transport stubs that record counts in RECORDER."
  (cl-letf
      (((symbol-function 'herdr-transport-call)
        (lambda (_transport method parameters &optional _timeout)
          (when (equal method "terminal.attach")
            (setf (plist-get recorder :attach-calls)
                  (1+ (plist-get recorder :attach-calls)))
            (push (copy-tree parameters)
                  (plist-get recorder :attach-params)))
          '(("channel" . 7)
            ("automatic_input" . t)
            ("resize_notifications" . t))))
       ((symbol-function 'herdr-transport-register-channel)
        (lambda (&rest _arguments) nil))
       ((symbol-function 'herdr-transport-close-channel)
        (lambda (_transport channel)
          (setf (plist-get recorder :close-channel-calls)
                (1+ (plist-get recorder :close-channel-calls)))
          (push channel (plist-get recorder :closed-channels))
          nil))
       ((symbol-function 'herdr-transport-send-resize)
        (lambda (_transport channel columns rows)
          (setf (plist-get recorder :resize-calls)
                (1+ (plist-get recorder :resize-calls)))
          (push (list channel columns rows)
                (plist-get recorder :resizes))
          nil))
       ((symbol-function 'herdr-transport-send-frame)
        (lambda (_transport channel kind payload)
          (push (list channel kind payload)
                (plist-get recorder :frames))
          nil)))
    (funcall function)))

(defun herdr-m3c2--sync (app terminal-key)
  "Reconcile APP with TERMINAL-KEY visible and no attach requests."
  (herdr-app--sync-visible-pane-host-terminals
   app
   (list
    (list :frame (selected-frame)
          :tab-key
          (herdr-layout-tab-key
           "core-pane-host-test" "space" "tab")
          :requests nil
          :visible-terminal-keys (list (copy-tree terminal-key t))))))

;;; Local fixtures: bare Terminal Host

(defun herdr-m3c2--key (address &optional core-id)
  "Return a stable Session Terminal key for ADDRESS and CORE-ID."
  (list :core-id (or core-id "core-test")
        :address address))

(defun herdr-m3c2--pane (pane-id &optional tab-id)
  "Return a Layout Pane key for PANE-ID and TAB-ID."
  (list :machine-id "core-test"
        :space-id "space-test"
        :tab-id (or tab-id "tab-1")
        :pane-id pane-id))

(defun herdr-m3c2--spec (pane-key terminal-key &rest arguments)
  "Return a Pane request for PANE-KEY and TERMINAL-KEY with ARGUMENTS."
  (append (list :pane-key pane-key :terminal-key terminal-key)
          arguments))

(defun herdr-m3c2--adapter (operations &optional close-buffer)
  "Return a fake engine adapter recording into OPERATIONS.
When CLOSE-BUFFER is non-nil, close kills the adapter-owned terminal buffer."
  (list
   :create
   (lambda (engine)
     (let ((buffer (generate-new-buffer " *herdr-m3c2-terminal*")))
       (setf (herdr-terminal-engine-owned-buffer engine) buffer)
       (push (list :create buffer) (car operations))
       (list :buffer buffer)))
   :feed
   (lambda (_engine _backend bytes _source)
     (push (list :feed bytes) (car operations)))
   :send
   (lambda (engine _backend bytes source)
     (push (list :send bytes source) (car operations))
     (herdr-terminal-engine--emit engine bytes source))
   :resize
   (lambda (_engine _backend columns rows)
     (push (list :resize columns rows) (car operations)))
   :close
   (lambda (_engine backend)
     (let ((buffer (plist-get backend :buffer)))
       (push (list :close buffer) (car operations))
       (when (and close-buffer (buffer-live-p buffer))
         (kill-buffer buffer))))))

(defun herdr-m3c2--cleanup-buffers ()
  "Kill buffers left by an aborted terminal-host fixture."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p " *herdr-m3c2-terminal"
                           (buffer-name buffer))
      (kill-buffer buffer))))

(defun herdr-m3c2--fixture (&rest options)
  "Create an isolated Terminal Host fixture honouring OPTIONS.
See the repository host tests for the accepted keys; only the containers
used by these tests are exposed."
  (let* ((operations (or (plist-get options :operations) (list nil)))
         (sent (or (plist-get options :sent) (list nil)))
         (resizes (or (plist-get options :resizes) (list nil)))
         (credits (or (plist-get options :credits) (list nil)))
         (cleanups (or (plist-get options :cleanups) (list nil)))
         (events (or (plist-get options :events) (list nil)))
         (close-buffer
          (if (plist-member options :close-buffer)
              (plist-get options :close-buffer)
            t))
         (confirm (plist-get options :confirm))
         (host
          (herdr-terminal-host-create
           :id 'terminal-host-test
           :session-id 'session-test
           :engine-adapter
           (herdr-m3c2--adapter operations close-buffer)
           :create-engine (plist-get options :create-engine)
           :send-port
           (lambda (_host _terminal-key bytes source)
             (push (cons source bytes) (car sent)))
           :credit-port
           (lambda (_host _terminal-key consumed)
             (push consumed (car credits)))
           :resize-port
           (lambda (_host _terminal-key columns rows)
             (push (cons columns rows) (car resizes)))
           :cleanup-port
           (lambda (_host terminal-key)
             (push terminal-key (car cleanups)))
           :event-port
           (or (plist-get options :event-port)
               (lambda (_host event)
                 (push event (car events))))
           :bridge-lifecycle-port
           (plist-get options :bridge-lifecycle-port)
           :confirm-attach
           (pcase confirm
             ('t (lambda (_host _view) t))
             ('nil nil)
             (_ confirm)))))
    (list :host host
          :operations operations
          :sent sent
          :resizes resizes
          :credits credits
          :cleanups cleanups
          :events events)))

;;; Item 1: attaching bridges are skipped by the visible pass

(ert-deftest herdr-test-m3c2-attaching-bridge-is-not-remounted ()
  "A visible pass must not start a second attach while one is in flight."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-m3c2--ready-app app "t1"))
             (terminal (herdr-session-terminal (herdr-app-session app) "t1"))
             (key (plist-get terminal :key))
             (host (herdr-app-terminal-host app))
             (recorder (herdr-m3c2--transport-recorder)))
        (herdr-m3c2--with-transport-stubs
         recorder
         (lambda ()
           (let* ((attachment
                   (herdr-app-attach-terminal
                    app "t1"
                    :engine-adapter
                    (herdr-m3c2--engine-adapter)))
                  (bridge (herdr-app-attachment-bridge attachment)))
             (should (eq (herdr-terminal-bridge-state bridge) 'attached))
             (should (= 1 (plist-get recorder :attach-calls)))
             ;; Model an in-flight reattach: the retained view detaches,
             ;; then a reattach starts without its confirmation.
             (herdr-terminal-host-detach-terminal host key)
             (setf (herdr-app-attachment-channel attachment) nil)
             (herdr-terminal-host-reattach
              host key :pane-key key :tab-key herdr-app-terminal-tab-key)
             (should (eq (herdr-terminal-bridge-state bridge) 'attaching))
             ;; The visible pass must not attach a second time.
             (should (= 1 (herdr-m3c2--sync app key)))
             (should (= 1 (plist-get recorder :attach-calls)))
             (should (eq (herdr-terminal-bridge-state bridge) 'attaching))
             ;; The single in-flight attach confirms normally.
             (herdr-terminal-host-attached
              host key
              (plist-get (herdr-terminal-host-view host key) :attach-epoch))
             (should (eq (herdr-terminal-bridge-state bridge) 'attached))
             (should (= 1 (plist-get recorder :attach-calls)))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

;;; Item 2: ending a Terminal spares ordinary file buffers

(ert-deftest herdr-test-m3c2-ended-terminal-spares-file-buffer ()
  "Ending a Terminal must not touch an unrelated file-visiting buffer."
  (let ((file (make-temp-file "m3c2-file" nil ".txt"))
        buffer)
    (unwind-protect
        (progn
          (with-temp-file file (insert "keep me\n"))
          (setq buffer (find-file-noselect file))
          (with-current-buffer buffer
            (text-mode)
            (goto-char 4))
          (let* ((fixture (herdr-m3c2--fixture :confirm t))
                 (host (plist-get fixture :host))
                 (key (herdr-m3c2--key "term-file-safe"))
                 (pane (herdr-m3c2--pane "pane-file-safe")))
            (unwind-protect
                (progn
                  (herdr-terminal-host-register-view
                   host key :columns 80 :rows 24)
                  (herdr-terminal-host-activate-tab
                   host "tab-1" (list (herdr-m3c2--spec pane key)))
                  (should (herdr-terminal-host-terminal-buffer host key))
                  (should
                   (eq (herdr-terminal-host-ended
                        host key
                        (plist-get (herdr-terminal-host-view host key)
                                   :attach-epoch)
                        'finished)
                       'ended))
                  (should (buffer-live-p buffer))
                  (with-current-buffer buffer
                    (should (equal (buffer-string) "keep me\n"))
                    (should (eq major-mode 'text-mode))
                    (should (file-equal-p buffer-file-name file))
                    (should (= (point) 4)))
                  (should (eq (plist-get (herdr-terminal-host-stop host)
                                         :status)
                              'stopped))
                  (should (buffer-live-p buffer))
                  (with-current-buffer buffer
                    (should (equal (buffer-string) "keep me\n"))))
              (ignore-errors (herdr-terminal-host-stop host))
              (herdr-m3c2--cleanup-buffers))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (when (file-exists-p file) (delete-file file)))))

;;; Item 3: Host stop clears the staging root and is idempotent

(ert-deftest herdr-test-m3c2-stop-clears-staging-root-idempotently ()
  "Stop must remove bridge, buffer and staging root, and repeat safely."
  (let* ((fixture (herdr-m3c2--fixture :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-m3c2--key "term-staging"))
         (pane (herdr-m3c2--pane "pane-staging"))
         root buffer)
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view
           host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-m3c2--spec pane key)))
          (let ((engine (herdr-terminal-host-terminal-engine host key)))
            (setq root (herdr-terminal-engine-staging-root engine)
                  buffer (herdr-terminal-engine-owned-buffer engine)))
          (should (and root (file-directory-p root)))
          (should (buffer-live-p buffer))
          (should (eq (plist-get (herdr-terminal-host-stop host) :status)
                      'stopped))
          (should-not (file-directory-p root))
          (should-not (buffer-live-p buffer))
          (should (= 0 (plist-get (herdr-terminal-host-stats host)
                                  :entries)))
          (should (= 0 (plist-get (herdr-terminal-host-stats host)
                                  :attachments)))
          ;; Idempotent second stop leaves nothing behind.
          (should (eq (plist-get (herdr-terminal-host-stop host) :status)
                      'closed))
          (should-not (file-directory-p root)))
      (ignore-errors (herdr-terminal-host-stop host))
      (when (and root (file-directory-p root))
        (ignore-errors (delete-directory root t)))
      (herdr-m3c2--cleanup-buffers))))

;;; Item 4: attach failure is a diagnostic, never silent success

(ert-deftest herdr-test-m3c2-attach-failure-produces-diagnostic ()
  "A failing terminal.attach must record an error and end up not attached."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-m3c2--ready-app app "t1"))
             (terminal (herdr-session-terminal (herdr-app-session app) "t1"))
             (key (plist-get terminal :key))
             (host (herdr-app-terminal-host app))
             (adapter (herdr-m3c2--engine-adapter))
             signalled)
        (cl-letf
            (((symbol-function 'herdr-transport-call)
              (lambda (&rest _arguments)
                (signal 'herdr-transport-error '("attach refused"))))
             ((symbol-function 'herdr-transport-register-channel)
              (lambda (&rest _arguments) nil))
             ((symbol-function 'herdr-transport-close-channel)
              (lambda (&rest _arguments) nil)))
          (setq signalled
                (condition-case err
                    (progn
                      (herdr-app-attach-terminal
                       app "t1" :engine-adapter adapter)
                      nil)
                  (error err))))
        (should signalled)
        (should (herdr-app-last-error app))
        (let ((attachment (herdr-app-terminal-attachment app "t1")))
          (should attachment)
          (should-not (herdr-app-attachment-channel attachment))
          (should (memq (herdr-terminal-bridge-state
                         (herdr-app-attachment-bridge attachment))
                        '(lost unattached detached))))
        (should (memq (plist-get (herdr-terminal-host-view host key)
                                 :state)
                      '(lost unattached))))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(provide 'herdr-m3c2-probe-tests)

;;; herdr-m3c2-probe-tests.el ends here
