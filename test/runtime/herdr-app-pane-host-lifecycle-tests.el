;;; herdr-app-pane-host-lifecycle-tests.el --- App Pane Host lifecycle ERT -*- lexical-binding: t; -*-

;;; Commentary:

;; Regression coverage for the M3-B3/B4 usability repair: visible Terminal
;; state is separate from attach requests, an empty request batch must not
;; detach a mounted Terminal, and real Ghostel key input reaches the Core
;; DATA frame through Engine, Bridge and App.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-app)
(require 'herdr-ghostel-test-env)

(declare-function ghostel--self-insert "ghostel" ())

(defun herdr-test-pane-host--set-connected-transport (app)
  "Prepare APP's local transport record as connected generation 1."
  (let ((transport (herdr-app-transport app)))
    (setf (herdr-transport-state transport) 'connected
          (herdr-transport-phase transport) 'framed
          (herdr-transport-connection-generation transport) 1
          (herdr-transport-hello transport)
          '(("features" . ["automatic_input" "resize_notifications"])))
    transport))

(defun herdr-test-pane-host--ready-app
    (app terminal-address &optional columns rows)
  "Prepare APP as ready generation 1 with live TERMINAL-ADDRESS.
COLUMNS and ROWS are Terminal facts and default to 80 by 24."
  (let* ((transport (herdr-test-pane-host--set-connected-transport app))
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

(defun herdr-test-pane-host--engine-adapter ()
  "Return a lightweight live Terminal Engine adapter."
  (list
   :create (lambda (_engine) '(:buffer nil))
   :feed (lambda (&rest _arguments) nil)
   :send (lambda (engine _backend bytes source)
           (funcall (herdr-terminal-engine-input-callback engine)
                    bytes source))
   :resize (lambda (&rest _arguments) nil)
   :close (lambda (&rest _arguments) nil)))

(defun herdr-test-pane-host--attach (app terminal-id &optional adapter)
  "Attach APP TERMINAL-ID with ADAPTER and stubbed transport channels.
When ADAPTER is `production', use the real Ghostel engine adapter."
  (cl-letf
      (((symbol-function 'herdr-transport-call)
        (lambda (&rest _arguments)
          '(("channel" . 7)
            ("automatic_input" . t)
            ("resize_notifications" . t))))
       ((symbol-function 'herdr-transport-register-channel)
        (lambda (&rest _arguments) nil))
       ((symbol-function 'herdr-transport-close-channel)
        (lambda (&rest _arguments) nil)))
    (if (eq adapter 'production)
        (herdr-app-attach-terminal app terminal-id)
      (herdr-app-attach-terminal
       app terminal-id
       :engine-adapter
       (or adapter (herdr-test-pane-host--engine-adapter))))))

(defun herdr-test-pane-host--transport-recorder ()
  "Return a mutable plist recording stubbed Transport calls."
  (list :attach-calls 0
        :attach-params nil
        :close-channel-calls 0
        :closed-channels nil
        :resize-calls 0
        :resizes nil
        :frames nil))

(defun herdr-test-pane-host--with-transport-stubs (recorder function)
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

(defun herdr-test-pane-host--sync
    (app terminal-key &optional requests)
  "Reconcile APP with TERMINAL-KEY visible under REQUESTS.
A nil TERMINAL-KEY models leaving the active Tab."
  (herdr-app--sync-visible-pane-host-terminals
   app
   (list
    (list :frame (selected-frame)
          :tab-key
          (and terminal-key
               (herdr-layout-tab-key
                "core-pane-host-test" "space" "tab"))
          :requests requests
          :visible-terminal-keys
          (and terminal-key
               (list (copy-tree terminal-key t)))))))

(defun herdr-test-pane-host--attach-param (parameters name)
  "Return NAME from attach PARAMETERS."
  (cdr (assoc name parameters)))

(defun herdr-test-pane-host--bound-request (terminal-key)
  "Return a Pane Host attach request for TERMINAL-KEY."
  (list :terminal-key terminal-key
        :terminal-address "t1"
        :columns 80
        :rows 24
        :binding-status 'bound))

(ert-deftest herdr-test-app-visible-terminal-survives-empty-requests ()
  "An attached still-visible Terminal is not detached by an empty request batch."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-test-pane-host--ready-app app "t1"))
             (session (herdr-app-session app))
             (terminal (herdr-session-terminal session "t1"))
             (terminal-key (plist-get terminal :key))
             (attachment (herdr-test-pane-host--attach app "t1"))
             (bridge (herdr-app-attachment-bridge attachment)))
        (should (eq (herdr-terminal-bridge-state bridge) 'attached))
        (should (= (herdr-app-attachment-channel attachment) 7))
        ;; Layout reports the Terminal as visible with no action requests.
        (should
         (= 1
            (herdr-app--sync-visible-pane-host-terminals
             app
             (list
              (list :frame (selected-frame)
                    :tab-key
                    (herdr-layout-tab-key
                     "core-pane-host-test" "space" "tab")
                    :requests nil
                    :visible-terminal-keys (list terminal-key))))))
        (should (eq (herdr-terminal-bridge-state bridge) 'attached))
        (should (= (herdr-app-attachment-channel attachment) 7))
        (should
         (gethash terminal-key
                  (herdr-app-pane-host-visible-terminal-keys app)))
        ;; Leaving the active Tab removes visibility and is the detach reason.
        (cl-letf (((symbol-function 'herdr-transport-close-channel)
                   (lambda (&rest _arguments) nil)))
          (should
           (zerop
            (herdr-app--sync-visible-pane-host-terminals
             app
             (list (list :frame (selected-frame)
                         :tab-key nil
                         :requests nil
                         :visible-terminal-keys nil))))))
        (should (eq (herdr-terminal-bridge-state bridge) 'detached))
        (should-not (herdr-app-attachment-channel attachment)))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(ert-deftest herdr-test-app-resize-request-keeps-visible-terminal ()
  "A resize-only request resizes and never detaches a visible Terminal."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-test-pane-host--ready-app app "t1"))
             (terminal
              (herdr-session-terminal (herdr-app-session app) "t1"))
             (terminal-key (plist-get terminal :key))
             (attachment (herdr-test-pane-host--attach app "t1"))
             (bridge (herdr-app-attachment-bridge attachment))
             (resized nil))
        (cl-letf (((symbol-function 'herdr-transport-send-resize)
                   (lambda (_transport channel columns rows)
                     (push (list channel columns rows) resized)
                     nil)))
          (should
           (= 1
              (herdr-app--sync-visible-pane-host-terminals
               app
               (list
                (list
                 :frame (selected-frame)
                 :tab-key
                 (herdr-layout-tab-key
                  "core-pane-host-test" "space" "tab")
                 :visible-terminal-keys (list terminal-key)
                 :requests
                 (list (list :terminal-key terminal-key
                             :terminal-address "t1"
                             :columns 90
                             :rows 30))))))))
        (should (equal resized '((7 90 30))))
        (should (eq (herdr-terminal-bridge-state bridge) 'attached)))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(ert-deftest herdr-test-app-detached-terminal-input-reports-diagnostic ()
  "Input to a detached Bridge signals instead of silently succeeding."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-test-pane-host--ready-app app "t1"))
             (attachment (herdr-test-pane-host--attach app "t1"))
             (bridge (herdr-app-attachment-bridge attachment))
             (engine (herdr-terminal-bridge-engine bridge)))
        (herdr-terminal-bridge-detach
         bridge (herdr-app-attachment-epoch attachment))
        (should (eq (herdr-terminal-bridge-state bridge) 'detached))
        ;; The Engine callback is the real Ghostel key seam; a detached
        ;; Bridge must surface a diagnostic rather than look successful.
        (should-error
         (herdr-terminal-engine-send-user engine "x")
         :type 'herdr-app-terminal-error)
        (should (herdr-app-last-error app)))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(ert-deftest herdr-test-app-real-ghostel-keymap-reaches-data-frame ()
  "Real Ghostel key input traverses keymap, Engine, Bridge and DATA frame."
  (skip-unless
   (file-directory-p herdr-ghostel-test-ghostel-lisp-directory))
  (let ((dependencies
         (condition-case nil
             (herdr-ghostel-test-prepare-environment)
           (error nil))))
    (skip-unless dependencies)
    (unwind-protect
        (let* ((app (herdr-app-start 's1 'l1))
               (_transport (herdr-test-pane-host--ready-app app "t1"))
               (sent nil)
               (attachment (herdr-test-pane-host--attach
                            app "t1" 'production))
               (bridge (herdr-app-attachment-bridge attachment))
               (engine (herdr-terminal-bridge-engine bridge))
               (buffer (herdr-terminal-engine-owned-buffer engine)))
          (should (eq (herdr-terminal-bridge-state bridge) 'attached))
          (should (buffer-live-p buffer))
          (cl-letf
              (((symbol-function 'herdr-transport-send-frame)
                (lambda (_transport channel kind payload)
                  (push (list channel kind payload) sent)
                  nil)))
            (with-current-buffer buffer
              ;; The Ghostel keymap routes printable input to its command.
              (should (eq (key-binding (kbd "x"))
                          #'ghostel--self-insert))
              ;; Execute the same command the keymap dispatches, with the
              ;; current key event supplied the way a command loop would.
              (cl-letf (((symbol-function 'this-command-keys)
                         (lambda () "x")))
                (call-interactively #'ghostel--self-insert))))
          (should (equal (car sent)
                         (list 7 herdr-transport-frame-data "x"))))
      (when (herdr-app-active-p)
        (herdr-app-stop)))))

(defun herdr-test-pane-host--with-engine-adapter (function)
  "Call FUNCTION with App attach defaulting to the test Engine adapter."
  (let ((real-attach (symbol-function 'herdr-app-attach-terminal))
        (adapter (herdr-test-pane-host--engine-adapter)))
    (cl-letf
        (((symbol-function 'herdr-app-attach-terminal)
          (lambda (app terminal-id &rest arguments)
            (apply real-attach app terminal-id
                   :engine-adapter adapter arguments))))
      (funcall function))))

(ert-deftest herdr-test-app-visible-terminal-reattaches-after-return ()
  "Leaving and returning to a visible Terminal reattaches exactly once."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-test-pane-host--ready-app app "t1"))
             (session (herdr-app-session app))
             (terminal (herdr-session-terminal session "t1"))
             (terminal-key (plist-get terminal :key))
             (recorder (herdr-test-pane-host--transport-recorder))
             attachment bridge engine)
        (herdr-test-pane-host--with-transport-stubs
         recorder
         (lambda ()
           (setq attachment
                 (herdr-app-attach-terminal
                  app "t1" :columns 100 :rows 40
                  :engine-adapter
                  (herdr-test-pane-host--engine-adapter))
                 bridge (herdr-app-attachment-bridge attachment)
                 engine (herdr-terminal-bridge-engine bridge))
           ;; Visible with no requests keeps the established channel.
           (should (= 1 (herdr-test-pane-host--sync app terminal-key)))
           (should (eq (herdr-terminal-bridge-state bridge) 'attached))
           (should (= 1 (plist-get recorder :attach-calls)))
           ;; Leaving the active Tab detaches but retains Engine and buffer.
           (should (zerop (herdr-test-pane-host--sync app nil)))
           (should (eq (herdr-terminal-bridge-state bridge) 'detached))
           (should (= 1 (plist-get recorder :close-channel-calls)))
           (should (herdr-terminal-engine-p engine))
           ;; Returning with no request reattaches once.
           (should (= 1 (herdr-test-pane-host--sync app terminal-key)))
           (should (eq (herdr-terminal-bridge-state bridge) 'attached))
           (should (= 2 (plist-get recorder :attach-calls)))
           (should (= 7 (herdr-app-attachment-channel attachment)))
           (let ((parameters
                  (car (plist-get recorder :attach-params))))
             (should (= 100 (herdr-test-pane-host--attach-param
                             parameters "cols")))
             (should (= 40 (herdr-test-pane-host--attach-param
                            parameters "rows")))
             (should (eq t (herdr-test-pane-host--attach-param
                            parameters "resumed"))))
           (should (eq engine (herdr-terminal-bridge-engine bridge)))
           (should (= 1
                      (hash-table-count
                       (herdr-app-terminal-attachments app))))
           ;; ASCII and CJK input reach the restored channel.
           (herdr-terminal-engine-send-user engine "abc")
           (herdr-terminal-engine-send-user engine "中文")
           (should
            (equal
             (nreverse (plist-get recorder :frames))
             (list (list 7 herdr-transport-frame-data "abc")
                   (list 7 herdr-transport-frame-data "中文")))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(ert-deftest herdr-test-app-visible-attached-empty-requests-keeps-channel ()
  "An attached visible Terminal with empty requests is never reattached."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-test-pane-host--ready-app app "t1"))
             (terminal
              (herdr-session-terminal (herdr-app-session app) "t1"))
             (terminal-key (plist-get terminal :key))
             (recorder (herdr-test-pane-host--transport-recorder)))
        (herdr-test-pane-host--with-transport-stubs
         recorder
         (lambda ()
           (let* ((attachment
                   (herdr-app-attach-terminal
                    app "t1"
                    :engine-adapter
                    (herdr-test-pane-host--engine-adapter)))
                  (bridge (herdr-app-attachment-bridge attachment)))
             (dotimes (_ 3)
               (should (= 1
                          (herdr-test-pane-host--sync
                           app terminal-key))))
             (should (eq (herdr-terminal-bridge-state bridge) 'attached))
             (should (= 1 (plist-get recorder :attach-calls)))
             (should (zerop (plist-get recorder :close-channel-calls)))
             (should (= 7 (herdr-app-attachment-channel attachment)))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(ert-deftest herdr-test-app-visible-placeholder-request-attaches-once ()
  "A placeholder request still attaches its visible live Terminal."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-test-pane-host--ready-app app "t1"))
             (terminal
              (herdr-session-terminal (herdr-app-session app) "t1"))
             (terminal-key (plist-get terminal :key))
             (recorder (herdr-test-pane-host--transport-recorder)))
        (herdr-test-pane-host--with-transport-stubs
         recorder
         (lambda ()
           (herdr-test-pane-host--with-engine-adapter
            (lambda ()
              (should
               (= 1
                  (herdr-test-pane-host--sync
                   app terminal-key
                   (list (herdr-test-pane-host--bound-request
                          terminal-key)))))
              (should (= 1 (plist-get recorder :attach-calls)))
              (let* ((attachment
                      (herdr-app-terminal-attachment app "t1"))
                     (bridge
                      (herdr-app-attachment-bridge attachment)))
                (should (eq (herdr-terminal-bridge-state bridge)
                            'attached))
                (should (= 7
                           (herdr-app-attachment-channel
                            attachment)))))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(ert-deftest herdr-test-app-visible-resize-only-request-does-not-attach ()
  "A resize-only request resizes without attaching a visible Terminal."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-test-pane-host--ready-app app "t1"))
             (terminal
              (herdr-session-terminal (herdr-app-session app) "t1"))
             (terminal-key (plist-get terminal :key))
             (recorder (herdr-test-pane-host--transport-recorder)))
        (herdr-test-pane-host--with-transport-stubs
         recorder
         (lambda ()
           (let* ((attachment
                   (herdr-app-attach-terminal
                    app "t1"
                    :engine-adapter
                    (herdr-test-pane-host--engine-adapter)))
                  (bridge (herdr-app-attachment-bridge attachment))
                  (engine (herdr-terminal-bridge-engine bridge)))
             (should
              (= 1
                 (herdr-test-pane-host--sync
                  app terminal-key
                  (list (list :terminal-key terminal-key
                              :terminal-address "t1"
                              :columns 90
                              :rows 30)))))
             (should (= 1 (plist-get recorder :resize-calls)))
             (should (equal (plist-get recorder :resizes)
                            '((7 90 30))))
             (should (= 1 (plist-get recorder :attach-calls)))
             (should (zerop (plist-get recorder :close-channel-calls)))
             (should (eq (herdr-terminal-bridge-state bridge) 'attached))
             (should (= 90 (herdr-terminal-engine-columns engine)))
             (should (= 30 (herdr-terminal-engine-rows engine)))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(ert-deftest herdr-test-app-visible-lost-terminal-reattaches ()
  "A lost visible Terminal is reattached by the visible pass."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-test-pane-host--ready-app app "t1"))
             (terminal
              (herdr-session-terminal (herdr-app-session app) "t1"))
             (terminal-key (plist-get terminal :key))
             (recorder (herdr-test-pane-host--transport-recorder)))
        (herdr-test-pane-host--with-transport-stubs
         recorder
         (lambda ()
           (let* ((attachment
                   (herdr-app-attach-terminal
                    app "t1"
                    :engine-adapter
                    (herdr-test-pane-host--engine-adapter)))
                  (bridge (herdr-app-attachment-bridge attachment)))
             (herdr-terminal-bridge-lost
              bridge (herdr-app-attachment-epoch attachment) "test loss")
             (should (eq (herdr-terminal-bridge-state bridge) 'lost))
             (should (= 1
                        (herdr-test-pane-host--sync
                         app terminal-key)))
             (should (eq (herdr-terminal-bridge-state bridge)
                         'attached))
             (should (= 2 (plist-get recorder :attach-calls)))
             (should (= 7 (herdr-app-attachment-channel attachment)))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(ert-deftest herdr-test-app-visible-ended-terminal-is-never-attached ()
  "An ended Terminal is not attached by request or visible passes."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-test-pane-host--ready-app app "t1"))
             (terminal
              (herdr-session-terminal (herdr-app-session app) "t1"))
             (terminal-key (plist-get terminal :key))
             attachment bridge
             (attempts 0))
        (setq attachment (herdr-test-pane-host--attach app "t1")
              bridge (herdr-app-attachment-bridge attachment))
        (herdr-app-close-terminal app "t1" "finished")
        (should (eq (herdr-terminal-bridge-state bridge) 'ended))
        (cl-letf
            (((symbol-function 'herdr-app-attach-terminal)
              (lambda (&rest _arguments)
                (setq attempts (1+ attempts))
                'attempted)))
          (herdr-test-pane-host--sync
           app terminal-key
           (list (herdr-test-pane-host--bound-request terminal-key))))
        (should (zerop attempts))
        (should (eq (herdr-terminal-bridge-state bridge) 'ended)))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(ert-deftest herdr-test-app-visible-request-attach-failure-not-retried ()
  "A failed attach is attempted once per reconcile round."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-test-pane-host--ready-app app "t1"))
             (terminal
              (herdr-session-terminal (herdr-app-session app) "t1"))
             (terminal-key (plist-get terminal :key))
             (attempts 0))
        (cl-letf
            (((symbol-function 'herdr-app-attach-terminal)
              (lambda (&rest _arguments)
                (setq attempts (1+ attempts))
                (error "attach failed"))))
          (herdr-test-pane-host--sync
           app terminal-key
           (list (herdr-test-pane-host--bound-request terminal-key)
                 (herdr-test-pane-host--bound-request terminal-key))))
        (should (= 1 attempts))
        (should (herdr-app-last-error app)))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(ert-deftest herdr-test-app-visible-attaching-leave-discards-stale-epoch ()
  "Leaving while attaching invalidates the pending stale attach result."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport (herdr-test-pane-host--ready-app app "t1"))
             (terminal
              (herdr-session-terminal (herdr-app-session app) "t1"))
             (terminal-key (plist-get terminal :key))
             (recorder (herdr-test-pane-host--transport-recorder)))
        (herdr-test-pane-host--with-transport-stubs
         recorder
         (lambda ()
           (let* ((attachment
                   (herdr-app-attach-terminal
                    app "t1"
                    :engine-adapter
                    (herdr-test-pane-host--engine-adapter)))
                  (bridge (herdr-app-attachment-bridge attachment))
                  (in-flight-epoch nil))
             ;; Establish the visible set before modelling an in-flight attach.
             (herdr-test-pane-host--sync app terminal-key)
             ;; Model an in-flight reattach through the App's Terminal Host:
             ;; the retained view detaches, then a new attach starts without
             ;; its confirmation, and the old channel is already gone.
             (let ((host (herdr-app-terminal-host app)))
               (herdr-terminal-host-detach-terminal
                host terminal-key)
               (setf (herdr-app-attachment-channel attachment) nil)
               (herdr-terminal-host-reattach
                host terminal-key
                :pane-key terminal-key
                :tab-key herdr-app-terminal-tab-key)
               (setq in-flight-epoch
                     (plist-get
                      (herdr-terminal-host-view host terminal-key)
                      :attach-epoch)))
             (should (eq (herdr-terminal-bridge-state bridge)
                         'attaching))
             ;; Leaving detaches and increments the epoch.
             (herdr-test-pane-host--sync app nil)
             (should (eq (herdr-terminal-bridge-state bridge)
                         'detached))
             ;; The late completion for the old epoch is discarded.
             (should-not
              (herdr-terminal-bridge-attached bridge in-flight-epoch))
             (should (eq (herdr-terminal-bridge-state bridge)
                         'detached))
             ;; Returning reattaches once through the visible pass.
             (should (= 1
                        (herdr-test-pane-host--sync
                         app terminal-key)))
             (should (eq (herdr-terminal-bridge-state bridge)
                         'attached))
             (should (= 2 (plist-get recorder :attach-calls)))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(ert-deftest herdr-test-app-visible-round-trips-do-not-grow-state ()
  "Repeated Tab round trips keep one attachment, Engine and buffer."
  (let (buffer)
    (unwind-protect
        (let* ((app (herdr-app-start 's1 'l1))
               (_transport (herdr-test-pane-host--ready-app app "t1"))
               (terminal
                (herdr-session-terminal (herdr-app-session app) "t1"))
               (terminal-key (plist-get terminal :key))
               (recorder (herdr-test-pane-host--transport-recorder))
               (before-windows (length (window-list))))
          (setq buffer (generate-new-buffer " *Herdr Test Terminal t1*"))
          (let ((adapter
                 (list
                  :create
                  (lambda (engine)
                    (setf (herdr-terminal-engine-owned-buffer engine)
                          buffer)
                    (list :buffer buffer))
                  :feed (lambda (&rest _arguments) nil)
                  :send
                  (lambda (engine _backend bytes source)
                    (funcall
                     (herdr-terminal-engine-input-callback engine)
                     bytes source))
                  :resize (lambda (&rest _arguments) nil)
                  :close
                  (lambda (engine _backend)
                    (when (buffer-live-p buffer)
                      (kill-buffer buffer))
                    (setf (herdr-terminal-engine-owned-buffer engine)
                          nil)))))
            (herdr-test-pane-host--with-transport-stubs
             recorder
             (lambda ()
               (let* ((attachment
                       (herdr-app-attach-terminal
                        app "t1" :engine-adapter adapter))
                      (bridge
                       (herdr-app-attachment-bridge attachment))
                      (engine (herdr-terminal-bridge-engine bridge)))
                 (dotimes (_ 3)
                   (should
                    (= 1 (herdr-test-pane-host--sync
                          app terminal-key)))
                   (should
                    (zerop (herdr-test-pane-host--sync app nil))))
                 (should
                  (= 1 (herdr-test-pane-host--sync
                        app terminal-key)))
                 (should (eq (herdr-terminal-bridge-state bridge)
                             'attached))
                 (should (= 4 (plist-get recorder :attach-calls)))
                 (should (= 3
                            (plist-get recorder
                                       :close-channel-calls)))
                 (should (= 1
                            (hash-table-count
                             (herdr-app-terminal-attachments app))))
                 (should (eq engine
                             (herdr-terminal-bridge-engine bridge)))
                 (should (eq buffer
                             (herdr-terminal-engine-owned-buffer
                              engine)))
                 (should (buffer-live-p buffer))
                 (should (= 1
                            (length
                             (cl-remove-if-not
                              (lambda (candidate)
                                (string-prefix-p
                                 " *Herdr Test Terminal"
                                 (buffer-name candidate)))
                              (buffer-list)))))
                 (should (= before-windows
                            (length (window-list)))))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (when (herdr-app-active-p)
        (herdr-app-stop)))))

(ert-deftest herdr-test-app-visible-missing-bridge-uses-terminal-facts ()
  "A visible Terminal without a bridge attaches with facts dimensions."
  (unwind-protect
      (let* ((app (herdr-app-start 's1 'l1))
             (_transport
              (herdr-test-pane-host--ready-app app "t1" 90 30))
             (terminal
              (herdr-session-terminal (herdr-app-session app) "t1"))
             (terminal-key (plist-get terminal :key))
             (recorder (herdr-test-pane-host--transport-recorder)))
        (herdr-test-pane-host--with-transport-stubs
         recorder
         (lambda ()
           (herdr-test-pane-host--with-engine-adapter
            (lambda ()
              (should
               (= 1 (herdr-test-pane-host--sync
                     app terminal-key)))
              (should (= 1 (plist-get recorder :attach-calls)))
              (let ((parameters
                     (car (plist-get recorder :attach-params))))
                (should (= 90
                           (herdr-test-pane-host--attach-param
                            parameters "cols")))
                (should (= 30
                           (herdr-test-pane-host--attach-param
                            parameters "rows")))
                (should (eq :false
                            (herdr-test-pane-host--attach-param
                             parameters "resumed"))))
              (let* ((attachment
                      (herdr-app-terminal-attachment app "t1"))
                     (bridge
                      (herdr-app-attachment-bridge attachment)))
                (should (eq (herdr-terminal-bridge-state bridge)
                            'attached))))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))))

(provide 'herdr-app-pane-host-lifecycle-tests)
;;; herdr-app-pane-host-lifecycle-tests.el ends here
