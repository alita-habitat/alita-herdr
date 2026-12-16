;;; herdr-m4-s2-multi-pane-tests.el --- M4-S2 multi-Pane App lifecycle tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 3 coverage at the composition root: several Panes with distinct
;; Terminals attached at once, per-Pane detach/reattach, resize, lost and
;; restarted single-flight, ended isolation, App stop cleanup and repeated
;; Tab round trips.  Transport is stubbed at its public functions, so the
;; real App -> Host -> Bridge -> Engine data plane runs in every test.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-app)

(defconst herdr-m4-s2-app--terminal-prefix " *herdr-m4-s2-app-terminal*"
  "Prefix of buffers created by the multi-Pane App adapter.")

(cl-defstruct (herdr-m4-s2-streams
               (:constructor herdr-m4-s2-streams--make))
  operations
  creates
  buffers)

(cl-defstruct (herdr-m4-s2-recorder
               (:constructor herdr-m4-s2-recorder--make))
  attach-calls
  channels
  handlers
  credits
  resizes
  frames
  closed
  next-channel
  fail)

(defun herdr-m4-s2-app--recorder (&rest arguments)
  "Return a Transport recorder initialised with ARGUMENTS."
  (apply #'herdr-m4-s2-recorder--make
         :channels (make-hash-table :test #'equal)
         :handlers (make-hash-table :test #'equal)
         :next-channel 7
         arguments))

(defun herdr-m4-s2-app--cleanup-buffers ()
  "Kill buffers left by an aborted multi-Pane App test."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p herdr-m4-s2-app--terminal-prefix
                           (buffer-name buffer))
      (kill-buffer buffer))))

(defun herdr-m4-s2-app--start (session-id layout-id)
  "Start APP for SESSION-ID and LAYOUT-ID without a supervisor timer.
The tests drive reattach candidates explicitly; a real timer would run
Layout's empty Pane batches mid-test."
  (cl-letf (((symbol-function 'run-at-time)
             (lambda (&rest _arguments) nil)))
    (herdr-app-start session-id layout-id)))

(defun herdr-m4-s2-app--adapter (streams)
  "Return a fake engine adapter recording into STREAMS.
When STREAMS has the `buffers' flag, the adapter owns a real Emacs buffer
so buffer identity and cleanup can be observed."
  (list
   :create
   (lambda (engine)
     (setf (herdr-m4-s2-streams-creates streams)
           (append (herdr-m4-s2-streams-creates streams)
                   (list (herdr-terminal-engine-id engine))))
     (if (not (herdr-m4-s2-streams-buffers streams))
         '(:buffer nil)
       (let ((buffer (generate-new-buffer
                      herdr-m4-s2-app--terminal-prefix)))
         (setf (herdr-terminal-engine-owned-buffer engine) buffer)
         (list :buffer buffer))))
   :feed
   (lambda (engine _backend bytes _source)
     (setf (herdr-m4-s2-streams-operations streams)
           (append (herdr-m4-s2-streams-operations streams)
                   (list (list :feed
                               (herdr-terminal-engine-id engine)
                               bytes)))))
   :send
   (lambda (engine _backend bytes source)
     (setf (herdr-m4-s2-streams-operations streams)
           (append (herdr-m4-s2-streams-operations streams)
                   (list (list :send
                               (herdr-terminal-engine-id engine)
                               bytes source))))
     (herdr-terminal-engine--emit engine bytes source))
   :resize
   (lambda (engine _backend columns rows)
     (setf (herdr-m4-s2-streams-operations streams)
           (append (herdr-m4-s2-streams-operations streams)
                   (list (list :resize
                               (herdr-terminal-engine-id engine)
                               columns rows)))))
   :close
   (lambda (engine backend)
     (let ((buffer (plist-get backend :buffer)))
       (setf (herdr-m4-s2-streams-operations streams)
             (append (herdr-m4-s2-streams-operations streams)
                     (list (list :close
                                 (herdr-terminal-engine-id engine)
                                 buffer))))
       (when (buffer-live-p buffer)
         (kill-buffer buffer))))))

(defun herdr-m4-s2-app--ready-app (app terminals)
  "Prepare APP as a ready generation-1 Session with TERMINALS.
TERMINALS is a list of (ADDRESS COLUMNS ROWS)."
  (let* ((transport (herdr-app-transport app))
         (session (herdr-app-session app)))
    (setf (herdr-transport-state transport) 'connected
          (herdr-transport-phase transport) 'framed
          (herdr-transport-connection-generation transport) 1
          (herdr-transport-hello transport)
          '(("features" . ["automatic_input" "resize_notifications"])))
    (herdr-session-set-core session "core-m4-s2" "m4-s2")
    (setf (herdr-session-state session) 'ready
          (herdr-session-subscribed session) t
          (herdr-session-connection-generation session) 1
          (herdr-session-subscription-epoch session) 1)
    (herdr-session-apply-snapshot
     session
     `(("seq" . 1)
       ("terminals" . ,(vconcat
                        (mapcar
                         (lambda (terminal)
                           `(("address" . ,(nth 0 terminal))
                             ("state" . "live")
                             ("pid" . 4242)
                             ("cwd" . "/tmp")
                             ("cols" . ,(nth 1 terminal))
                             ("rows" . ,(nth 2 terminal))
                             ("created_ms" . 1)))
                         terminals)))))
    transport))

(defun herdr-m4-s2-app--terminal-key (app terminal-id)
  "Return APP's stable Session Terminal key for TERMINAL-ID."
  (plist-get (herdr-session-terminal (herdr-app-session app) terminal-id)
             :key))

(defun herdr-m4-s2-app--with-transport-stubs (recorder function)
  "Call FUNCTION with Transport stubs recording into RECORDER."
  (cl-letf
      (((symbol-function 'herdr-transport-call)
        (lambda (_transport _method parameters &optional _timeout)
          (let* ((terminal-id
                  (cdr (assoc "terminal" parameters)))
                 (channel
                  (gethash terminal-id
                           (herdr-m4-s2-recorder-channels recorder))))
            (when channel
              (setf (herdr-m4-s2-recorder-channels recorder)
                    (progn
                      (remhash terminal-id
                               (herdr-m4-s2-recorder-channels recorder))
                      (herdr-m4-s2-recorder-channels recorder))))
            (setq channel (herdr-m4-s2-recorder-next-channel recorder))
            (setf (herdr-m4-s2-recorder-next-channel recorder)
                  (1+ channel)
                  (herdr-m4-s2-recorder-attach-calls recorder)
                  (append (herdr-m4-s2-recorder-attach-calls recorder)
                          (list (list terminal-id channel))))
            (puthash terminal-id channel
                     (herdr-m4-s2-recorder-channels recorder))
            (when (equal terminal-id
                         (herdr-m4-s2-recorder-fail recorder))
              (signal 'herdr-app-terminal-error
                      (list "simulated attach failure" terminal-id)))
            `(("channel" . ,channel)
              ("automatic_input" . t)
              ("resize_notifications" . t)))))
       ((symbol-function 'herdr-transport-register-channel)
        (lambda (_transport channel handler _replay)
          (puthash channel handler
                   (herdr-m4-s2-recorder-handlers recorder))
          nil))
       ((symbol-function 'herdr-transport-unregister-channel)
        (lambda (_transport channel)
          (setf (herdr-m4-s2-recorder-closed recorder)
                (append (herdr-m4-s2-recorder-closed recorder)
                        (list channel)))
          (remhash channel
                   (herdr-m4-s2-recorder-handlers recorder))
          nil))
       ((symbol-function 'herdr-transport-close-channel)
        (lambda (_transport channel)
          (setf (herdr-m4-s2-recorder-closed recorder)
                (append (herdr-m4-s2-recorder-closed recorder)
                        (list channel)))
          (remhash channel
                   (herdr-m4-s2-recorder-handlers recorder))
          nil))
       ((symbol-function 'herdr-transport-send-credit)
        (lambda (_transport channel bytes)
          (setf (herdr-m4-s2-recorder-credits recorder)
                (append (herdr-m4-s2-recorder-credits recorder)
                        (list (list channel bytes))))
          nil))
       ((symbol-function 'herdr-transport-send-resize)
        (lambda (_transport channel columns rows)
          (setf (herdr-m4-s2-recorder-resizes recorder)
                (append (herdr-m4-s2-recorder-resizes recorder)
                        (list (list channel columns rows))))
          nil))
       ((symbol-function 'herdr-transport-send-frame)
        (lambda (_transport channel kind payload)
          (setf (herdr-m4-s2-recorder-frames recorder)
                (append (herdr-m4-s2-recorder-frames recorder)
                        (list (list channel kind payload))))
          nil))
       ((symbol-function 'herdr-transport-send-automatic-input)
        (lambda (_transport channel payload)
          (setf (herdr-m4-s2-recorder-frames recorder)
                (append (herdr-m4-s2-recorder-frames recorder)
                        (list (list channel 'automatic payload))))
          nil)))
    (funcall function)))

(defun herdr-m4-s2-app--attach (app terminal-id streams &rest arguments)
  "Attach APP TERMINAL-ID with STREAMS and optional ARGUMENTS."
  (apply #'herdr-app-attach-terminal
         app terminal-id
         :engine-adapter (herdr-m4-s2-app--adapter streams)
         arguments))

(defun herdr-m4-s2-app--sync (app keys &optional requests)
  "Reconcile APP with visible Terminal KEYS and REQUESTS.
A nil or empty KEYS list models leaving every Pane's visible area."
  (herdr-app--sync-visible-pane-host-terminals
   app
   (list
    (list :frame (selected-frame)
          :tab-key
          (and keys
               (herdr-layout-tab-key "core-m4-s2" "space" "tab"))
          :requests requests
          :visible-terminal-keys
          (mapcar (lambda (key) (copy-tree key t)) keys)))))

(defun herdr-m4-s2-app--frame (recorder transport channel kind payload)
  "Deliver one Terminal attach frame KIND and PAYLOAD for CHANNEL."
  (let ((handler
         (gethash channel
                  (herdr-m4-s2-recorder-handlers recorder))))
    (unless handler
      (ert-fail (format "No frame handler registered for channel %s"
                        channel)))
    (funcall handler
             transport
             (list :connection-generation 1
                   :kind-name kind
                   :payload payload))))

(defun herdr-m4-s2-app--calls (recorder terminal-id)
  "Return RECORDER's attach calls for TERMINAL-ID in call order."
  (cl-remove-if-not
   (lambda (call) (equal (car call) terminal-id))
   (herdr-m4-s2-recorder-attach-calls recorder)))

(defun herdr-m4-s2-app--bridge-binding-count (app)
  "Return APP's active bridge-lifecycle binding count."
  (let ((runtime (herdr-app-runtime app))
        (count 0))
    (dolist (binding (herdr-runtime-bindings runtime))
      (when (eq (plist-get binding :id) 'bridge-lifecycle)
        (cl-incf count)))
    count))

(defun herdr-m4-s2-app--live-terminal-buffers ()
  "Return live buffers owned by the multi-Pane App adapter."
  (let (buffers)
    (dolist (buffer (buffer-list))
      (when (and (buffer-live-p buffer)
                 (string-prefix-p herdr-m4-s2-app--terminal-prefix
                                  (buffer-name buffer)))
        (push buffer buffers)))
    buffers))

(ert-deftest herdr-m4-s2-app-two-panes-stream-independently ()
  "Two Panes keep independent attach channels, feeds, credits and input."
  (unwind-protect
      (let* ((app (herdr-m4-s2-app--start 'm4-s2-s1 'm4-s2-l1))
             (recorder (herdr-m4-s2-app--recorder))
             (streams (herdr-m4-s2-streams--make)))
        (herdr-m4-s2-app--ready-app
         app '(("t1" 80 24) ("t2" 100 30)))
        (herdr-m4-s2-app--with-transport-stubs
         recorder
         (lambda ()
           (let* ((transport (herdr-app-transport app))
                  (attachment-1
                   (herdr-m4-s2-app--attach app "t1" streams))
                  (attachment-2
                   (herdr-m4-s2-app--attach
                    app "t2" streams :columns 100 :rows 30))
                  (bridge-1 (herdr-app-attachment-bridge attachment-1))
                  (bridge-2 (herdr-app-attachment-bridge attachment-2))
                  (channel-1 (herdr-app-attachment-channel attachment-1))
                  (channel-2 (herdr-app-attachment-channel attachment-2)))
             (should (= channel-1 7))
             (should (= channel-2 8))
             (should (eq (herdr-terminal-bridge-state bridge-1)
                         'attached))
             (should (eq (herdr-terminal-bridge-state bridge-2)
                         'attached))
             (should-not (eq (herdr-terminal-bridge-engine bridge-1)
                             (herdr-terminal-bridge-engine bridge-2)))
             ;; Output frames are credited only for their own channel.
             (herdr-m4-s2-app--frame
              recorder transport channel-1 'data "abc")
             (should (equal (herdr-m4-s2-recorder-credits recorder)
                            '((7 3))))
             (herdr-m4-s2-app--frame
              recorder transport channel-2 'data "de")
             (should (equal (herdr-m4-s2-recorder-credits recorder)
                            '((7 3) (8 2))))
             ;; Each Engine consumed only its own bytes.
             (should
              (equal (cl-remove-if-not
                      (lambda (operation)
                        (eq (car operation) :feed))
                      (herdr-m4-s2-streams-operations streams))
                     '((:feed "t1" "abc") (:feed "t2" "de"))))
             ;; Input from one Pane never reaches the other channel.
             (herdr-app-send-terminal-input app "t1" "x" 'user)
             (herdr-app-send-terminal-input app "t2" "yz" 'user)
             (should (equal (herdr-m4-s2-recorder-frames recorder)
                            '((7 0 "x") (8 0 "yz"))))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))
    (herdr-m4-s2-app--cleanup-buffers)))

(ert-deftest herdr-m4-s2-app-detach-one-visible-pane-spares-others ()
  "Leaving one Pane's visible area detaches only that Pane's Terminal."
  (unwind-protect
      (let* ((app (herdr-m4-s2-app--start 'm4-s2-s1 'm4-s2-l1))
             (recorder (herdr-m4-s2-app--recorder))
             (streams (herdr-m4-s2-streams--make))
             (key-1 nil)
             (key-2 nil))
        (herdr-m4-s2-app--ready-app
         app '(("t1" 80 24) ("t2" 100 30)))
        (setq key-1 (herdr-m4-s2-app--terminal-key app "t1")
              key-2 (herdr-m4-s2-app--terminal-key app "t2"))
        (herdr-m4-s2-app--with-transport-stubs
         recorder
         (lambda ()
           (let* ((attachment-1
                   (herdr-m4-s2-app--attach app "t1" streams))
                  (attachment-2
                   (herdr-m4-s2-app--attach
                    app "t2" streams :columns 100 :rows 30))
                  (bridge-1 (herdr-app-attachment-bridge attachment-1))
                  (bridge-2 (herdr-app-attachment-bridge attachment-2))
                  (engine-1 (herdr-terminal-bridge-engine bridge-1))
                  (engine-2 (herdr-terminal-bridge-engine bridge-2)))
             ;; Both visible: nothing detaches.
             (should (= 2 (herdr-m4-s2-app--sync
                           app (list key-1 key-2))))
             (should (eq (herdr-terminal-bridge-state bridge-1)
                         'attached))
             ;; One Pane leaves: only its Terminal detaches.
             (should (= 1 (herdr-m4-s2-app--sync app (list key-2))))
             (should (eq (herdr-terminal-bridge-state bridge-1)
                         'detached))
             (should (eq (herdr-terminal-bridge-state bridge-2)
                         'attached))
             (should-not (herdr-app-attachment-channel attachment-1))
             (should (= 8 (herdr-app-attachment-channel attachment-2)))
             (should (eq (herdr-terminal-engine-state engine-1) 'alive))
             (should (eq engine-2
                         (herdr-terminal-bridge-engine bridge-2)))
             ;; Repeating the same visible set is an idempotent no-op.
             (should (= 1 (herdr-m4-s2-app--sync app (list key-2))))
             (should (= 1 (length
                           (herdr-m4-s2-app--calls recorder "t2"))))
             ;; Returning reattaches only the Pane that left.
             (should (= 2 (herdr-m4-s2-app--sync
                           app (list key-1 key-2))))
             (should (eq (herdr-terminal-bridge-state bridge-1)
                         'attached))
             (should (= 2 (length
                           (herdr-m4-s2-app--calls recorder "t1"))))
             (should (= 1 (length
                           (herdr-m4-s2-app--calls recorder "t2"))))
             (should (eq engine-1
                         (herdr-terminal-bridge-engine bridge-1)))
             (should (= 9 (herdr-app-attachment-channel attachment-1)))
             (should (= 8 (herdr-app-attachment-channel attachment-2)))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))
    (herdr-m4-s2-app--cleanup-buffers)))

(ert-deftest herdr-m4-s2-app-multi-pane-resize-is-per-pane-and-deduped ()
  "Each Pane resizes with its own geometry and repeats are deduped."
  (unwind-protect
      (let* ((app (herdr-m4-s2-app--start 'm4-s2-s1 'm4-s2-l1))
             (recorder (herdr-m4-s2-app--recorder))
             (streams (herdr-m4-s2-streams--make))
             (key-1 nil)
             (key-2 nil)
             (requests nil))
        (herdr-m4-s2-app--ready-app
         app '(("t1" 80 24) ("t2" 100 30)))
        (setq key-1 (herdr-m4-s2-app--terminal-key app "t1")
              key-2 (herdr-m4-s2-app--terminal-key app "t2")
              requests
              (list (list :terminal-key key-1
                          :terminal-address "t1"
                          :columns 90 :rows 28
                          :binding-status 'bound)
                    (list :terminal-key key-2
                          :terminal-address "t2"
                          :columns 110 :rows 32
                          :binding-status 'bound)))
        (herdr-m4-s2-app--with-transport-stubs
         recorder
         (lambda ()
           (let* ((attachment-1
                   (herdr-m4-s2-app--attach app "t1" streams))
                  (attachment-2
                   (herdr-m4-s2-app--attach
                    app "t2" streams :columns 100 :rows 30))
                  (bridge-1 (herdr-app-attachment-bridge attachment-1))
                  (bridge-2 (herdr-app-attachment-bridge attachment-2))
                  (engine-1 (herdr-terminal-bridge-engine bridge-1))
                  (engine-2 (herdr-terminal-bridge-engine bridge-2)))
             (herdr-m4-s2-app--sync
              app (list key-1 key-2) requests)
             (should (equal (herdr-m4-s2-recorder-resizes recorder)
                            '((7 90 28) (8 110 32))))
             ;; The Engine actually applied each request, not only the port.
             (should (equal (list (herdr-terminal-engine-columns engine-1)
                                  (herdr-terminal-engine-rows engine-1))
                            '(90 28)))
             (should (equal (list (herdr-terminal-engine-columns engine-2)
                                  (herdr-terminal-engine-rows engine-2))
                            '(110 32)))
             ;; Repeating the same geometry is deduped per Pane.
             (herdr-m4-s2-app--sync
              app (list key-1 key-2) requests)
             (should (equal (herdr-m4-s2-recorder-resizes recorder)
                            '((7 90 28) (8 110 32))))
             ;; A resize-only request keeps the visible attachment.
             (herdr-m4-s2-app--sync
              app (list key-1 key-2)
              (list (list :terminal-key key-1
                          :terminal-address "t1"
                          :columns 95 :rows 25)
                    (list :terminal-key key-2
                          :terminal-address "t2"
                          :columns 115 :rows 35)))
             (should (equal (herdr-m4-s2-recorder-resizes recorder)
                            '((7 90 28) (8 110 32)
                              (7 95 25) (8 115 35))))
             (should (eq (herdr-terminal-bridge-state bridge-1)
                         'attached))
             (should (eq (herdr-terminal-bridge-state bridge-2)
                         'attached))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))
    (herdr-m4-s2-app--cleanup-buffers)))

(ert-deftest herdr-m4-s2-app-lost-reattaches-only-one-pane-single-flight ()
  "A lost Terminal reattaches alone, merges retries and spares its neighbour."
  (unwind-protect
      (let* ((app (herdr-m4-s2-app--start 'm4-s2-s1 'm4-s2-l1))
             (recorder (herdr-m4-s2-app--recorder))
             (streams (herdr-m4-s2-streams--make)))
        (herdr-m4-s2-app--ready-app
         app '(("t1" 80 24) ("t2" 100 30)))
        (herdr-m4-s2-app--with-transport-stubs
         recorder
         (lambda ()
           (let* ((transport (herdr-app-transport app))
                  (attachment-1
                   (herdr-m4-s2-app--attach app "t1" streams))
                  (attachment-2
                   (herdr-m4-s2-app--attach
                    app "t2" streams :columns 100 :rows 30))
                  (bridge-1 (herdr-app-attachment-bridge attachment-1))
                  (bridge-2 (herdr-app-attachment-bridge attachment-2)))
             (herdr-m4-s2-app--frame
              recorder transport
              (herdr-app-attachment-channel attachment-1)
              'lost "channel-lost")
             (should (eq (herdr-terminal-bridge-state bridge-1) 'lost))
             (should (eq (herdr-terminal-bridge-state bridge-2)
                         'attached))
             (should (= 8 (herdr-app-attachment-channel attachment-2)))
             (should (= 1 (hash-table-count
                           (herdr-app-reattach-candidates app))))
             ;; Single-flight: a failed retry leaves one merged candidate.
             (setf (herdr-m4-s2-recorder-fail recorder) "t1")
             (herdr-app--evaluate-reattach-candidates app)
             (should (= 1 (hash-table-count
                           (herdr-app-reattach-candidates app))))
             (should-not (gethash "t1"
                                  (herdr-app-reattach-in-flight app)))
             (should (eq (herdr-terminal-bridge-state bridge-2)
                         'attached))
             ;; The retry attaches only the affected Terminal.
             (setf (herdr-m4-s2-recorder-fail recorder) nil)
             (herdr-app--evaluate-reattach-candidates app)
             (should (zerop (hash-table-count
                             (herdr-app-reattach-candidates app))))
             (should (eq (herdr-terminal-bridge-state bridge-1)
                         'attached))
             (should (eq (herdr-terminal-bridge-state bridge-2)
                         'attached))
             (should (= 3 (length
                           (herdr-m4-s2-app--calls recorder "t1"))))
             (should (= 1 (length
                           (herdr-m4-s2-app--calls recorder "t2"))))
             (should (= 10 (herdr-app-attachment-channel attachment-1)))
             (should (= 8 (herdr-app-attachment-channel attachment-2)))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))
    (herdr-m4-s2-app--cleanup-buffers)))

(ert-deftest herdr-m4-s2-app-restarted-reattaches-only-one-pane ()
  "A Core restart reattaches only the named Terminal."
  (unwind-protect
      (let* ((app (herdr-m4-s2-app--start 'm4-s2-s1 'm4-s2-l1))
             (recorder (herdr-m4-s2-app--recorder))
             (streams (herdr-m4-s2-streams--make)))
        (herdr-m4-s2-app--ready-app
         app '(("t1" 80 24) ("t2" 100 30)))
        (herdr-m4-s2-app--with-transport-stubs
         recorder
         (lambda ()
           (let* ((attachment-1
                   (herdr-m4-s2-app--attach app "t1" streams))
                  (attachment-2
                   (herdr-m4-s2-app--attach
                    app "t2" streams :columns 100 :rows 30))
                  (bridge-1 (herdr-app-attachment-bridge attachment-1))
                  (bridge-2 (herdr-app-attachment-bridge attachment-2)))
             (herdr-app--handle-terminal-session-event
              app
              (list :transition (list :kind 'restarted :terminal "t1"))
              (list :connection-generation 1 :subscription-epoch 1))
             (should (eq (herdr-terminal-bridge-state bridge-1) 'lost))
             (should (eq (herdr-terminal-bridge-state bridge-2)
                         'attached))
             (should (= 1 (hash-table-count
                           (herdr-app-reattach-candidates app))))
             (herdr-app--evaluate-reattach-candidates app)
             (should (eq (herdr-terminal-bridge-state bridge-1)
                         'attached))
             (should (eq (herdr-terminal-bridge-state bridge-2)
                         'attached))
             (should (= 2 (length
                           (herdr-m4-s2-app--calls recorder "t1"))))
             (should (= 1 (length
                           (herdr-m4-s2-app--calls recorder "t2"))))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))
    (herdr-m4-s2-app--cleanup-buffers)))

(ert-deftest herdr-m4-s2-app-ended-cleans-only-its-pane ()
  "Ending one Terminal leaves the other Pane and ordinary buffers alive."
  (let ((user-buffer (generate-new-buffer " *herdr-m4-s2-user-note*")))
    (unwind-protect
      (let* ((app (herdr-m4-s2-app--start 'm4-s2-s1 'm4-s2-l1))
             (recorder (herdr-m4-s2-app--recorder))
             (streams (herdr-m4-s2-streams--make
                       :operations nil :buffers t)))
        (herdr-m4-s2-app--ready-app
         app '(("t1" 80 24) ("t2" 100 30)))
        (herdr-m4-s2-app--with-transport-stubs
         recorder
         (lambda ()
           (let* ((transport (herdr-app-transport app))
                  (attachment-1
                   (herdr-m4-s2-app--attach app "t1" streams))
                  (attachment-2
                   (herdr-m4-s2-app--attach
                    app "t2" streams :columns 100 :rows 30))
                  (bridge-1 (herdr-app-attachment-bridge attachment-1))
                  (bridge-2 (herdr-app-attachment-bridge attachment-2))
                  (engine-1 (herdr-terminal-bridge-engine bridge-1))
                  (channel-2 (herdr-app-attachment-channel attachment-2)))
             (herdr-m4-s2-app--frame
              recorder transport
              (herdr-app-attachment-channel attachment-1)
              'close "{\"reason\":\"killed\"}")
             (should (eq (herdr-terminal-bridge-state bridge-1) 'ended))
             (should (eq (herdr-terminal-engine-state engine-1) 'closed))
             (should-not (herdr-app-attachment-channel attachment-1))
             (should (zerop (hash-table-count
                             (herdr-app-reattach-candidates app))))
             ;; The neighbour Pane is still attached and still streams.
             (should (eq (herdr-terminal-bridge-state bridge-2)
                         'attached))
             (should (= channel-2
                        (herdr-app-attachment-channel attachment-2)))
             (herdr-m4-s2-app--frame
              recorder transport channel-2 'data "ok")
             (should (equal (herdr-m4-s2-recorder-credits recorder)
                            `((,channel-2 2))))
             (should (buffer-live-p user-buffer))
             ;; The App keeps its ended attachment record for lookup, but
             ;; the Host entry, attachment and buffer are gone.
             (should (= 2 (hash-table-count
                           (herdr-app-terminal-attachments app))))
             (should (= 1 (hash-table-count
                           (herdr-terminal-host-entries
                            (herdr-app-terminal-host app)))))
             (should (eq (herdr-terminal-host-terminal-state
                          (herdr-app-terminal-host app)
                          (herdr-app-attachment-terminal-key attachment-1))
                         nil))))))
    (when (buffer-live-p user-buffer)
      (kill-buffer user-buffer))
      (when (herdr-app-active-p)
        (herdr-app-stop))
      (herdr-m4-s2-app--cleanup-buffers))))

(ert-deftest herdr-m4-s2-app-stop-clears-every-pane ()
  "Stopping APP closes every Pane engine and channel exactly once."
  (let* ((app (herdr-m4-s2-app--start 'm4-s2-s1 'm4-s2-l1))
         (recorder (herdr-m4-s2-app--recorder))
         (streams (herdr-m4-s2-streams--make :operations nil :buffers t))
         (user-buffer (generate-new-buffer " *herdr-m4-s2-user-note*"))
         (host nil))
    (unwind-protect
        (progn
          (herdr-m4-s2-app--ready-app
           app '(("t1" 80 24) ("t2" 100 30)))
          (herdr-m4-s2-app--with-transport-stubs
           recorder
           (lambda ()
             (let* ((attachment-1
                     (herdr-m4-s2-app--attach
                      app "t1" streams :buffer-name " *m4-s2-t1*"))
                    (attachment-2
                     (herdr-m4-s2-app--attach
                      app "t2" streams :columns 100 :rows 30
                      :buffer-name " *m4-s2-t2*"))
                    (bridge-1 (herdr-app-attachment-bridge attachment-1))
                    (bridge-2 (herdr-app-attachment-bridge attachment-2)))
               (setq host (herdr-app-terminal-host app))
               (let ((engine-1 (herdr-terminal-bridge-engine bridge-1))
                     (engine-2 (herdr-terminal-bridge-engine bridge-2)))
                 (should (= 2 (hash-table-count
                               (herdr-terminal-host-entries host))))
                 (setq app (prog1 app (herdr-app-stop)))
                 (should (herdr-terminal-host-closed-p host))
                 (should (zerop (hash-table-count
                                 (herdr-terminal-host-entries host))))
                 (should (zerop (hash-table-count
                                 (herdr-terminal-host-attachment-table
                                  host))))
                 (should (zerop (hash-table-count
                                 (herdr-terminal-host-buffers host))))
                 (should (eq (herdr-terminal-engine-state engine-1)
                             'closed))
                 (should (eq (herdr-terminal-engine-state engine-2)
                             'closed))
                 (should-not (herdr-terminal-engine-staging-root
                              engine-1))
                 (should-not (herdr-terminal-engine-staging-root
                              engine-2))
                 (should (equal (sort (copy-sequence
                                       (herdr-m4-s2-recorder-closed
                                        recorder))
                                      #'<)
                                '(7 8)))
                 (should (buffer-live-p user-buffer))
                 ;; Stopping again is idempotent and closes nothing more.
                 (should-not (herdr-app-stop))
                 (should (= 1 (plist-get
                               (herdr-terminal-host-stats host)
                               :cleanup-count))))))))
      (when (buffer-live-p user-buffer)
        (kill-buffer user-buffer))
      (when (herdr-app-active-p)
        (herdr-app-stop))
      (herdr-m4-s2-app--cleanup-buffers))))

(ert-deftest herdr-m4-s2-app-tab-round-trips-do-not-grow-state ()
  "Two Tab round trips keep channel, buffer and window counts stable."
  (unwind-protect
      (let* ((app (herdr-m4-s2-app--start 'm4-s2-s1 'm4-s2-l1))
             (recorder (herdr-m4-s2-app--recorder))
             (streams (herdr-m4-s2-streams--make :operations nil :buffers t))
             (key-1 nil)
             (key-2 nil)
             (windows (length (window-list)))
             (snapshot nil))
        (herdr-m4-s2-app--ready-app
         app '(("t1" 80 24) ("t2" 100 30)))
        (setq key-1 (herdr-m4-s2-app--terminal-key app "t1")
              key-2 (herdr-m4-s2-app--terminal-key app "t2"))
        (herdr-m4-s2-app--with-transport-stubs
         recorder
         (lambda ()
           (let* ((attachment-1
                   (herdr-m4-s2-app--attach
                    app "t1" streams :buffer-name " *m4-s2-t1*"))
                  (attachment-2
                   (herdr-m4-s2-app--attach
                    app "t2" streams :columns 100 :rows 30
                    :buffer-name " *m4-s2-t2*"))
                  (host (herdr-app-terminal-host app)))
             (setq snapshot
                   (list :bridges
                         (list (herdr-app-attachment-bridge attachment-1)
                               (herdr-app-attachment-bridge attachment-2))
                         :engines
                         (list (herdr-terminal-bridge-engine
                                (herdr-app-attachment-bridge attachment-1))
                               (herdr-terminal-bridge-engine
                                (herdr-app-attachment-bridge attachment-2)))
                         :buffers
                         (list (herdr-terminal-host-terminal-buffer
                                host (herdr-app-attachment-terminal-key
                                      attachment-1))
                               (herdr-terminal-host-terminal-buffer
                                host (herdr-app-attachment-terminal-key
                                      attachment-2)))))
             (dotimes (_ 2)
               (should (= 2 (herdr-m4-s2-app--sync
                             app (list key-1 key-2))))
               (should (= 2 (hash-table-count
                             (herdr-app-terminal-attachments app))))
               (should (= 2 (herdr-m4-s2-app--bridge-binding-count app)))
               (should (= 2 (hash-table-count
                             (herdr-terminal-host-entries host))))
               (should (= 2 (hash-table-count
                             (herdr-terminal-host-attachment-table host))))
               (should (= 2 (hash-table-count
                             (herdr-terminal-host-buffers host))))
               (should (= 2 (length
                             (herdr-m4-s2-app--live-terminal-buffers))))
               ;; Leaving the Tab detaches both Panes.
               (should (zerop (herdr-m4-s2-app--sync app nil)))
               (should (zerop (herdr-m4-s2-app--bridge-binding-count app)))
               (should (= 2 (hash-table-count
                             (herdr-terminal-host-entries host))))
               (should (zerop (hash-table-count
                               (herdr-terminal-host-attachment-table
                                host))))
               (should (equal (list (herdr-app-attachment-bridge
                                     attachment-1)
                                    (herdr-app-attachment-bridge
                                     attachment-2))
                              (plist-get snapshot :bridges)))
               ;; Returning reattaches both with retained views.
               (should (= 2 (herdr-m4-s2-app--sync
                             app (list key-1 key-2))))
               (should (= 2 (hash-table-count
                             (herdr-app-terminal-attachments app))))
               (should (= 2 (herdr-m4-s2-app--bridge-binding-count app)))
               (should (= 2 (hash-table-count
                             (herdr-terminal-host-entries host))))
               (should (= 2 (hash-table-count
                             (herdr-terminal-host-attachment-table host))))
               (should (= 2 (hash-table-count
                             (herdr-terminal-host-buffers host))))
               (should (equal (list (herdr-terminal-bridge-engine
                                     (herdr-app-attachment-bridge
                                      attachment-1))
                                    (herdr-terminal-bridge-engine
                                     (herdr-app-attachment-bridge
                                      attachment-2)))
                              (plist-get snapshot :engines)))
               (should (equal (list (herdr-terminal-host-terminal-buffer
                                     host
                                     (herdr-app-attachment-terminal-key
                                      attachment-1))
                                    (herdr-terminal-host-terminal-buffer
                                     host
                                     (herdr-app-attachment-terminal-key
                                      attachment-2)))
                              (plist-get snapshot :buffers)))
               (should (= windows (length (window-list)))))
             ;; Two rounds created each Engine exactly once.
             (should (equal (herdr-m4-s2-streams-creates streams)
                            '("t1" "t2")))
             (should (= 3 (length
                           (herdr-m4-s2-app--calls recorder "t1"))))
             (should (= 3 (length
                           (herdr-m4-s2-app--calls recorder "t2"))))))))
    (when (herdr-app-active-p)
      (herdr-app-stop))
    (herdr-m4-s2-app--cleanup-buffers)))

(provide 'herdr-m4-s2-multi-pane-tests)

;;; herdr-m4-s2-multi-pane-tests.el ends here
