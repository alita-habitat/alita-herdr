;;; herdr-m4-s2-multi-pane-tests.el --- M4-S2 multi-Pane Terminal Host tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 3 coverage at the Layout-neutral Terminal Host boundary: several
;; Panes with independent Terminals attached at once, per-Pane detach,
;; resize, lost/restarted and ended, host stop cleanup and repeated Tab
;; round trips.  Every test uses a real Bridge/Engine with a fake engine
;; adapter that owns a real Emacs buffer, so buffer identity, staging and
;; lifecycle counters are observable without Ghostel or a Core.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-terminal-engine)
(require 'herdr-terminal-bridge)
(require 'herdr-terminal-host)

(defconst herdr-m4-s2-host--terminal-prefix " *herdr-m4-s2-terminal*"
  "Prefix of buffers created by the multi-Pane test adapter.")

(defun herdr-m4-s2-host--key (address &optional core-id)
  "Return a stable Session Terminal key for ADDRESS and CORE-ID."
  (list :core-id (or core-id "core-m4-s2")
        :address address))

(defun herdr-m4-s2-host--pane (pane-id &optional tab-id)
  "Return a Layout Pane key for PANE-ID and TAB-ID."
  (list :machine-id "core-m4-s2"
        :space-id "space-m4-s2"
        :tab-id (or tab-id "tab-1")
        :pane-id pane-id))

(defun herdr-m4-s2-host--spec (pane-key terminal-key &rest arguments)
  "Return a Pane request for PANE-KEY and TERMINAL-KEY with ARGUMENTS."
  (append (list :pane-key pane-key :terminal-key terminal-key)
          arguments))

(defun herdr-m4-s2-host--state (host terminal-key)
  "Return HOST's attachment state for TERMINAL-KEY."
  (plist-get (herdr-terminal-host-view host terminal-key) :state))

(defun herdr-m4-s2-host--cleanup-buffers ()
  "Kill buffers left by an aborted multi-Pane host test."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p herdr-m4-s2-host--terminal-prefix
                           (buffer-name buffer))
      (kill-buffer buffer))))

(defun herdr-m4-s2-host--adapter (state)
  "Return a fake engine adapter recording into STATE.
STATE is a plist with mutable `:operations' and `:buffers' entries."
  (list
   :create
   (lambda (engine)
     (let ((buffer (generate-new-buffer
                    herdr-m4-s2-host--terminal-prefix)))
       (setf (herdr-terminal-engine-owned-buffer engine) buffer)
       (setf (plist-get state :operations)
             (append (plist-get state :operations)
                     (list (list :create
                                 (herdr-terminal-engine-id engine)
                                 buffer))))
       (list :buffer buffer)))
   :feed
   (lambda (engine _backend bytes _source)
     (setf (plist-get state :operations)
           (append (plist-get state :operations)
                   (list (list :feed
                               (herdr-terminal-engine-id engine)
                               bytes)))))
   :send
   (lambda (engine _backend bytes source)
     (setf (plist-get state :operations)
           (append (plist-get state :operations)
                   (list (list :send
                               (herdr-terminal-engine-id engine)
                               bytes source))))
     (herdr-terminal-engine--emit engine bytes source))
   :resize
   (lambda (engine _backend columns rows)
     (setf (plist-get state :operations)
           (append (plist-get state :operations)
                   (list (list :resize
                               (herdr-terminal-engine-id engine)
                               columns rows)))))
   :close
   (lambda (engine backend)
     (let ((buffer (plist-get backend :buffer)))
       (setf (plist-get state :operations)
             (append (plist-get state :operations)
                     (list (list :close
                                 (herdr-terminal-engine-id engine)
                                 buffer))))
       (when (buffer-live-p buffer)
         (kill-buffer buffer))))))

(defun herdr-m4-s2-host--record (fixture key)
  "Return FIXTURE's recorded calls under KEY in call order."
  (plist-get (plist-get fixture :record) key))

(defun herdr-m4-s2-host--fixture ()
  "Create an isolated multi-Pane Terminal Host fixture.
The returned plist exposes the host and a mutable recorder plist."
  (let* ((state (list :operations nil :buffers nil))
         (record (list :sent nil :resizes nil :credits nil
                       :cleanups nil :events nil))
         (host
          (herdr-terminal-host-create
           :id 'herdr-m4-s2-multi-pane-host
           :session-id 'session-m4-s2
           :engine-adapter (herdr-m4-s2-host--adapter state)
           :send-port
           (lambda (_host terminal-key bytes source)
             (setf (plist-get record :sent)
                   (append (plist-get record :sent)
                           (list (list (plist-get terminal-key :address)
                                       bytes source)))))
           :credit-port
           (lambda (_host terminal-key consumed)
             (setf (plist-get record :credits)
                   (append (plist-get record :credits)
                           (list (list (plist-get terminal-key :address)
                                       consumed)))))
           :resize-port
           (lambda (_host terminal-key columns rows)
             (setf (plist-get record :resizes)
                   (append (plist-get record :resizes)
                           (list (list (plist-get terminal-key :address)
                                       columns rows)))))
           :cleanup-port
           (lambda (_host terminal-key)
             (setf (plist-get record :cleanups)
                   (append (plist-get record :cleanups)
                           (list (plist-get terminal-key :address)))))
           :event-port
           (lambda (_host event)
             (setf (plist-get record :events)
                   (append (plist-get record :events)
                           (list event))))
           :confirm-attach (lambda (_host _view) t))))
    (list :host host
          :state state
          :record record)))

(defun herdr-m4-s2-host--operations (fixture kind)
  "Return FIXTURE's recorded operations of KIND in call order."
  (let (values)
    (dolist (operation (plist-get (plist-get fixture :state) :operations))
      (when (eq (car operation) kind)
        (push (cdr operation) values)))
    (nreverse values)))

(defun herdr-m4-s2-host--events (fixture kind)
  "Return FIXTURE's host events of KIND in call order."
  (cl-remove-if-not
   (lambda (event) (eq (plist-get event :kind) kind))
   (herdr-m4-s2-host--record fixture :events)))

(defun herdr-m4-s2-host--activate (host tab-key specs)
  "Activate TAB-KEY on HOST with SPECS."
  (herdr-terminal-host-activate-tab host tab-key specs))

(ert-deftest herdr-m4-s2-host-three-panes-stream-independently ()
  "Three Panes hold three Terminals whose data planes never cross."
  (let* ((fixture (herdr-m4-s2-host--fixture))
         (host (plist-get fixture :host))
         (keys (list (herdr-m4-s2-host--key "term-a")
                     (herdr-m4-s2-host--key "term-b")
                     (herdr-m4-s2-host--key "term-c")))
         (panes (list (herdr-m4-s2-host--pane "pane-a")
                      (herdr-m4-s2-host--pane "pane-b")
                      (herdr-m4-s2-host--pane "pane-c")))
         (specs (cl-mapcar (lambda (pane key columns rows)
                             (herdr-m4-s2-host--spec
                              pane key :columns columns :rows rows))
                           panes keys '(80 100 120) '(24 30 40))))
    (unwind-protect
        (progn
          (herdr-m4-s2-host--activate host "tab-1" specs)
          (dolist (key keys)
            (should (eq (herdr-m4-s2-host--state host key) 'attached)))
          ;; Each Terminal owns a distinct bridge, engine and buffer.
          (let ((bridges (mapcar (lambda (key)
                                   (herdr-terminal-host-terminal-bridge
                                    host key))
                                 keys))
                (engines (mapcar (lambda (key)
                                   (herdr-terminal-host-terminal-engine
                                    host key))
                                 keys))
                (buffers (mapcar (lambda (key)
                                   (herdr-terminal-host-terminal-buffer
                                    host key))
                                 keys)))
            (should (= 3 (length (delete-dups (copy-sequence bridges)))))
            (should (= 3 (length (delete-dups (copy-sequence engines)))))
            (should (= 3 (length (delete-dups (copy-sequence buffers)))))
            (should (= 3
                       (hash-table-count
                        (herdr-terminal-host-attachment-table host))))
            (should (= 3
                       (hash-table-count
                        (herdr-terminal-host-buffers host)))))
          ;; Desired dimensions are recorded per Terminal.
          (should (equal (mapcar
                          (lambda (key)
                            (let ((view (herdr-terminal-host-view host key)))
                              (list (plist-get view :columns)
                                    (plist-get view :rows))))
                          keys)
                         '((80 24) (100 30) (120 40))))
          ;; Feeding one Terminal only consumes and credits that Terminal.
          (should (= 1 (herdr-terminal-host-feed host (car keys) "a")))
          (should (= 2 (herdr-terminal-host-feed host (cadr keys) "bc")))
          (should (= 3 (herdr-terminal-host-feed host (caddr keys) "def")))
          (should (equal (herdr-m4-s2-host--operations fixture :feed)
                         '(("term-a" "a") ("term-b" "bc") ("term-c" "def"))))
          (should (equal (herdr-m4-s2-host--record fixture :credits)
                         '(("term-a" 1) ("term-b" 2) ("term-c" 3))))
          ;; Outbound input keeps the same per-Terminal isolation.
          (herdr-terminal-host-send-user host (car keys) "x")
          (herdr-terminal-host-send-user host (caddr keys) "yz")
          (should (equal (herdr-m4-s2-host--record fixture :sent)
                         '(("term-a" "x" user)
                           ("term-c" "yz" user)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-m4-s2-host--cleanup-buffers))))

(ert-deftest herdr-m4-s2-host-detach-one-pane-spares-others ()
  "Detaching one visible Pane leaves the other Panes attached."
  (let* ((fixture (herdr-m4-s2-host--fixture))
         (host (plist-get fixture :host))
         (key-a (herdr-m4-s2-host--key "term-a"))
         (key-b (herdr-m4-s2-host--key "term-b"))
         (pane-a (herdr-m4-s2-host--pane "pane-a"))
         (pane-b (herdr-m4-s2-host--pane "pane-b"))
         (specs (list (herdr-m4-s2-host--spec pane-a key-a)
                      (herdr-m4-s2-host--spec pane-b key-b))))
    (unwind-protect
        (progn
          (herdr-m4-s2-host--activate host "tab-1" specs)
          (let ((engine-b (herdr-terminal-host-terminal-engine host key-b))
                (buffer-b (herdr-terminal-host-terminal-buffer host key-b))
                (bridge-b (herdr-terminal-host-terminal-bridge host key-b)))
            (herdr-terminal-host-detach-terminal host key-a)
            (should (eq (herdr-m4-s2-host--state host key-a) 'detached))
            (should (eq (herdr-m4-s2-host--state host key-b) 'attached))
            (should (eq engine-b
                        (herdr-terminal-host-terminal-engine host key-b)))
            (should (eq buffer-b
                        (herdr-terminal-host-terminal-buffer host key-b)))
            (should (eq bridge-b
                        (herdr-terminal-host-terminal-bridge host key-b)))
            (should (= 1 (hash-table-count
                          (herdr-terminal-host-attachment-table host))))
            ;; Reattaching the left Pane is a no-op for its neighbour.
            (herdr-m4-s2-host--activate host "tab-1" specs)
            (should (eq (herdr-m4-s2-host--state host key-a) 'attached))
            (should (eq (herdr-m4-s2-host--state host key-b) 'attached))
            (should (= 2 (plist-get (herdr-terminal-host-view host key-a)
                                    :attach-count)))
            (should (= 1 (plist-get (herdr-terminal-host-view host key-b)
                                    :attach-count)))
            (should (= 2 (hash-table-count
                          (herdr-terminal-host-attachment-table host))))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-m4-s2-host--cleanup-buffers))))

(ert-deftest herdr-m4-s2-host-multi-pane-resize-is-per-pane-and-deduped ()
  "Each Pane resizes with its own geometry and repeated sizes are deduped."
  (let* ((fixture (herdr-m4-s2-host--fixture))
         (host (plist-get fixture :host))
         (key-a (herdr-m4-s2-host--key "term-a"))
         (key-b (herdr-m4-s2-host--key "term-b"))
         (pane-a (herdr-m4-s2-host--pane "pane-a"))
         (pane-b (herdr-m4-s2-host--pane "pane-b"))
         (specs (list (herdr-m4-s2-host--spec
                       pane-a key-a :columns 80 :rows 24)
                      (herdr-m4-s2-host--spec
                       pane-b key-b :columns 100 :rows 30)))
         (engine-a nil)
         (engine-b nil))
    (unwind-protect
        (progn
          (herdr-m4-s2-host--activate host "tab-1" specs)
          (setq engine-a (herdr-terminal-host-terminal-engine host key-a)
                engine-b (herdr-terminal-host-terminal-engine host key-b))
          (should (equal (herdr-terminal-host-resize host pane-a 90 28)
                         '(90 . 28)))
          ;; The neighbour keeps its geometry.
          (should (equal (list (herdr-terminal-engine-columns engine-a)
                               (herdr-terminal-engine-rows engine-a))
                         '(90 28)))
          (should (equal (list (herdr-terminal-engine-columns engine-b)
                               (herdr-terminal-engine-rows engine-b))
                         '(100 30)))
          (should (equal (herdr-m4-s2-host--record fixture :resizes)
                         '(("term-a" 90 28))))
          ;; Repeating the same Pane geometry is deduped.
          (should (eq (herdr-terminal-host-resize host pane-a 90 28)
                      :unchanged))
          (should (equal (herdr-m4-s2-host--record fixture :resizes)
                         '(("term-a" 90 28))))
          (should (equal (herdr-terminal-host-resize host pane-b 110 32)
                         '(110 . 32)))
          (should (eq (herdr-terminal-host-resize host pane-b 110 32)
                      :unchanged))
          (should (equal (herdr-m4-s2-host--record fixture :resizes)
                         '(("term-a" 90 28) ("term-b" 110 32))))
          ;; Each entry records only its own applied size.
          (should (equal (plist-get (herdr-terminal-host-view host key-a)
                                    :applied-columns)
                         90))
          (should (equal (plist-get (herdr-terminal-host-view host key-b)
                                    :applied-columns)
                         110))
          (should (= 1 (plist-get (herdr-terminal-host-view host key-a)
                                  :resize-count)))
          (should (= 1 (plist-get (herdr-terminal-host-view host key-b)
                                  :resize-count))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-m4-s2-host--cleanup-buffers))))

(ert-deftest herdr-m4-s2-host-lost-and-restarted-affect-one-pane ()
  "Lost and restarted only reattach the affected Terminal, single-flight."
  (let* ((fixture (herdr-m4-s2-host--fixture))
         (host (plist-get fixture :host))
         (key-a (herdr-m4-s2-host--key "term-a"))
         (key-b (herdr-m4-s2-host--key "term-b"))
         (pane-a (herdr-m4-s2-host--pane "pane-a"))
         (pane-b (herdr-m4-s2-host--pane "pane-b"))
         (specs (list (herdr-m4-s2-host--spec pane-a key-a)
                      (herdr-m4-s2-host--spec pane-b key-b))))
    (unwind-protect
        (progn
          (herdr-m4-s2-host--activate host "tab-1" specs)
          (let ((bridge-a (herdr-terminal-host-terminal-bridge host key-a))
                (bridge-b (herdr-terminal-host-terminal-bridge host key-b)))
            (herdr-terminal-host-lost host key-a nil "channel lost")
            (should (eq (herdr-m4-s2-host--state host key-a) 'lost))
            (should (eq (herdr-terminal-bridge-state bridge-a) 'lost))
            (should (eq (herdr-m4-s2-host--state host key-b) 'attached))
            (should (eq (herdr-terminal-bridge-state bridge-b) 'attached))
            ;; Only the lost Pane is reattached.
            (herdr-terminal-host-reattach
             host key-a :pane-key pane-a :tab-key "tab-1")
            (should (eq (herdr-m4-s2-host--state host key-a) 'attached))
            (should (= 2 (plist-get (herdr-terminal-host-view host key-a)
                                    :attach-count)))
            (should (= 1 (plist-get (herdr-terminal-host-view host key-b)
                                    :attach-count)))
            ;; A stale epoch confirmation cannot double-attach the Pane.
            (let ((view (herdr-terminal-host-view host key-a)))
              (should (equal (herdr-terminal-host-attached
                              host key-a
                              (plist-get view :attach-epoch))
                             view))
              (should (= 2 (plist-get (herdr-terminal-host-view host key-a)
                                      :attach-count))))
            ;; Core restart hits only the named Terminal.
            (herdr-terminal-host-restarted
             host key-b nil "Core terminal restarted")
            (should (eq (herdr-m4-s2-host--state host key-a) 'attached))
            (should (eq (herdr-m4-s2-host--state host key-b) 'lost))
            (should (eq (herdr-terminal-bridge-state bridge-b) 'lost))
            (herdr-terminal-host-reattach
             host key-b :pane-key pane-b :tab-key "tab-1")
            (should (eq (herdr-m4-s2-host--state host key-b) 'attached))
            (should (= 2 (plist-get (herdr-terminal-host-view host key-b)
                                    :attach-count)))
            (should (= 2 (plist-get (herdr-terminal-host-view host key-a)
                                    :attach-count)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-m4-s2-host--cleanup-buffers))))

(ert-deftest herdr-m4-s2-host-ended-cleans-only-its-pane ()
  "Ending one Terminal removes only its Pane and spares other buffers."
  (let* ((fixture (herdr-m4-s2-host--fixture))
         (host (plist-get fixture :host))
         (key-a (herdr-m4-s2-host--key "term-a"))
         (key-b (herdr-m4-s2-host--key "term-b"))
         (user-buffer (generate-new-buffer " *herdr-m4-s2-user-buffer*"))
         (specs (list (herdr-m4-s2-host--spec
                       (herdr-m4-s2-host--pane "pane-a") key-a)
                      (herdr-m4-s2-host--spec
                       (herdr-m4-s2-host--pane "pane-b") key-b))))
    (unwind-protect
        (progn
          (herdr-m4-s2-host--activate host "tab-1" specs)
          (let ((bridge-a (herdr-terminal-host-terminal-bridge host key-a))
                (engine-a (herdr-terminal-host-terminal-engine host key-a))
                (buffer-a (herdr-terminal-host-terminal-buffer host key-a))
                (engine-b (herdr-terminal-host-terminal-engine host key-b))
                (buffer-b (herdr-terminal-host-terminal-buffer host key-b)))
            (should (eq (herdr-terminal-host-ended host key-a nil "done")
                        'ended))
            (should (= 1 (hash-table-count
                          (herdr-terminal-host-entries host))))
            (should (= 1 (hash-table-count
                          (herdr-terminal-host-attachment-table host))))
            (should (= 1 (hash-table-count
                          (herdr-terminal-host-buffers host))))
            (should (eq (herdr-terminal-bridge-state bridge-a) 'ended))
            (should (eq (herdr-terminal-engine-state engine-a) 'closed))
            (should-not (buffer-live-p buffer-a))
            (should (eq (herdr-m4-s2-host--state host key-b) 'attached))
            (should (eq (herdr-terminal-engine-state engine-b) 'alive))
            (should (buffer-live-p buffer-b))
            (should (buffer-live-p user-buffer))
            (should (equal (plist-get (herdr-terminal-host-view host key-b)
                                      :reason)
                           nil))
            ;; Ended is idempotent and keeps the neighbour intact.
            (should (eq (herdr-terminal-host-ended host key-a nil "again")
                        'ended))
            (should (= 1 (hash-table-count
                          (herdr-terminal-host-entries host))))
            (should (eq (herdr-m4-s2-host--state host key-b) 'attached))
            (should (= 1 (length (herdr-m4-s2-host--events fixture 'ended))))
            (should (equal (plist-get (car (herdr-m4-s2-host--events
                                            fixture 'ended))
                                      :reason)
                           "done"))))
      (when (buffer-live-p user-buffer)
        (kill-buffer user-buffer))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-m4-s2-host--cleanup-buffers))))

(ert-deftest herdr-m4-s2-host-stop-clears-every-pane-and-staging ()
  "Stopping the Host releases every Pane bridge, engine, buffer and staging."
  (let* ((fixture (herdr-m4-s2-host--fixture))
         (host (plist-get fixture :host))
         (keys (list (herdr-m4-s2-host--key "term-a")
                     (herdr-m4-s2-host--key "term-b")
                     (herdr-m4-s2-host--key "term-c")))
         (specs (cl-mapcar
                 (lambda (index key)
                   (herdr-m4-s2-host--spec
                    (herdr-m4-s2-host--pane
                     (format "pane-%d" index))
                    key))
                 '(1 2 3) keys)))
    (unwind-protect
        (progn
          (herdr-m4-s2-host--activate host "tab-1" specs)
          (let ((engines (mapcar (lambda (key)
                                   (herdr-terminal-host-terminal-engine
                                    host key))
                                 keys))
                (buffers (mapcar (lambda (key)
                                   (herdr-terminal-host-terminal-buffer
                                    host key))
                                 keys))
                (bridges (mapcar (lambda (key)
                                   (herdr-terminal-host-terminal-bridge
                                    host key))
                                 keys)))
            (let ((result (herdr-terminal-host-stop host)))
              (should (eq (plist-get result :status) 'stopped))
              (should (= 3 (plist-get result :terminals)))
              (should (= 3 (plist-get result :attachments))))
            (dolist (engine engines)
              (should (eq (herdr-terminal-engine-state engine) 'closed))
              (should-not (herdr-terminal-engine-staging-root engine)))
            (dolist (buffer buffers)
              (should-not (buffer-live-p buffer)))
            (dolist (bridge bridges)
              (should (eq (herdr-terminal-bridge-state bridge) 'ended)))
            (should (= 3 (length (herdr-m4-s2-host--record fixture :cleanups))))
            (should (equal (sort (copy-sequence
                                  (herdr-m4-s2-host--record fixture :cleanups))
                                 #'string<)
                           '("term-a" "term-b" "term-c")))
            (should (zerop (hash-table-count
                            (herdr-terminal-host-entries host))))
            (should (zerop (hash-table-count
                            (herdr-terminal-host-attachment-table host))))
            (should (zerop (hash-table-count
                            (herdr-terminal-host-buffers host))))
            (should (herdr-terminal-host-closed-p host))
            ;; Stopping again is idempotent and does not re-run cleanup.
            (let ((again (herdr-terminal-host-stop host)))
              (should (eq (plist-get again :status) 'closed))
              (should (= 3 (length (herdr-m4-s2-host--record fixture :cleanups))))
              (should (= 1 (plist-get (herdr-terminal-host-stats host)
                                      :cleanup-count))))))
      (herdr-m4-s2-host--cleanup-buffers))))

(ert-deftest herdr-m4-s2-host-tab-round-trips-do-not-grow-registries ()
  "Two Tab round trips reuse every Terminal bridge, engine and buffer."
  (let* ((fixture (herdr-m4-s2-host--fixture))
         (host (plist-get fixture :host))
         (key-a (herdr-m4-s2-host--key "term-a"))
         (key-b (herdr-m4-s2-host--key "term-b"))
         (pane-a (herdr-m4-s2-host--pane "pane-a"))
         (pane-b (herdr-m4-s2-host--pane "pane-b"))
         (specs (list (herdr-m4-s2-host--spec pane-a key-a)
                      (herdr-m4-s2-host--spec pane-b key-b)))
         (snapshot nil))
    (unwind-protect
        (progn
          (herdr-m4-s2-host--activate host "tab-1" specs)
          (setq snapshot
                (list :bridges (mapcar
                                (lambda (key)
                                  (herdr-terminal-host-terminal-bridge
                                   host key))
                                (list key-a key-b))
                      :engines (mapcar
                                (lambda (key)
                                  (herdr-terminal-host-terminal-engine
                                   host key))
                                (list key-a key-b))
                      :buffers (mapcar
                                (lambda (key)
                                  (herdr-terminal-host-terminal-buffer
                                   host key))
                                (list key-a key-b))))
          (dotimes (_ 2)
            (herdr-terminal-host-deactivate-tab host "tab-1")
            (should (zerop (hash-table-count
                            (herdr-terminal-host-attachment-table host))))
            (should (= 2 (hash-table-count
                          (herdr-terminal-host-entries host))))
            (should (= 2 (hash-table-count
                          (herdr-terminal-host-buffers host))))
            (herdr-m4-s2-host--activate host "tab-1" specs)
            (should (= 2 (hash-table-count
                          (herdr-terminal-host-attachment-table host))))
            (should (= 2 (hash-table-count
                          (herdr-terminal-host-entries host))))
            (should (= 2 (hash-table-count
                          (herdr-terminal-host-buffers host))))
            (should (equal (mapcar
                            (lambda (key)
                              (herdr-terminal-host-terminal-bridge
                               host key))
                            (list key-a key-b))
                           (plist-get snapshot :bridges)))
            (should (equal (mapcar
                            (lambda (key)
                              (herdr-terminal-host-terminal-engine
                               host key))
                            (list key-a key-b))
                           (plist-get snapshot :engines)))
            (should (equal (mapcar
                            (lambda (key)
                              (herdr-terminal-host-terminal-buffer
                               host key))
                            (list key-a key-b))
                           (plist-get snapshot :buffers))))
          ;; Two Tab round trips create each engine exactly once.
          (should (= 2 (length (herdr-m4-s2-host--operations
                                fixture :create))))
          (should (= 2 (hash-table-count
                        (herdr-terminal-host-entries host)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-m4-s2-host--cleanup-buffers))))

(provide 'herdr-m4-s2-multi-pane-tests)

;;; herdr-m4-s2-multi-pane-tests.el ends here
