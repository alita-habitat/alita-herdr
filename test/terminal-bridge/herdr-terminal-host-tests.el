;;; herdr-terminal-host-tests.el --- Terminal Host registry tests -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests exercise the Layout-neutral Terminal Host with a real
;; Bridge/Engine and an injected fake engine adapter.  No Ghostel module,
;; real Core or Emacs Window placement is required.  The fake adapter owns a
;; real Emacs buffer so buffer identity and cleanup can be observed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-terminal-engine)
(require 'herdr-terminal-bridge)
(require 'herdr-terminal-host)

(defun herdr-test-host--key (address &optional core-id)
  "Return a stable Session Terminal key for ADDRESS and CORE-ID."
  (list :core-id (or core-id "core-test")
        :address address))

(defun herdr-test-host--pane (pane-id &optional tab-id)
  "Return a Layout Pane key for PANE-ID and TAB-ID."
  (list :machine-id "core-test"
        :space-id "space-test"
        :tab-id (or tab-id "tab-1")
        :pane-id pane-id))

(defun herdr-test-host--spec (pane-key terminal-key &rest arguments)
  "Return a Pane request for PANE-KEY and TERMINAL-KEY with ARGUMENTS."
  (append (list :pane-key pane-key :terminal-key terminal-key)
          arguments))

(defun herdr-test-host--adapter (operations &optional close-buffer)
  "Return a fake engine adapter recording into OPERATIONS.
When CLOSE-BUFFER is non-nil, close kills the adapter-owned terminal buffer."
  (list
   :create
   (lambda (engine)
     (let ((buffer (generate-new-buffer " *herdr-host-terminal*")))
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

(defun herdr-test-host--cleanup-buffers ()
  "Kill buffers left by an aborted terminal-host test."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p " *herdr-host-terminal"
                           (buffer-name buffer))
      (kill-buffer buffer))))

(defun herdr-test-host--fixture (&rest options)
  "Create an isolated Terminal Host fixture.
OPTIONS may supply `:operations', `:sent', `:resizes', `:credits',
`:cleanups', `:events', `:close-buffer', `:confirm', `:create-engine',
`:event-port' and `:bridge-lifecycle-port'.  The returned plist exposes
the host and every mutable recording container."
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
         (event-port
          (or (plist-get options :event-port)
              (lambda (_host event)
                (push event (car events)))))
         (host
          (herdr-terminal-host-create
           :id 'terminal-host-test
           :session-id 'session-test
           :engine-adapter
           (herdr-test-host--adapter operations close-buffer)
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
           :event-port event-port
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

(defun herdr-test-host--events-of-kind (fixture kind)
  "Return recorded events from FIXTURE of KIND."
  (cl-remove-if-not
   (lambda (event) (eq (plist-get event :kind) kind))
   (car (plist-get fixture :events))))

(defun herdr-test-host--operations-of-kind (fixture kind)
  "Return fake-engine operations from FIXTURE of KIND."
  (cl-remove-if-not
   (lambda (operation) (eq (car operation) kind))
   (car (plist-get fixture :operations))))

(defun herdr-test-host--activate (host terminal-key pane-key &rest arguments)
  "Activate TAB-1 with TERMINAL-KEY attached to PANE-KEY.
ARGUMENTS are forwarded to the Pane request plist."
  (herdr-terminal-host-activate-tab
   host "tab-1"
   (list (apply #'herdr-test-host--spec
                pane-key terminal-key arguments))
   (plist-get arguments :generation)))

(defun herdr-test-host--state (host terminal-key)
  "Return HOST's attachment state for TERMINAL-KEY."
  (herdr-terminal-host-terminal-state host terminal-key))

(defun herdr-test-host--visible-buffers ()
  "Return live fake terminal buffers."
  (cl-remove-if-not
   (lambda (buffer)
     (and (buffer-live-p buffer)
          (string-prefix-p " *herdr-host-terminal"
                           (buffer-name buffer))))
   (buffer-list)))

;;; Creation, reuse and buffer identity

(ert-deftest herdr-test-terminal-host-create-reuses-view-identity ()
  "Registering a Terminal twice reuses bridge, engine and buffer."
  (let* ((fixture (herdr-test-host--fixture))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-1"))
         (first-view
          (herdr-terminal-host-register-view
           host key
           :terminal-id "term-1"
           :connection-generation 1
           :columns 80
           :rows 24)))
    (unwind-protect
        (progn
          (should (eq (plist-get first-view :state) 'inactive))
          (should (plist-get first-view :owned))
          (should (herdr-terminal-bridge-p
                   (plist-get first-view :bridge)))
          (should (herdr-terminal-engine-p
                   (plist-get first-view :engine)))
          (should (buffer-live-p (plist-get first-view :buffer)))
          (should (equal (plist-get first-view :terminal-key) key))
          (should (equal (herdr-terminal-host-resolve host key)
                         first-view))
          (let ((second-view
                 (herdr-terminal-host-register-view
                  host key
                  :terminal-id "term-1"
                  :connection-generation 1
                  :columns 100
                  :rows 30)))
            (should (eq (plist-get first-view :bridge)
                        (plist-get second-view :bridge)))
            (should (eq (plist-get first-view :engine)
                        (plist-get second-view :engine)))
            (should (eq (plist-get first-view :buffer)
                        (plist-get second-view :buffer)))
            (should (= 100 (plist-get second-view :columns)))
            (should (= 30 (plist-get second-view :rows))))
          (let ((stats (herdr-terminal-host-stats host)))
            (should (= 1 (plist-get stats :entries)))
            (should (= 1 (plist-get stats :buffers)))
            (should (= 0 (plist-get stats :attachments))))
          (should (= 1
                     (length
                      (herdr-test-host--operations-of-kind
                       fixture :create)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-register-validates-key-and-factory ()
  "Invalid keys and failing factories leave no registered state."
  (let* ((fixture (herdr-test-host--fixture))
         (host (plist-get fixture :host)))
    (unwind-protect
        (progn
          (should-error
           (herdr-terminal-host-register-view
            host 'not-a-stable-key :session-id 'session-test)
           :type 'herdr-terminal-host-error)
          (let ((failing
                 (herdr-test-host--fixture
                  :create-engine
                  (lambda (_host _spec)
                    (signal 'herdr-terminal-host-error
                            '("factory failed"))))))
            (unwind-protect
                (progn
                  (should-error
                   (herdr-terminal-host-register-view
                    (plist-get failing :host)
                    (herdr-test-host--key "term-factory")
                    :session-id 'session-test)
                   :type 'herdr-terminal-host-error)
                  (should-not
                   (herdr-terminal-host-view
                    (plist-get failing :host)
                    (herdr-test-host--key "term-factory")))
                  (should
                   (equal
                    (herdr-terminal-host-stats
                     (plist-get failing :host))
                    '(:entries 0
                      :attachments 0
                      :buffers 0
                      :active-tab-key nil
                      :generation 0
                      :attach-count 0
                      :detach-count 0
                      :ended-count 0
                      :resize-count 0
                      :cleanup-count 0
                      :event-count 0
                      :closed nil))))
              (ignore-errors
                (herdr-terminal-host-stop (plist-get failing :host)))))
          (should (= 0
                     (plist-get (herdr-terminal-host-stats host)
                                :entries))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-buffer-identity-is-validated ()
  "A changed engine buffer is rejected; a dead buffer becomes lost."
  (let* ((fixture (herdr-test-host--fixture
                   :close-buffer nil
                   :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-buffer"))
         (pane (herdr-test-host--pane "pane-buffer"))
         (view
          (herdr-terminal-host-register-view
           host key :connection-generation 1 :columns 80 :rows 24))
         (engine (plist-get view :engine))
         (buffer (plist-get view :buffer))
         (foreign (generate-new-buffer " *herdr-host-foreign*")))
    (unwind-protect
        (progn
          (setf (herdr-terminal-engine-owned-buffer engine) foreign)
          (should-error
           (herdr-terminal-host-activate-tab
            host "tab-1"
            (list (herdr-test-host--spec pane key)))
           :type 'herdr-terminal-host-buffer-error)
          (should (eq (herdr-test-host--state host key) 'inactive))
          (should-not (herdr-terminal-host-attachments host))
          (setf (herdr-terminal-engine-owned-buffer engine) buffer)
          (herdr-terminal-host-activate-tab
           host "tab-1"
           (list (herdr-test-host--spec pane key)))
          (should (eq (herdr-test-host--state host key) 'attached))
          (should (eq buffer
                      (herdr-terminal-host-terminal-buffer host key)))
          (let ((epoch
                 (plist-get (herdr-terminal-host-view host key)
                            :attach-epoch)))
            (herdr-terminal-host-detach-terminal host key epoch))
          (should (eq (herdr-test-host--state host key) 'detached))
          (kill-buffer buffer)
          (herdr-terminal-host-activate-tab
           host "tab-1"
           (list (herdr-test-host--spec pane key)))
          (let ((lost (herdr-terminal-host-view host key)))
            (should (eq (plist-get lost :state) 'lost))
            (should (eq (plist-get lost :reason) 'buffer-missing))
            (should (plist-get lost :visible))
            (should (= 1 (plist-get lost :attach-count))))
          (should (eq (herdr-terminal-host-ended host key) 'ended))
          (should-not (herdr-terminal-host-view host key))
          (should (buffer-live-p foreign)))
      (when (buffer-live-p foreign) (kill-buffer foreign))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

;;; Attach, detach and reattach

(ert-deftest herdr-test-terminal-host-attach-and-duplicate-activation ()
  "One activation attaches once; a duplicate request is idempotent."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-attach"))
         (pane (herdr-test-host--pane "pane-attach")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view
           host key :connection-generation 1 :columns 80 :rows 24)
          (let* ((result
                  (herdr-terminal-host-activate-tab
                   host "tab-1"
                   (list (herdr-test-host--spec pane key))))
                 (view (herdr-terminal-host-view host key)))
            (should (eq (plist-get result :status) 'active))
            (should (eq (plist-get view :state) 'attached))
            (should (plist-get view :visible))
            (should (equal pane (plist-get view :pane-key)))
            (should (= 1 (plist-get view :attach-count)))
            (should (= 1 (length
                          (herdr-terminal-host-attachments host))))
            (let ((again
                   (herdr-terminal-host-activate-tab
                    host "tab-1"
                    (list (herdr-test-host--spec pane key)))))
              (should (eq (plist-get again :status) 'active))
              (should (= 1 (length
                            (herdr-terminal-host-attachments host))))
              (should (= 1
                         (plist-get
                          (herdr-terminal-host-view host key)
                          :attach-count))))
            (should (= 2 (length
                          (herdr-test-host--events-of-kind
                           fixture 'attach))))
            (should (= 1
                       (length (herdr-test-host--operations-of-kind
                                fixture :create))))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-detach-retains-engine-and-reattaches ()
  "Detach removes the Pane mapping but keeps buffer identity for reattach."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-detach"))
         (pane (herdr-test-host--pane "pane-detach")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (let* ((attached (herdr-terminal-host-view host key))
                 (buffer (plist-get attached :buffer))
                 (engine (plist-get attached :engine))
                 (epoch (plist-get attached :attach-epoch)))
            (herdr-terminal-host-detach-terminal host key epoch)
            (let ((detached (herdr-terminal-host-view host key)))
              (should (eq (plist-get detached :state) 'detached))
              (should-not (plist-get detached :visible))
              (should-not (herdr-terminal-host-attachment host pane))
              (should (eq buffer (plist-get detached :buffer)))
              (should (eq 'alive
                          (herdr-terminal-engine-state engine)))
              (should (= 1 (plist-get detached :attach-count))))
            (herdr-terminal-host-activate-tab
             host "tab-1" (list (herdr-test-host--spec pane key)))
            (let ((reattached (herdr-terminal-host-view host key)))
              (should (eq (plist-get reattached :state) 'attached))
              (should (eq buffer (plist-get reattached :buffer)))
              (should (herdr-terminal-host-attachment host pane))
              (should (= 2 (plist-get reattached :attach-count)))
              (should (> (plist-get reattached :attach-epoch) epoch))))
          (let ((stats (herdr-terminal-host-stats host)))
            (should (= 1 (plist-get stats :entries)))
            (should (= 1 (plist-get stats :buffers)))
            (should (= 1 (plist-get stats :attachments)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-reattach-api-is-idempotent ()
  "The explicit reattach API reuses the retained view without growth."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-reattach"))
         (pane (herdr-test-host--pane "pane-reattach"))
         (buffer nil))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (setq buffer
                (herdr-terminal-host-terminal-buffer host key))
          (let ((epoch
                 (plist-get (herdr-terminal-host-view host key)
                            :attach-epoch)))
            (herdr-terminal-host-detach-terminal host key epoch))
          (let ((reattached
                 (herdr-terminal-host-reattach
                  host key :pane-key pane :tab-key "tab-1")))
            (should (eq (plist-get reattached :state) 'attached))
            (should (eq buffer (plist-get reattached :buffer)))
            (should (= 2 (plist-get reattached :attach-count))))
          (let ((again
                 (herdr-terminal-host-reattach
                  host key :pane-key pane :tab-key "tab-1")))
            (should (eq (plist-get again :state) 'attached))
            (should (= 2 (plist-get again :attach-count))))
          (should (= 1 (length (herdr-test-host--visible-buffers))))
          (should (= 2
                     (plist-get (herdr-terminal-host-stats host)
                                :attach-count))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-tab-switch-retains-buffers ()
  "Switching Tabs detaches the old Pane and reattaches the stable buffer."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (terminal-a (herdr-test-host--key "term-a"))
         (terminal-b (herdr-test-host--key "term-b"))
         (pane-a (herdr-test-host--pane "pane-a" "tab-1"))
         (pane-b (herdr-test-host--pane "pane-b" "tab-2"))
         (buffer-a nil))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view
           host terminal-a :columns 80 :rows 24)
          (herdr-terminal-host-register-view
           host terminal-b :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1"
           (list (herdr-test-host--spec pane-a terminal-a)))
          (setq buffer-a
                (herdr-terminal-host-terminal-buffer host terminal-a))
          (herdr-terminal-host-advance-generation host)
          (herdr-terminal-host-activate-tab
           host "tab-2"
           (list (herdr-test-host--spec pane-b terminal-b))
           1)
          (should (eq (herdr-test-host--state host terminal-a)
                      'detached))
          (should (eq (herdr-test-host--state host terminal-b)
                      'attached))
          (should (buffer-live-p buffer-a))
          (herdr-terminal-host-advance-generation host)
          (herdr-terminal-host-activate-tab
           host "tab-1"
           (list (herdr-test-host--spec pane-a terminal-a))
           2)
          (should (eq (herdr-test-host--state host terminal-b)
                      'detached))
          (should (eq (herdr-test-host--state host terminal-a)
                      'attached))
          (should (eq buffer-a
                      (herdr-terminal-host-terminal-buffer
                       host terminal-a)))
          (should (= 2
                     (plist-get
                      (herdr-terminal-host-view host terminal-a)
                      :attach-count)))
          (should (= 1
                     (length
                      (herdr-terminal-host-attachments host "tab-1")))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

;;; Stale generations and connection changes

(ert-deftest herdr-test-terminal-host-stale-transaction-generation ()
  "Old activation and confirmation generations are discarded."
  (let* ((fixture (herdr-test-host--fixture))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-stale"))
         (pane (herdr-test-host--pane "pane-stale")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (let ((old-epoch
                 (plist-get (herdr-terminal-host-view host key)
                            :attach-epoch)))
            (should (= 1
                       (plist-get (herdr-terminal-host-view host key)
                                  :attach-count)))
            (herdr-terminal-host-advance-generation host)
            (should
             (eq (herdr-terminal-host-attached host key old-epoch 0)
                 :stale))
            (should
             (eq (herdr-test-host--state host key) 'attaching))
            (let ((stale
                   (herdr-terminal-host-activate-tab
                    host "tab-1"
                    (list (herdr-test-host--spec pane key))
                    0)))
              (should (eq (plist-get stale :status) 'stale))
              (should (= 1
                         (plist-get
                          (herdr-terminal-host-view host key)
                          :attach-count))))
            (let ((fresh
                   (herdr-terminal-host-activate-tab
                    host "tab-1"
                    (list (herdr-test-host--spec pane key))
                    1)))
              (should (eq (plist-get fresh :status) 'active)))
            (let* ((view (herdr-terminal-host-view host key))
                   (new-epoch (plist-get view :attach-epoch)))
              (should (eq (plist-get view :state) 'attaching))
              (should (= 2 (plist-get view :attach-count)))
              (should (> new-epoch old-epoch))
              (should
               (eq (herdr-terminal-host-attached
                    host key old-epoch 1)
                   :stale))
              (let ((confirmed
                     (herdr-terminal-host-attached
                      host key new-epoch 1)))
                (should (eq (plist-get confirmed :state) 'attached))))
            (should (eq (herdr-test-host--state host key) 'attached)))
          (should (= 1
                     (length (herdr-test-host--visible-buffers)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-connection-generation-change ()
  "A newer connection invalidates the channel; stale generations are ignored."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-connection"))
         (pane (herdr-test-host--pane "pane-connection")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view
           host key :connection-generation 2 :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (let* ((attached (herdr-terminal-host-view host key))
                 (buffer (plist-get attached :buffer)))
            (let ((stale
                   (herdr-terminal-host-register-view
                    host key :connection-generation 1)))
              (should (eq (plist-get stale :state) 'attached)))
            (let ((changed
                   (herdr-terminal-host-register-view
                    host key :connection-generation 3)))
              (should (eq (plist-get changed :state) 'lost))
              (should (plist-get changed :visible))
              (should (eq buffer (plist-get changed :buffer)))
              (should (eq 'lost
                          (herdr-terminal-bridge-state
                           (plist-get changed :bridge))))
              (should (= 3
                         (herdr-terminal-bridge-connection-generation
                          (plist-get changed :bridge)))))
            (let ((stale-request
                   (herdr-terminal-host-activate-tab
                    host "tab-1"
                    (list (herdr-test-host--spec
                           pane key
                           :connection-generation 2)))))
              (should (member key
                              (plist-get stale-request :skipped)))
              (should (eq (herdr-test-host--state host key) 'lost))
              (should (= 1
                         (plist-get
                          (herdr-terminal-host-view host key)
                          :attach-count))))
            (herdr-terminal-host-activate-tab
             host "tab-1"
             (list (herdr-test-host--spec
                    pane key :connection-generation 3)))
            (let ((reattached (herdr-terminal-host-view host key)))
              (should (eq (plist-get reattached :state) 'attached))
              (should (eq buffer (plist-get reattached :buffer)))
              (should (= 2 (plist-get reattached :attach-count))))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

;;; Lost and ended

(ert-deftest herdr-test-terminal-host-lost-retains-view-and-reattaches ()
  "Lost keeps the Pane/buffer; duplicate and stale observations are safe."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-lost"))
         (pane (herdr-test-host--pane "pane-lost")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (let* ((attached (herdr-terminal-host-view host key))
                 (buffer (plist-get attached :buffer))
                 (engine (plist-get attached :engine))
                 (old-epoch (plist-get attached :attach-epoch)))
            (let ((lost
                   (herdr-terminal-host-lost
                    host key old-epoch 'signaled)))
              (should (eq (plist-get lost :state) 'lost))
              (should (plist-get lost :visible))
              (should (eq buffer (plist-get lost :buffer)))
              (should (eq 'alive
                          (herdr-terminal-engine-state engine)))
              (should (= 1 (plist-get lost :attach-count))))
            (let ((events (length
                           (herdr-test-host--events-of-kind
                            fixture 'lost))))
              (herdr-terminal-host-lost host key old-epoch 'signaled)
              (should (= events
                         (length
                          (herdr-test-host--events-of-kind
                           fixture 'lost)))))
            (herdr-terminal-host-activate-tab
             host "tab-1" (list (herdr-test-host--spec pane key)))
            (let ((reattached (herdr-terminal-host-view host key)))
              (should (eq (plist-get reattached :state) 'attached))
              (should (eq buffer (plist-get reattached :buffer)))
              (should (= 2 (plist-get reattached :attach-count))))
            (should
             (eq (herdr-terminal-host-lost
                  host key old-epoch 'late-observation)
                 :stale))
            (should (eq (herdr-test-host--state host key) 'attached)))
          (should (= 1
                     (length (herdr-test-host--visible-buffers)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-attach-failure-marks-lost ()
  "A failed attach retains the Pane and supports a retry."
  (let* ((fixture (herdr-test-host--fixture))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-failed-attach"))
         (pane (herdr-test-host--pane "pane-failed-attach")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (let* ((view (herdr-terminal-host-view host key))
                 (epoch (plist-get view :attach-epoch)))
            (should (eq (plist-get view :state) 'attaching))
            (let ((failed
                   (herdr-terminal-host-attach-failed
                    host key epoch 'timeout)))
              (should (eq (plist-get failed :state) 'lost))
              (should (eq (plist-get failed :reason) 'timeout))
              (should (plist-get failed :visible)))
            (should
             (eq (herdr-terminal-host-attach-failed
                  host key epoch 'timeout)
                 :stale))
            (herdr-terminal-host-activate-tab
             host "tab-1" (list (herdr-test-host--spec pane key)))
            (let* ((reattaching
                    (herdr-terminal-host-view host key))
                   (reattach-epoch
                    (plist-get reattaching :attach-epoch)))
              (should (eq (plist-get reattaching :state) 'attaching))
              (let ((attached
                     (herdr-terminal-host-attached
                      host key reattach-epoch)))
                (should (eq (plist-get attached :state) 'attached))
                (should (= 2 (plist-get attached :attach-count)))))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-ended-is-isolated-and-idempotent ()
  "Ending one Terminal removes only its attachment and is idempotent."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (terminal-a (herdr-test-host--key "term-end-a"))
         (terminal-b (herdr-test-host--key "term-end-b"))
         (pane-a (herdr-test-host--pane "pane-end-a"))
         (pane-b (herdr-test-host--pane "pane-end-b")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view
           host terminal-a :columns 80 :rows 24)
          (herdr-terminal-host-register-view
           host terminal-b :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1"
           (list (herdr-test-host--spec pane-a terminal-a)
                 (herdr-test-host--spec pane-b terminal-b)))
          (let* ((view-a (herdr-terminal-host-view host terminal-a))
                 (view-b (herdr-terminal-host-view host terminal-b))
                 (engine-a (plist-get view-a :engine))
                 (buffer-a (plist-get view-a :buffer))
                 (buffer-b (plist-get view-b :buffer))
                 (epoch (plist-get view-a :attach-epoch)))
            (should (= 2 (length
                          (herdr-terminal-host-attachments host))))
            (should
             (eq (herdr-terminal-host-ended
                  host terminal-a (1+ epoch) 'finished)
                 :stale))
            (should (eq (herdr-test-host--state host terminal-a)
                        'attached))
            (should (eq (herdr-terminal-host-ended
                         host terminal-a epoch 'finished)
                        'ended))
            (should-not (herdr-terminal-host-view host terminal-a))
            (should-not (herdr-terminal-host-attachment host pane-a))
            (should (eq (herdr-terminal-engine-state engine-a) 'closed))
            (should-not (buffer-live-p buffer-a))
            (should (eq (herdr-test-host--state host terminal-b)
                        'attached))
            (should (buffer-live-p buffer-b))
            (should (herdr-terminal-host-attachment host pane-b))
            (should (= 1 (length
                          (herdr-terminal-host-attachments host))))
            (should (eq (herdr-terminal-host-ended
                         host terminal-a nil 'finished)
                        'ended))
            (should (= 1
                       (plist-get (herdr-terminal-host-stats host)
                                  :ended-count)))
            (should (= 1
                       (length
                        (herdr-test-host--events-of-kind
                         fixture 'ended)))))
          (should (= 1 (length
                        (herdr-test-host--visible-buffers)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

;;; Resize

(ert-deftest herdr-test-terminal-host-resize-deduplicates ()
  "Only changed positive dimensions reach the Bridge."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-resize"))
         (pane (herdr-test-host--pane "pane-resize")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view
           host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (should (eq (herdr-terminal-host-resize
                       host pane 80 24)
                      :unchanged))
          (should-not (car (plist-get fixture :resizes)))
          (should (equal (herdr-terminal-host-resize
                          host pane 100 30)
                         '(100 . 30)))
          (should (equal (reverse (car (plist-get fixture :resizes)))
                         '((100 . 30))))
          (should (eq (herdr-terminal-host-resize
                       host pane 100 30)
                      :unchanged))
          (herdr-terminal-host-activate-tab
           host "tab-1"
           (list (herdr-test-host--spec
                  pane key :columns 120 :rows 40)))
          (should (equal (reverse (car (plist-get fixture :resizes)))
                         '((100 . 30) (120 . 40))))
          (should-error (herdr-terminal-host-resize host pane 0 30)
                        :type 'herdr-terminal-host-error)
          (should-error (herdr-terminal-host-resize host pane 80 -1)
                        :type 'herdr-terminal-host-error)
          (should (equal (plist-get (herdr-terminal-host-view host key)
                                    :applied-columns)
                         120))
          (herdr-terminal-host-advance-generation host)
          (should (eq (herdr-terminal-host-resize host pane 130 50 0)
                      :stale))
          (should (equal (plist-get (herdr-terminal-host-view host key)
                                    :applied-columns)
                         120))
          (should-not (herdr-terminal-host-resize
                       host (herdr-test-host--pane "pane-unknown")
                       90 20)))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-resize-defers-until-attached ()
  "A resize while attaching is applied once after confirmation."
  (let* ((fixture (herdr-test-host--fixture))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-deferred"))
         (pane (herdr-test-host--pane "pane-deferred")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view
           host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (let ((view (herdr-terminal-host-view host key)))
            (should (eq (plist-get view :state) 'attaching))
            (should (eq (herdr-terminal-host-resize host pane 90 25)
                        :deferred))
            (should-not (car (plist-get fixture :resizes)))
            (let ((confirmed
                   (herdr-terminal-host-attached
                    host key (plist-get view :attach-epoch))))
              (should (eq (plist-get confirmed :state) 'attached))))
          (should (equal (reverse (car (plist-get fixture :resizes)))
                         '((90 . 25))))
          (should (eq (herdr-terminal-host-resize host pane 90 25)
                      :unchanged))
          (should (equal (reverse (car (plist-get fixture :resizes)))
                         '((90 . 25)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

;;; Input source

(ert-deftest herdr-test-terminal-host-preserves-input-source ()
  "User and automatic bytes keep their source through the Bridge."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-source"))
         (pane (herdr-test-host--pane "pane-source")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (herdr-terminal-host-send-user host key "same-bytes")
          (herdr-terminal-host-send-automatic host key "same-bytes")
          (herdr-terminal-host-send host key "dynamic-user")
          (herdr-terminal-host-call-automatic
           host
           (lambda ()
             (herdr-terminal-host-send host key "dynamic-automatic")))
          (should
           (equal
            (reverse (car (plist-get fixture :sent)))
            '((user . "same-bytes")
              (automatic . "same-bytes")
              (user . "dynamic-user")
              (automatic . "dynamic-automatic"))))
          (should
           (equal
            (reverse
             (cl-remove-if-not
              (lambda (operation) (eq (car operation) :send))
              (car (plist-get fixture :operations))))
            '((:send "same-bytes" user)
              (:send "same-bytes" automatic)
              (:send "dynamic-user" user)
              (:send "dynamic-automatic" automatic))))
          (herdr-terminal-engine-send-automatic
           (plist-get (herdr-terminal-host-view host key) :engine)
           "engine-automatic")
          (should (equal (car (car (plist-get fixture :sent)))
                         '(automatic . "engine-automatic")))
          (should-error
           (herdr-terminal-host-send host key "bad" 'guessed)
           :type 'herdr-terminal-host-error)
          (let ((epoch
                 (plist-get (herdr-terminal-host-view host key)
                            :attach-epoch)))
            (herdr-terminal-host-detach-terminal host key epoch))
          (should-error
           (herdr-terminal-host-send-user host key "detached")
           :type 'herdr-terminal-host-state-error))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

;;; Cleanup and no growth

(ert-deftest herdr-test-terminal-host-stop-cleans-only-host-state ()
  "Stop cleans host attachments, keeps user buffers and is idempotent."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (terminal-a (herdr-test-host--key "term-stop-a"))
         (terminal-b (herdr-test-host--key "term-stop-b"))
         (pane-a (herdr-test-host--pane "pane-stop-a"))
         (pane-b (herdr-test-host--pane "pane-stop-b"))
         (user-buffer (generate-new-buffer " *herdr-host-user*"))
         (foreign-buffer (generate-new-buffer " *herdr-host-foreign*"))
         (windows-before (length (window-list nil 'no-minibuffer)))
         buffer-a buffer-b)
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view
           host terminal-a :columns 80 :rows 24)
          (herdr-terminal-host-register-view
           host terminal-b :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1"
           (list (herdr-test-host--spec pane-a terminal-a)
                 (herdr-test-host--spec pane-b terminal-b)))
          (setq buffer-a
                (herdr-terminal-host-terminal-buffer host terminal-a)
                buffer-b
                (herdr-terminal-host-terminal-buffer host terminal-b))
          (let ((stopped (herdr-terminal-host-stop host)))
            (should (eq (plist-get stopped :status) 'stopped))
            (should (= 2 (plist-get stopped :terminals)))
            (should (= 2 (plist-get stopped :attachments))))
          (let ((stats (herdr-terminal-host-stats host)))
            (should (= 0 (plist-get stats :entries)))
            (should (= 0 (plist-get stats :attachments)))
            (should (= 0 (plist-get stats :buffers)))
            (should (plist-get stats :closed)))
          (should-not (buffer-live-p buffer-a))
          (should-not (buffer-live-p buffer-b))
          (should (buffer-live-p user-buffer))
          (should (buffer-live-p foreign-buffer))
          (should (= windows-before
                     (length (window-list nil 'no-minibuffer))))
          (should (= 2 (length (car (plist-get fixture :cleanups)))))
          (should (= 2
                     (length
                      (herdr-test-host--operations-of-kind
                       fixture :close))))
          (let ((cleanup-events
                 (length (herdr-test-host--events-of-kind
                          fixture 'cleanup)))
                (cleanup-count
                 (plist-get (herdr-terminal-host-stats host)
                            :cleanup-count)))
            (let ((closed (herdr-terminal-host-stop host)))
              (should (eq (plist-get closed :status) 'closed))
              (should (= 0 (plist-get closed :terminals))))
            (should (= cleanup-events
                       (length
                        (herdr-test-host--events-of-kind
                         fixture 'cleanup))))
            (should (= cleanup-count
                       (plist-get (herdr-terminal-host-stats host)
                                  :cleanup-count)))))
      (when (buffer-live-p user-buffer) (kill-buffer user-buffer))
      (when (buffer-live-p foreign-buffer) (kill-buffer foreign-buffer))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-no-growth-over-repeated-cycles ()
  "Repeated attach/detach cycles reuse one entry, engine and buffer."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-cycles"))
         (pane (herdr-test-host--pane "pane-cycles"))
         (windows-before (length (window-list nil 'no-minibuffer))))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view host key :columns 80 :rows 24)
          (dotimes (_ 50)
            (herdr-terminal-host-activate-tab
             host "tab-1" (list (herdr-test-host--spec pane key)))
            (herdr-terminal-host-deactivate-tab host "tab-1"))
          (let ((stats (herdr-terminal-host-stats host)))
            (should (= 1 (plist-get stats :entries)))
            (should (= 0 (plist-get stats :attachments)))
            (should (= 1 (plist-get stats :buffers)))
            (should (= 50 (plist-get stats :attach-count)))
            (should (= 50 (plist-get stats :detach-count))))
          (should (= 1
                     (length (herdr-test-host--visible-buffers))))
          (should (= 1
                     (length
                      (herdr-test-host--operations-of-kind
                       fixture :create))))
          (should (= windows-before
                     (length (window-list nil 'no-minibuffer)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-empty-tab-detaches-visible-panes ()
  "Activating a Tab with no Panes detaches every visible attachment."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-empty"))
         (pane (herdr-test-host--pane "pane-empty")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (let ((result
                 (herdr-terminal-host-activate-tab host "tab-2" nil)))
            (should (eq (plist-get result :status) 'active))
            (should-not (plist-get result :attachments))
            (should (equal (herdr-terminal-host-active-tab-key host)
                           "tab-2")))
          (should (eq (herdr-test-host--state host key) 'detached))
          (should (buffer-live-p
                   (herdr-terminal-host-terminal-buffer host key)))
          (should-not (herdr-terminal-host-attachments host)))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-rejects-duplicate-pane-keys ()
  "Malformed Pane requests are rejected before any state mutation."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (terminal-a (herdr-test-host--key "term-dup-a"))
         (terminal-b (herdr-test-host--key "term-dup-b"))
         (pane (herdr-test-host--pane "pane-duplicate")))
    (unwind-protect
        (progn
          (should-error
           (herdr-terminal-host-activate-tab
            host "tab-1"
            (list (herdr-test-host--spec pane terminal-a)
                  (herdr-test-host--spec pane terminal-b)))
           :type 'herdr-terminal-host-error)
          (should-not (herdr-terminal-host-attachments host))
          (should (= 0
                     (plist-get (herdr-terminal-host-stats host)
                                :entries)))
          (let ((result
                 (herdr-terminal-host-activate-tab
                  host "tab-1"
                  (list (herdr-test-host--spec pane terminal-a)
                        (herdr-test-host--spec
                         (herdr-test-host--pane "pane-second")
                         terminal-a)))))
            (should (eq (plist-get result :status) 'active))
            (should (= 1
                       (length
                        (herdr-terminal-host-attachments host))))
            (should (= 1
                       (plist-get
                        (herdr-terminal-host-view host terminal-a)
                        :attach-count))))
          (should (= 1
                     (length
                      (herdr-test-host--operations-of-kind
                       fixture :create)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-event-port-errors-are-contained ()
  "A failing event sink cannot corrupt attach or cleanup state."
  (let* ((fixture
          (herdr-test-host--fixture
           :confirm t
           :event-port
           (lambda (_host _event)
             (signal 'herdr-terminal-host-error
                     '("event sink failed")))))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-event-sink"))
         (pane (herdr-test-host--pane "pane-event-sink")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (should (eq (herdr-test-host--state host key) 'attached))
          (should (herdr-terminal-host-last-error host))
          (should (eq (plist-get (herdr-terminal-host-stop host)
                                 :status)
                      'stopped))
          (should (= 0
                     (plist-get (herdr-terminal-host-stats host)
                                :entries))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-forwards-bridge-lifecycle ()
  "Every Bridge transition reaches the injected lifecycle port."
  (let* ((seen (list nil))
         (fixture
          (herdr-test-host--fixture
           :confirm t
           :bridge-lifecycle-port
           (lambda (_host terminal-key _bridge descriptor)
             (push (cons terminal-key descriptor) (car seen)))))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-lifecycle"))
         (pane (herdr-test-host--pane "pane-lifecycle")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (let* ((entries (car seen))
                 (operations
                  (mapcar (lambda (entry)
                            (plist-get
                             (plist-get (cdr entry) :payload)
                             :operation))
                          entries)))
            (should (member 'attach operations))
            (should (member 'attached operations))
            (should
             (equal (plist-get
                     (plist-get (cdr (car entries)) :context)
                     :terminal-id)
                    (plist-get key :address)))
            (should (eq (plist-get (cdr (car entries)) :type)
                        'bridge/lifecycle)))
          (herdr-terminal-host-detach-terminal host key)
          (should
           (equal (plist-get
                   (plist-get (cdr (car (car seen))) :payload)
                   :operation)
                  'detach)))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-attaches-buffer-less-engine ()
  "A headless Engine view still attaches and feeds through the Host."
  (let* ((operations (list nil))
         (fixture
          (herdr-test-host--fixture
           :confirm t
           :operations operations
           :create-engine
           (lambda (_host spec)
             (herdr-terminal-engine-create
              :id (plist-get spec :terminal-id)
              :columns (plist-get spec :columns)
              :rows (plist-get spec :rows)
              :adapter
              (list
               :create (lambda (_engine) '(:buffer nil))
               :feed
               (lambda (_engine _backend bytes _source)
                 (push (list :feed bytes) (car operations)))
               :send (lambda (&rest _arguments) nil)
               :resize
               (lambda (_engine _backend columns rows)
                 (push (list :resize columns rows)
                       (car operations)))
               :close (lambda (&rest _arguments) nil))))))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-headless"))
         (pane (herdr-test-host--pane "pane-headless")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view
           host key :strict-buffer nil :columns 80 :rows 24)
          (should-not (herdr-terminal-host-terminal-buffer host key))
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (should (eq (herdr-test-host--state host key) 'attached))
          (should-not
           (member 'buffer-missing
                   (mapcar (lambda (event)
                             (plist-get event :reason))
                           (herdr-test-host--events-of-kind
                            fixture 'lost)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

(ert-deftest herdr-test-terminal-host-feed-resize-and-restart ()
  "Output, window resize and Core restart stay inside the Host."
  (let* ((fixture (herdr-test-host--fixture :confirm t))
         (host (plist-get fixture :host))
         (key (herdr-test-host--key "term-data-plane"))
         (pane (herdr-test-host--pane "pane-data-plane")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view
           host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-1" (list (herdr-test-host--spec pane key)))
          (let ((view (herdr-terminal-host-view host key))
                (engine
                 (herdr-terminal-host-terminal-engine host key)))
            (should (= 5 (herdr-terminal-host-feed host key "hello")))
            (should
             (equal (herdr-test-host--operations-of-kind
                     fixture :feed)
                    '((:feed "hello"))))
            ;; A stale attach epoch is discarded.
            (should-not
             (herdr-terminal-host-feed
              host key "stale"
              (1+ (plist-get view :attach-epoch))))
            (should (= 1
                       (length
                        (herdr-test-host--operations-of-kind
                         fixture :feed))))
            ;; Window-requested size reaches the resize port only.
            (should
             (equal (herdr-terminal-host-request-resize host key 96 26)
                    '(96 . 26)))
            (should (equal (reverse (car (plist-get fixture :resizes)))
                           '((96 . 26))))
            (should (= 80 (herdr-terminal-engine-columns engine)))
            ;; Core restart marks the view lost but retains its engine.
            (herdr-terminal-host-restarted
             host key nil "Core terminal restarted")
            (should (eq (herdr-test-host--state host key) 'lost))
            (should (eq 'alive
                        (herdr-terminal-engine-state engine)))
            (herdr-terminal-host-activate-tab
             host "tab-1" (list (herdr-test-host--spec pane key)))
            (should (eq (herdr-test-host--state host key) 'attached))
            (should (= 2
                       (plist-get
                        (herdr-terminal-host-view host key)
                        :attach-count)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-test-host--cleanup-buffers))))

;;; herdr-terminal-host-tests.el ends here
