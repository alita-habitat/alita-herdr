;;; herdr-m4-s2-resize-credit-tests.el --- M4-S2 resize/credit/diagnostic tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 6 coverage at the Terminal Host/Bridge boundary: credit is booked
;; exactly once per consumed byte, attach-failure/lost-retry/ended publish
;; the same lifecycle diagnostic shape, and a resize accepted by the Host
;; is the size the Engine actually applied.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-terminal-engine)
(require 'herdr-terminal-bridge)
(require 'herdr-terminal-host)

(declare-function herdr-m4-s2-host--key
                  "herdr-m4-s2-multi-pane-tests" (address &optional core-id))
(declare-function herdr-m4-s2-host--pane
                  "herdr-m4-s2-multi-pane-tests" (pane-id &optional tab-id))
(declare-function herdr-m4-s2-host--spec
                  "herdr-m4-s2-multi-pane-tests"
                  (pane-key terminal-key &rest arguments))

(defun herdr-m4-s2-credit--key (address)
  "Return a stable Session Terminal key for ADDRESS."
  (herdr-m4-s2-host--key address "core-m4-s2-credit"))

(defun herdr-m4-s2-credit--pane (pane-id)
  "Return a Pane key for PANE-ID."
  (herdr-m4-s2-host--pane pane-id "tab-credit"))

(defun herdr-m4-s2-credit--adapter (state)
  "Return a fake engine adapter recording into STATE.
STATE is a plist with `:operations' and `:fail-feed'."
  (list
   :create
   (lambda (engine)
     (let ((buffer (generate-new-buffer
                    " *herdr-m4-s2-credit-terminal*")))
       (setf (herdr-terminal-engine-owned-buffer engine) buffer)
       (list :buffer buffer)))
   :feed
   (lambda (engine _backend bytes _source)
     (when (plist-get state :fail-feed)
       (signal 'herdr-terminal-engine-error
               (list "simulated engine feed failure" bytes)))
     (setf (plist-get state :operations)
           (append (plist-get state :operations)
                   (list (list :feed
                               (herdr-terminal-engine-id engine)
                               bytes)))))
   :send
   (lambda (engine _backend bytes source)
     (herdr-terminal-engine--emit engine bytes source))
   :resize
   (lambda (engine _backend columns rows)
     (setf (plist-get state :operations)
           (append (plist-get state :operations)
                   (list (list :resize
                               (herdr-terminal-engine-id engine)
                               columns rows)))))
   :close
   (lambda (_engine backend)
     (let ((buffer (plist-get backend :buffer)))
       (when (buffer-live-p buffer)
         (kill-buffer buffer))))))

(defun herdr-m4-s2-credit--fixture (&optional confirm)
  "Return a Host fixture whose attach is confirmed when CONFIRM is non-nil."
  (let* ((state (list :operations nil :fail-feed nil))
         (record (list :credits nil :resizes nil :cleanups nil :events nil))
         (host
          (herdr-terminal-host-create
           :id 'herdr-m4-s2-credit-host
           :session-id 'session-m4-s2-credit
           :engine-adapter (herdr-m4-s2-credit--adapter state)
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
           :confirm-attach
           (and confirm (lambda (_host _view) t)))))
    (list :host host :state state :record record)))

(defun herdr-m4-s2-credit--record (fixture key)
  "Return FIXTURE's recorded calls under KEY."
  (plist-get (plist-get fixture :record) key))

(defun herdr-m4-s2-credit--events (fixture kind)
  "Return FIXTURE's lifecycle events of KIND."
  (cl-remove-if-not
   (lambda (event) (eq (plist-get event :kind) kind))
   (herdr-m4-s2-credit--record fixture :events)))

(defun herdr-m4-s2-credit--cleanup-buffers ()
  "Kill buffers left by an aborted credit test."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p " *herdr-m4-s2-credit-terminal*"
                           (buffer-name buffer))
      (kill-buffer buffer))))

(ert-deftest herdr-m4-s2-bridge-credit-is-booked-once-per-consumption ()
  "Every consumed byte is credited once, and failed/stale feeds credit none."
  (let* ((credits nil)
         (operations nil)
         (fail nil)
         (bridge
          (herdr-terminal-bridge-create
           "credit-terminal"
           :session-id 'session-m4-s2-credit
           :terminal-identity 'credit-terminal
           :credit-port
           (lambda (_bridge consumed)
             (push consumed credits))
           :resize-port (lambda (&rest _arguments) nil)))
         (adapter
          (list
           :create (lambda (_engine) '(:buffer nil))
           :feed
           (lambda (_engine _backend bytes _source)
             (when fail
               (signal 'herdr-terminal-engine-error
                       (list "simulated feed failure" bytes)))
             (push (list :feed bytes) operations))
           :send (lambda (&rest _arguments) nil)
           :resize (lambda (&rest _arguments) nil)
           :close (lambda (&rest _arguments) nil)))
         (engine
          (herdr-terminal-engine-create
           :id "credit-terminal"
           :columns 80 :rows 24
           :adapter adapter)))
    (unwind-protect
        (progn
          (herdr-terminal-bridge-attach bridge engine)
          (let ((epoch (herdr-terminal-bridge-attach-epoch bridge)))
            (herdr-terminal-bridge-attached bridge epoch)
            (should (= 3 (herdr-terminal-bridge-feed bridge "abc" epoch)))
            (should (= 2 (herdr-terminal-bridge-feed bridge "de" epoch)))
            (should (equal (reverse credits) '(3 2)))
            (should (= 5 (herdr-terminal-bridge-credited-bytes bridge)))
            (should (= 5 (herdr-terminal-bridge-received-bytes bridge)))
            ;; A stale callback feeds and credits nothing.
            (should-not
             (herdr-terminal-bridge-feed
              bridge "stale" (1+ epoch)))
            (should (equal (reverse credits) '(3 2)))
            (should (= 5 (herdr-terminal-bridge-credited-bytes bridge)))
            ;; A failed engine consumption credits nothing.
            (setq fail t)
            (should-error
             (herdr-terminal-bridge-feed bridge "fail" epoch)
             :type 'herdr-terminal-engine-error)
            (should (equal (reverse credits) '(3 2)))
            (should (= 5 (herdr-terminal-bridge-credited-bytes bridge)))
            ;; Retrying the same bytes after the failure credits once.
            (setq fail nil)
            (should (= 4 (herdr-terminal-bridge-feed bridge "fail" epoch)))
            (should (equal (reverse credits) '(3 2 4)))
            (should (= 9 (herdr-terminal-bridge-credited-bytes bridge)))
            ;; One credit call per successful feed, never a duplicate.
            (should (= 3 (length credits))))
          (should (equal (reverse operations)
                         '((:feed "abc") (:feed "de")
                           (:feed "fail")))))
      (ignore-errors (herdr-terminal-engine-close engine))
      (herdr-m4-s2-credit--cleanup-buffers))))

(ert-deftest herdr-m4-s2-host-credit-accumulates-per-terminal ()
  "Two Host Terminals credit their own consumed bytes without crossing."
  (let* ((fixture (herdr-m4-s2-credit--fixture t))
         (host (plist-get fixture :host))
         (key-a (herdr-m4-s2-credit--key "credit-a"))
         (key-b (herdr-m4-s2-credit--key "credit-b")))
    (unwind-protect
        (progn
          (herdr-terminal-host-activate-tab
           host "tab-credit"
           (list (herdr-m4-s2-host--spec
                  (herdr-m4-s2-credit--pane "credit-pane-a") key-a)
                 (herdr-m4-s2-host--spec
                  (herdr-m4-s2-credit--pane "credit-pane-b") key-b)))
          (should (= 4 (herdr-terminal-host-feed host key-a "abcd")))
          (should (= 2 (herdr-terminal-host-feed host key-b "ef")))
          (should (= 1 (herdr-terminal-host-feed host key-a "z")))
          (should (equal (herdr-m4-s2-credit--record fixture :credits)
                         '(("credit-a" 4) ("credit-b" 2)
                           ("credit-a" 1))))
          ;; Each feed credited exactly its own length once.
          (should (= 5
                     (herdr-terminal-bridge-received-bytes
                      (herdr-terminal-host-terminal-bridge host key-a))))
          (should (= 2
                     (herdr-terminal-bridge-received-bytes
                      (herdr-terminal-host-terminal-bridge host key-b)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-m4-s2-credit--cleanup-buffers))))

(ert-deftest herdr-m4-s2-host-diagnostics-share-one-lifecycle-shape ()
  "Attach failure, lost retry and ended publish consistent diagnostics."
  (let* ((fixture (herdr-m4-s2-credit--fixture nil))
         (host (plist-get fixture :host))
         (key (herdr-m4-s2-credit--key "diag-a"))
         (pane (herdr-m4-s2-credit--pane "diag-pane")))
    (unwind-protect
        (progn
          (herdr-terminal-host-register-view host key :columns 80 :rows 24)
          (herdr-terminal-host-activate-tab
           host "tab-credit"
           (list (herdr-m4-s2-host--spec pane key)))
          (let ((view (herdr-terminal-host-view host key)))
            (should (eq (plist-get view :state) 'attaching))
            (should (herdr-terminal-host-attach-failed
                     host key (plist-get view :attach-epoch) "boom"))
            (should (eq (herdr-terminal-host-terminal-state host key) 'lost))
            (let ((event (car (herdr-m4-s2-credit--events fixture 'lost))))
              (should (eq (plist-get event :state) 'lost))
              (should (equal (plist-get event :reason) "boom"))
              (should (equal (plist-get event :terminal-key) key)))
            ;; A stale attach-failure diagnostic is discarded.
            (should (eq (herdr-terminal-host-attach-failed
                         host key
                         (plist-get (herdr-terminal-host-view host key)
                                    :attach-epoch)
                         "stale")
                        :stale))
            (should (eq (herdr-terminal-host-terminal-state host key) 'lost)))
          ;; Lost retry uses the same lost event shape and reason field.
          (herdr-terminal-host-reattach
           host key :pane-key pane :tab-key "tab-credit")
          (should (eq (herdr-terminal-host-terminal-state host key)
                      'attaching))
          (herdr-terminal-host-lost host key nil "channel lost")
          (should (eq (herdr-terminal-host-terminal-state host key) 'lost))
          (let ((events (herdr-m4-s2-credit--events fixture 'lost)))
            (should (= 2 (length events)))
            (should (equal (mapcar (lambda (event)
                                     (plist-get event :reason))
                                   events)
                           '("boom" "channel lost")))
            (dolist (event events)
              (should (eq (plist-get event :state) 'lost))
              (should (equal (plist-get event :terminal-key) key))))
          ;; Ended keeps the same diagnostic fields with its own reason.
          (herdr-terminal-host-reattach
           host key :pane-key pane :tab-key "tab-credit")
          (herdr-terminal-host-attached
           host key
           (plist-get (herdr-terminal-host-view host key) :attach-epoch))
          (should (eq (herdr-terminal-host-terminal-state host key)
                      'attached))
          (should (eq (herdr-terminal-host-ended host key nil "done")
                      'ended))
          (let ((event (car (herdr-m4-s2-credit--events fixture 'ended))))
            (should (eq (plist-get event :state) 'ended))
            (should (equal (plist-get event :reason) "done"))
            (should (equal (plist-get event :terminal-key) key)))
          (should-not (herdr-terminal-host-view host key)))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-m4-s2-credit--cleanup-buffers))))

(ert-deftest herdr-m4-s2-host-resize-applies-the-requested-engine-size ()
  "A Host resize reaches the Engine with exactly the requested size."
  (let* ((fixture (herdr-m4-s2-credit--fixture t))
         (host (plist-get fixture :host))
         (key (herdr-m4-s2-credit--key "resize-a"))
         (pane (herdr-m4-s2-credit--pane "resize-pane"))
         engine)
    (unwind-protect
        (progn
          (herdr-terminal-host-activate-tab
           host "tab-credit"
           (list (herdr-m4-s2-host--spec
                  pane key :columns 80 :rows 24)))
          (setq engine (herdr-terminal-host-terminal-engine host key))
          (should (equal (herdr-terminal-host-resize host pane 96 26)
                         '(96 . 26)))
          (should (equal (list (herdr-terminal-engine-columns engine)
                               (herdr-terminal-engine-rows engine))
                         '(96 26)))
          (should (equal (herdr-m4-s2-credit--record fixture :resizes)
                         '(("resize-a" 96 26))))
          ;; A repeated accepted size is deduped at the Host.
          (should (eq (herdr-terminal-host-resize host pane 96 26)
                      :unchanged))
          (should (equal (herdr-m4-s2-credit--record fixture :resizes)
                         '(("resize-a" 96 26))))
          ;; A window-requested size uses only the resize port; the Engine
          ;; keeps reporting its Core-applied size until the size is applied.
          (should (equal
                   (herdr-terminal-host-request-resize host key 90 20)
                   '(90 . 20)))
          (should (equal (list (herdr-terminal-engine-columns engine)
                               (herdr-terminal-engine-rows engine))
                         '(96 26)))
          (should (equal (herdr-m4-s2-credit--record fixture :resizes)
                         '(("resize-a" 96 26)
                           ("resize-a" 90 20))))
          ;; Once Core applies it, Engine and accepted request agree.
          (herdr-terminal-engine-resize engine 90 20)
          (should (equal (list (herdr-terminal-engine-columns engine)
                               (herdr-terminal-engine-rows engine))
                         '(90 20)))
          (should (equal
                   (herdr-terminal-host-request-resize host key 90 20)
                   '(90 . 20)))
          (should (equal (herdr-terminal-engine-columns engine) 90))
          (should (equal (herdr-m4-s2-credit--record fixture :resizes)
                         '(("resize-a" 96 26)
                           ("resize-a" 90 20)
                           ("resize-a" 90 20)))))
      (ignore-errors (herdr-terminal-host-stop host))
      (herdr-m4-s2-credit--cleanup-buffers))))

(provide 'herdr-m4-s2-bridge-resize-credit-tests)

;;; herdr-m4-s2-resize-credit-tests.el ends here
