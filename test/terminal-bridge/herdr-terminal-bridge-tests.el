;;; herdr-terminal-bridge-tests.el --- Bridge tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Verify bridge data-plane routing, source context, epoch invalidation,
;; credits, lifecycle publication and local Ghostel compatibility advice.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-terminal-engine)
(require 'herdr-terminal-bridge)
(require 'herdr-ghostel-compat)

(defvar ghostel-semi-char-mode-map)

(defun herdr-test-bridge-engine-adapter (operations)
  "Return a fake adapter recording into mutable OPERATIONS.
OPERATIONS is a one-element list whose car holds the latest event list.
Feed records consumption before returning, allowing tests to prove that
credits are issued only after successful engine consumption."
  (list
   :create
   (lambda (_engine)
     (setcar operations (cons 'engine-create (car operations)))
     nil)
   :feed
   (lambda (_engine _backend bytes _source)
     (setcar operations
             (cons (list :engine-consume bytes) (car operations)))
     (when (string= bytes "FAIL")
       (signal 'herdr-terminal-engine-error
               '("fake engine rejected input"))))
   :send
   (lambda (engine _backend bytes source)
     (setcar operations
             (cons (list :engine-send bytes source) (car operations)))
     (herdr-terminal-engine--emit engine bytes source))
   :resize
   (lambda (_engine _backend columns rows)
     (setcar operations
             (cons (list :engine-resize columns rows) (car operations))))
   :close
   (lambda (_engine _backend)
     (setcar operations (cons 'engine-close (car operations))))))

(ert-deftest herdr-test-bridge-data-plane-sources-and-credit-order ()
  "Same bytes retain their caller source, and credit follows engine consumption."
  (let ((operations (list nil))
        (sent nil)
        (credits nil)
        (resizes nil)
        (engine nil)
        bridge)
    (setq bridge
          (herdr-terminal-bridge-create
           'terminal-1
           :session-id 's1
           :terminal-identity "core-terminal-1"
           :connection-generation 4
           :send-port
           (lambda (_bridge bytes source)
             (push (cons source bytes) sent))
           :credit-port
           (lambda (_bridge bytes)
             (setcar operations
                     (cons (list :credit bytes) (car operations)))
             (push bytes credits))
           :resize-port
           (lambda (_bridge columns rows)
             (setcar operations
                     (cons (list :resize-port columns rows)
                           (car operations)))
             (push (cons columns rows) resizes))))
    (setq engine
          (herdr-terminal-engine-create
           :id 'bridge-engine
           :input-callback
           (lambda (bytes source)
             (herdr-terminal-bridge--accept-outbound
              bridge bytes source))
           :adapter (herdr-test-bridge-engine-adapter operations)))
    (unwind-protect
        (progn
          (herdr-terminal-bridge-attach bridge engine)
          (should (eq (herdr-terminal-bridge-state bridge) 'attaching))
          (should-error (herdr-terminal-bridge-send-user bridge "early")
                        :type 'herdr-terminal-bridge-state-error)
          (herdr-terminal-bridge-attached bridge)
          (should (= (herdr-terminal-bridge-feed bridge "abc") 3))
          (let ((recorded (reverse (car operations))))
            (should (equal (list (nth 1 recorded) (nth 2 recorded))
                         '((:engine-consume "abc")
                           (:credit 3)))))
          (herdr-terminal-bridge-send-user bridge "\e[?62;22c")
          (herdr-terminal-bridge-send-automatic bridge "\e[?62;22c")
          (herdr-terminal-bridge-call-automatic
           (lambda ()
             (herdr-terminal-bridge-send bridge "implicit")))
          (should (equal (reverse sent)
                         '((user . "\e[?62;22c")
                           (automatic . "\e[?62;22c")
                           (automatic . "implicit"))))
          (should (equal (herdr-terminal-bridge-resize bridge 100 30)
                         '(100 . 30)))
          (should (equal resizes '((100 . 30))))
          (should (= (herdr-terminal-bridge-received-bytes bridge) 3))
          (should (= (herdr-terminal-bridge-credited-bytes bridge) 3)))
      (herdr-terminal-engine-close engine))))

(ert-deftest herdr-test-bridge-credit-runs-only-after-complete-consumption ()
  "Failed engine feed does not acknowledge bytes."
  (let* ((operations (list nil))
         (credit-count 0)
         (engine nil)
         bridge)
    (setq bridge
          (herdr-terminal-bridge-create
           'terminal-failed-feed
           :session-id 's1
           :credit-port
           (lambda (_bridge _bytes)
             (cl-incf credit-count))))
    (setq engine
          (herdr-terminal-engine-create
           :input-callback #'ignore
           :adapter (herdr-test-bridge-engine-adapter operations)))
    (unwind-protect
        (progn
          (herdr-terminal-bridge-attach bridge engine)
          (herdr-terminal-bridge-attached bridge)
          (should-error (herdr-terminal-bridge-feed bridge "FAIL")
                        :type 'herdr-terminal-engine-error)
          (should (= credit-count 0))
          (should (= (herdr-terminal-bridge-received-bytes bridge) 0))
          (should (= (herdr-terminal-bridge-credited-bytes bridge) 0)))
      (herdr-terminal-engine-close engine))))

(ert-deftest herdr-test-bridge-detach-lost-restart-and-ended ()
  "Lost and restart retain the view; only ended closes and cleans it."
  (let* ((lifecycle nil)
         (cleanup-count 0)
         (operations (list nil))
         (engine nil)
         bridge)
    (setq bridge
          (herdr-terminal-bridge-create
           'terminal-2
           :session-id 's1
           :terminal-identity 'core-t2
           :connection-generation 2
           :lifecycle-port
           (lambda (_bridge descriptor)
             (push descriptor lifecycle))
           :cleanup-port
           (lambda (_bridge)
             (cl-incf cleanup-count))))
    (setq engine
          (herdr-terminal-engine-create
           :input-callback #'ignore
           :adapter (herdr-test-bridge-engine-adapter operations)))
    (unwind-protect
        (progn
          (herdr-terminal-bridge-attach bridge engine)
          (herdr-terminal-bridge-attached bridge)
          (let ((epoch (herdr-terminal-bridge-attach-epoch bridge)))
            (herdr-terminal-bridge-lost bridge epoch 'signaled)
            (should (eq (herdr-terminal-bridge-state bridge) 'lost))
            (should (eq (herdr-terminal-engine-state engine) 'alive))
            (should (= (herdr-terminal-bridge-attach-epoch bridge)
                       (1+ epoch)))
            (should-not
             (herdr-terminal-bridge-feed bridge "old" epoch)))
          (herdr-terminal-bridge-attach bridge)
          (should
           (equal
            (plist-get (herdr-terminal-bridge-attached bridge) :type)
            'bridge/lifecycle))
          (let ((current
                 (herdr-terminal-bridge-attach-epoch bridge)))
            (herdr-terminal-bridge-restarted
             bridge current 'process-restart)
            (should (eq (herdr-terminal-bridge-state bridge) 'lost))
            (should (eq (herdr-terminal-engine-state engine) 'alive))
            (should (= (herdr-terminal-bridge-attach-epoch bridge)
                       (1+ current))))
          (herdr-terminal-bridge-attach bridge)
          (herdr-terminal-bridge-attached bridge)
          (let ((epoch (herdr-terminal-bridge-attach-epoch bridge)))
            (herdr-terminal-bridge-detach bridge epoch)
            (should (eq (herdr-terminal-bridge-state bridge) 'detached))
            (should (eq (herdr-terminal-engine-state engine) 'alive))
            (herdr-terminal-bridge-restarted
             bridge (herdr-terminal-bridge-attach-epoch bridge)
             'detached-process-restart)
            (should (eq (herdr-terminal-bridge-state bridge) 'detached))
            (should (eq (herdr-terminal-engine-state engine) 'alive)))
          (herdr-terminal-bridge-attach bridge)
          (herdr-terminal-bridge-attached bridge)
          (should (= cleanup-count 0))
          (should (eq (herdr-terminal-bridge-ended bridge nil 'finished)
                      'ended))
          (should (= cleanup-count 1))
          (should (eq (herdr-terminal-engine-state engine) 'closed))
          (should (eq (herdr-terminal-bridge-close bridge) 'ended))
          (should (= cleanup-count 1))
          (let ((descriptor (car lifecycle)))
            (should (eq (plist-get descriptor :type) 'bridge/lifecycle))
            (should (equal (plist-get descriptor :session-id) 's1))
            (should (eq (plist-get descriptor :source) 'terminal-bridge))
            (should
             (equal
              (plist-get (plist-get descriptor :context) :terminal-identity)
              'core-t2))))
      (when (eq (herdr-terminal-engine-state engine) 'alive)
        (herdr-terminal-engine-close engine)))))

(ert-deftest herdr-test-bridge-fallback-ports-remain-useful ()
  "A bridge without an engine can still exercise its frozen narrow ports."
  (let* ((fed nil)
         (credit nil)
         (bridge
          (herdr-terminal-bridge-create
           'terminal-fallback
           :session-id 's1
           :feed-port (lambda (_bridge bytes) (setq fed bytes))
           :send-port
           (lambda (_bridge bytes source)
             (setq fed (list source bytes)))
           :credit-port
           (lambda (_bridge bytes) (setq credit bytes)))))
    (herdr-terminal-bridge-attach bridge)
    (herdr-terminal-bridge-attached bridge)
    (should (= (herdr-terminal-bridge-feed bridge "out") 3))
    (should (equal fed "out"))
    (should (= credit 3))
    (herdr-terminal-bridge-send-user bridge "in")
    (should (equal fed '(user "in")))))

(ert-deftest herdr-test-bridge-ended-cleans-after-lifecycle-error ()
  "Lifecycle publication failure cannot leak an ended terminal view."
  (let* ((operations (list nil))
         (cleanup-count 0)
         (engine nil)
         (bridge
          (herdr-terminal-bridge-create
           'terminal-ending-error
           :session-id 's1
           :lifecycle-port
           (lambda (_bridge descriptor)
             (when (eq (plist-get (plist-get descriptor :payload) :operation)
                       'ended)
               (signal 'herdr-terminal-bridge-error
                       '("lifecycle sink failed"))))
           :cleanup-port
           (lambda (_bridge) (cl-incf cleanup-count)))))
    (setq engine
          (herdr-terminal-engine-create
           :input-callback #'ignore
           :adapter (herdr-test-bridge-engine-adapter operations)))
    (herdr-terminal-bridge-attach bridge engine)
    (herdr-terminal-bridge-attached bridge)
    (should-error (herdr-terminal-bridge-ended bridge nil 'finished)
                  :type 'herdr-terminal-bridge-error)
    (should (eq (herdr-terminal-engine-state engine) 'closed))
    (should (= cleanup-count 1))))

(ert-deftest herdr-test-ghostel-compat-pins-idempotence-and-missing-targets ()
  "Advice is local, idempotent, automatic-only and fails explicitly."
  (let* ((targets '(ghostel--apply-palette ghostel--focus-change))
         (ghostel-semi-char-mode-map (make-sparse-keymap))
         (original
          (mapcar (lambda (target)
                    (cons target
                          (and (fboundp target)
                               (symbol-function target))))
                  targets))
         (observed nil))
    (unwind-protect
        (progn
          (herdr-ghostel-compat-disable)
          (dolist (target targets)
            (fset target
                  (lambda (&rest _arguments)
                    (push (list herdr-terminal-bridge-outbound-source
                                herdr-terminal-engine-outbound-source)
                          observed))))
          (should (herdr-ghostel-compat-enable))
          (should-not (herdr-ghostel-compat-enable))
          (dolist (target targets)
            (funcall target))
          (should (equal observed
                         '((automatic automatic)
                           (automatic automatic))))
          (herdr-ghostel-compat-disable)
          (should-not (herdr-ghostel-compat-enabled-p))
          (dolist (target targets)
            (fmakunbound target))
          (should-error (herdr-ghostel-compat-enable)
                        :type 'herdr-ghostel-compat-error)
          (should-not (herdr-ghostel-compat-enabled-p)))
      (herdr-ghostel-compat-disable)
      (dolist (entry original)
        (if (cdr entry)
            (fset (car entry) (cdr entry))
          (fmakunbound (car entry)))))))

;;; herdr-terminal-bridge-tests.el ends here
