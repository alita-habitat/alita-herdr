;;; herdr-runtime-tests.el --- Runtime queue and effect tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise serialization and callback isolation with fake dispatchers.

;;; Code:

(require 'ert)
(require 'herdr-runtime)
(require 'herdr-test-helper)

(ert-deftest herdr-test-runtime-serial-drain-and-no-recursion ()
  "Events submitted by callbacks run serially after the current callback."
  (let* ((runtime (herdr-test--runtime))
         (trace nil)
         (depth 0)
         (max-depth 0))
    (herdr-runtime-register-dispatch
     runtime 'test/first 'session
     (lambda (_event)
       (cl-incf depth)
       (setq max-depth (max max-depth depth))
       (should-error (herdr-runtime-drain runtime)
                     :type 'herdr-runtime-recursive-drain)
       (setq trace (append trace '(first)))
       (herdr-runtime-submit runtime (herdr-test--event 2 'test/second))
       (cl-decf depth)))
    (herdr-runtime-register-dispatch
     runtime 'test/second 'session
     (lambda (_event)
       (setq trace (append trace '(second)))))
    (herdr-runtime-submit runtime (herdr-test--event 1 'test/first))
    (should (equal trace '(first second)))
    (should (= max-depth 1))
    (should (= (herdr-runtime-drain-count runtime) 1))
    (should-not (herdr-runtime-queue runtime))
    (should-not (herdr-runtime-draining runtime))))

(ert-deftest herdr-test-runtime-callback-error-isolation ()
  "A failing callback is recorded and does not stop the queue."
  (let* ((runtime (herdr-test--runtime))
         (reached nil))
    (herdr-runtime-register-dispatch
     runtime 'test/fail 'session
     (lambda (_event) (error "expected callback failure")))
    (herdr-runtime-register-dispatch
     runtime 'test/continue 'session
     (lambda (_event) (setq reached t)))
    (herdr-runtime-submit runtime (herdr-test--event 1 'test/fail))
    (herdr-runtime-submit runtime (herdr-test--event 2 'test/continue))
    (should reached)
    (should (= (length (herdr-runtime-errors runtime)) 1))
    (should-not (herdr-runtime-queue runtime))))

(ert-deftest herdr-test-runtime-state-and-event-id-seams ()
  "State commits use the registered owner and duplicate IDs are rejected."
  (let* ((runtime (herdr-test--runtime))
         (committed nil)
         (event (herdr-test--event 10 'test/state '(:new-state t))))
    (herdr-runtime-register-state-committer
     runtime 'session (lambda (state) (setq committed state)))
    (herdr-runtime-register-dispatch
     runtime 'test/state 'session
     (lambda (_event) (list :state 'new-session-state :effects nil)))
    (herdr-runtime-submit runtime event)
    (should (eq committed 'new-session-state))
    (should-error (herdr-runtime-submit runtime event)
                  :type 'herdr-runtime-error)))

(ert-deftest herdr-test-runtime-typed-effects ()
  "Local, publish and request effects cross only registered seams."
  (let* ((runtime (herdr-test--runtime))
         (committed nil)
         (local-value nil)
         (port-value nil)
         (published nil)
         (child (herdr-test--event 2 'test/publish-child)))
    (herdr-runtime-register-state-committer
     runtime 'session (lambda (state) (setq committed state)))
    (herdr-runtime-register-local-effect
     runtime 'test-local
     (lambda (_runtime value) (setq local-value value)))
    (herdr-runtime-register-port
     runtime 'test-request
     (lambda (_runtime value) (setq port-value value)))
    (herdr-runtime-register-dispatch
     runtime 'test/publish-child 'layout
     (lambda (_event) (setq published t)))
    (herdr-runtime-register-dispatch
     runtime 'test/effects 'session
     (lambda (_event)
       (list
        :state 'after-effects
        :effects
        (list (herdr-event-make-local-effect 'test-local 'local-v)
              (herdr-event-make-request-effect 'test-request 'request-v)
              (herdr-event-make-publish-effect 'layout child)))))
    (herdr-runtime-submit runtime (herdr-test--event 1 'test/effects))
    (should (eq committed 'after-effects))
    (should (eq local-value 'local-v))
    (should (eq port-value 'request-v))
    (should published)
    (should-not (herdr-runtime-errors runtime))))

(ert-deftest herdr-test-runtime-singleton-and-shutdown ()
  "Only one production runtime is active and shutdown is idempotent."
  (let (runtime)
    (unwind-protect
        (progn
          (setq runtime (herdr-runtime-initialize 's1))
          (should (herdr-runtime-active-p runtime))
          (should-error (herdr-runtime-initialize 's2)
                        :type 'herdr-runtime-singleton-error)
          (herdr-runtime-shutdown runtime)
          (should-not (herdr-runtime-active-p runtime))
          (herdr-runtime-shutdown runtime))
      (when runtime
        (herdr-runtime-shutdown runtime)
        (setq herdr-runtime--active nil)))))

;;; herdr-runtime-tests.el ends here
