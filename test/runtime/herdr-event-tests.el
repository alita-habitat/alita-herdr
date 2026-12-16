;;; herdr-event-tests.el --- Event and effect contract tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Test the shared envelope without coupling it to a reducer.

;;; Code:

(require 'ert)
(require 'herdr-event)
(require 'herdr-test-helper)

(ert-deftest herdr-test-event-required-and-optional-fields ()
  "An envelope rejects missing required fields and accepts shared optionals."
  (let ((event (herdr-test--event
                1 'session/notification '(:ok t)
                '(:window-id 9))))
    (should (equal (plist-get event :event-id) 1))
    (should (equal (plist-get event :session-id) 's1))
    (should (equal (herdr-event-context-ref event :window-id) 9))
    (should (herdr-event-valid-p event)))
  (should-error
   (herdr-event-create
    :event-id 2 :type 'x :source 'session :session-id 's1)
   :type 'herdr-event-validation-error)
  (should-error
   (herdr-event-create
    :type 'x :source 'session :session-id 's1 :payload nil)
   :type 'herdr-event-validation-error))

(ert-deftest herdr-test-event-rejects-unknown-field-and-bad-types ()
  "The envelope has no package metadata escape hatch and validates types."
  (should-error
   (herdr-event-create
    :event-id 1 :type 'x :source 'session :session-id 's1
    :payload nil :package-name "herdr")
   :type 'herdr-event-validation-error)
  (should-error
   (herdr-event-create
    :event-id 'one :type 'x :source 'session :session-id 's1 :payload nil)
   :type 'herdr-event-validation-error)
  (should-error
   (herdr-event-create
    :event-id 1 :type "x" :source 'session :session-id 's1 :payload nil)
   :type 'herdr-event-validation-error)
  (should-error
   (herdr-event-create
    :event-id 1 :type 'x :source 'session :session-id 's1 :payload nil
    :context '(:window-id))
   :type 'herdr-event-validation-error))

(ert-deftest herdr-test-event-context-is-extension-point ()
  "Event-family context can be extended without new envelope fields."
  (let* ((event (herdr-test--event 3 'transport/message 'payload '(:seq 2)))
         (extended
          (herdr-event-with-context
           event '(:connection-generation 4 :terminal-id t1))))
    (should (equal (herdr-event-context-ref extended :seq) 2))
    (should (equal (herdr-event-context-ref extended
                                            :connection-generation)
                   4))
    (should (equal (herdr-event-context-ref extended :terminal-id) 't1))))

(ert-deftest herdr-test-typed-effect-validation ()
  "Typed effects accept only their declared shapes."
  (should (herdr-event-effect-p
           (herdr-event-make-local-effect 'refresh)))
  (should (herdr-event-effect-p
           (herdr-event-make-request-effect 'transport-request 'hello)))
  (should-error
   (herdr-event-make-local-effect "refresh")
   :type 'herdr-effect-validation-error)
  (should-error
   (herdr-event-validate-effect '(:kind local :function foo))
   :type 'herdr-effect-validation-error))

;;; herdr-event-tests.el ends here
