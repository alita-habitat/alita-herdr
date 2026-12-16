;;; herdr-event-fixtures.el --- Shared M1 fixture constructors -*- lexical-binding: t; -*-

;;; Commentary:

;; Small constructors shared by contract tests.  They do not model later
;; milestones' business state.

;;; Code:

(defun herdr-fixture-event
    (event-id type &optional source payload session-id context)
  "Create a test event from EVENT-ID, TYPE, SOURCE, PAYLOAD, SESSION-ID, CONTEXT."
  (herdr-event-create
   :event-id event-id
   :type type
   :source (or source 'session)
   :session-id (or session-id 's1)
   :payload payload
   :context context))

(provide 'herdr-event-fixtures)

;;; herdr-event-fixtures.el ends here
