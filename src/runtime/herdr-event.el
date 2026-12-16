;;; herdr-event.el --- Herdr control event contracts -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; This file defines the shared control-plane event envelope and typed effect
;; values.  It deliberately contains no dispatch or business-state logic.

;;; Code:

(require 'cl-lib)

(define-error 'herdr-event-error "Herdr event contract error")
(define-error 'herdr-event-validation-error
  "Invalid Herdr event"
  'herdr-event-error)
(define-error 'herdr-effect-validation-error
  "Invalid Herdr typed effect"
  'herdr-event-error)

(defconst herdr-event-required-fields
  '(:event-id :type :source :session-id :payload)
  "Required fields in a Herdr control-event envelope.")

(defconst herdr-event-optional-fields
  '(:correlation-id :context)
  "Optional shared fields in a Herdr control-event envelope.")

(defconst herdr-event-envelope-fields
  (append herdr-event-required-fields herdr-event-optional-fields)
  "All fields accepted by the shared Herdr event envelope.")

(defconst herdr-event-effect-kinds
  '(local publish request)
  "Typed effect kinds accepted by the Herdr runtime.")

(defun herdr-event--signal (condition message datum)
  "Signal CONDITION with MESSAGE and DATUM."
  (signal condition (list message datum)))

(defun herdr-event--name-p (value)
  "Return non-nil when VALUE is a usable unqualified Lisp name."
  (and (symbolp value)
       value
       (not (keywordp value))))

(defun herdr-event--session-id-p (value)
  "Return non-nil when VALUE is an acceptable session identifier."
  (or (and (stringp value) (> (length value) 0))
      (and (integerp value) (> value 0))
      (and (symbolp value)
           value
           (not (keywordp value))
           (not (eq value t)))))

(defun herdr-event--plist-p (value)
  "Return non-nil when VALUE is a proper property list with keyword keys."
  (let ((tail value)
        (valid t)
        (seen nil))
    (while (and valid tail)
      (if (not (consp tail))
          (setq valid nil)
        (let ((key (car tail)))
          (unless (and (keywordp key)
                       (consp (cdr tail))
                       (not (memq key seen)))
            (setq valid nil))
          (push key seen)
          (setq tail (cddr tail)))))
    valid))

(defun herdr-event--validate-context (context)
  "Validate event extension CONTEXT."
  (unless (or (null context) (herdr-event--plist-p context))
    (herdr-event--signal
     'herdr-event-validation-error
     "Event context must be nil or a proper keyword property list"
     context)))

(defun herdr-event-validate (event)
  "Validate and return control EVENT.

EVENT is a property list containing exactly the shared envelope fields
declared by `herdr-event-envelope-fields'.  Required fields must be
present even when their value is nil.  Signal
`herdr-event-validation-error' for malformed envelopes."
  (unless (herdr-event--plist-p event)
    (herdr-event--signal
     'herdr-event-validation-error
     "Event must be a proper keyword property list"
     event))
  (let ((keys event))
    (while keys
      (unless (memq (car keys) herdr-event-envelope-fields)
        (herdr-event--signal
         'herdr-event-validation-error
         "Event contains a field outside the shared envelope"
         (car keys)))
      (setq keys (cddr keys))))
  (dolist (field herdr-event-required-fields)
    (unless (plist-member event field)
      (herdr-event--signal
       'herdr-event-validation-error
       "Event is missing a required envelope field"
       field)))
  (let ((event-id (plist-get event :event-id))
        (type (plist-get event :type))
        (source (plist-get event :source))
        (session-id (plist-get event :session-id)))
    (unless (and (integerp event-id) (> event-id 0))
      (herdr-event--signal
       'herdr-event-validation-error
       "Event :event-id must be a positive integer"
       event-id))
    (unless (herdr-event--name-p type)
      (herdr-event--signal
       'herdr-event-validation-error
       "Event :type must be a non-nil symbol"
       type))
    (unless (herdr-event--name-p source)
      (herdr-event--signal
       'herdr-event-validation-error
       "Event :source must be a non-nil symbol"
       source))
    (unless (herdr-event--session-id-p session-id)
      (herdr-event--signal
       'herdr-event-validation-error
       "Event :session-id must be a stable identifier"
       session-id))
    (unless (plist-member event :payload)
      (herdr-event--signal
       'herdr-event-validation-error
       "Event is missing :payload"
       nil)))
  (herdr-event--validate-context (plist-get event :context))
  event)

(defun herdr-event-valid-p (event)
  "Return non-nil when EVENT satisfies `herdr-event-validate'."
  (condition-case nil
      (progn
        (herdr-event-validate event)
        t)
    (herdr-event-error nil)))

(defun herdr-event-create (&rest fields)
  "Create and validate a control event from keyword FIELDS.

The required fields are :event-id, :type, :source, :session-id and
:payload.  The only additional shared fields are :correlation-id and
:context.  Event-specific data belongs in :context rather than adding
new envelope fields."
  (herdr-event-validate fields))

(defun herdr-event-context-ref (event key &optional default)
  "Return KEY from EVENT context, or DEFAULT when it is absent."
  (herdr-event-validate event)
  (plist-get (plist-get event :context) key default))

(defun herdr-event-with-context (event additions)
  "Return EVENT with extension ADDITIONS merged into its context.

ADDITIONS must be a keyword property list.  Existing context entries
are preserved; ADDITIONS replace duplicate keys."
  (herdr-event-validate event)
  (unless (herdr-event--plist-p additions)
    (herdr-event--signal
     'herdr-event-validation-error
     "Context additions must be a proper keyword property list"
     additions))
  (let ((context (copy-sequence (plist-get event :context))))
    (while additions
      (setq context (plist-put context (car additions) (cadr additions)))
      (setq additions (cddr additions)))
    (let ((result nil)
          (fields (reverse event)))
      (while fields
        (let ((key (pop fields))
              (value (pop fields)))
          (setq result (cons value (cons key result)))))
      (setq result (plist-put result :context context))
      (herdr-event-create
       :event-id (plist-get result :event-id)
       :type (plist-get result :type)
       :source (plist-get result :source)
       :session-id (plist-get result :session-id)
       :payload (plist-get result :payload)
       :correlation-id (when (plist-member result :correlation-id)
                         (plist-get result :correlation-id))
       :context (plist-get result :context)))))

(defun herdr-event-validate-effect (effect)
  "Validate and return typed EFFECT.

A local effect has :kind local, a registered :handler identifier and an
optional :payload.  A publish effect has :kind publish, a :target layer
and a complete child :event.  A request effect has :kind request, a
registered :port and a :request value."
  (unless (herdr-event--plist-p effect)
    (herdr-event--signal
     'herdr-effect-validation-error
     "Effect must be a proper keyword property list"
     effect))
  (let* ((kind (plist-get effect :kind))
         (allowed (pcase kind
                    ('local '(:kind :handler :payload))
                    ('publish '(:kind :target :event))
                    ('request '(:kind :port :request))
                    (_ nil)))
         (keys effect))
    (unless (memq kind herdr-event-effect-kinds)
      (herdr-event--signal
       'herdr-effect-validation-error
       "Unknown effect kind"
       kind))
    (while keys
      (unless (memq (car keys) allowed)
        (herdr-event--signal
         'herdr-effect-validation-error
         "Effect contains a field not allowed for its kind"
         (car keys)))
      (setq keys (cddr keys)))
    (pcase kind
      ('local
       (unless (and (herdr-event--name-p (plist-get effect :handler))
                    (plist-member effect :handler))
         (herdr-event--signal
          'herdr-effect-validation-error
          "Local effect requires a handler identifier"
          effect)))
      ('publish
       (unless (and (herdr-event--name-p (plist-get effect :target))
                    (plist-member effect :target)
                    (plist-member effect :event))
         (herdr-event--signal
          'herdr-effect-validation-error
          "Publish effect requires a target and child event"
          effect))
       (herdr-event-validate (plist-get effect :event)))
      ('request
       (unless (and (herdr-event--name-p (plist-get effect :port))
                    (plist-member effect :port)
                    (plist-member effect :request))
         (herdr-event--signal
          'herdr-effect-validation-error
          "Request effect requires a port and request value"
          effect))))
    effect))

(defun herdr-event-effect-p (effect)
  "Return non-nil when EFFECT is a valid typed effect."
  (condition-case nil
      (progn
        (herdr-event-validate-effect effect)
        t)
    (herdr-event-error nil)))

(defun herdr-event-make-local-effect (handler &optional payload)
  "Return a local typed effect for registered HANDLER and PAYLOAD."
  (herdr-event-validate-effect
   (list :kind 'local :handler handler :payload payload)))

(defun herdr-event-make-publish-effect (target event)
  "Return a publish typed effect for TARGET and child EVENT."
  (herdr-event-validate-effect
   (list :kind 'publish :target target :event event)))

(defun herdr-event-make-request-effect (port request)
  "Return a request typed effect for registered PORT and REQUEST."
  (herdr-event-validate-effect
   (list :kind 'request :port port :request request)))

(provide 'herdr-event)

;;; herdr-event.el ends here
