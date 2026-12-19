;;; herdr-session-app-document.el --- Herdr app document slot -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Pure state and typed request descriptors for one machine's `herdr-app'
;; document.  This module caches the Core value and CAS version.  It never
;; performs I/O, parses Space/Tab/Pane structure, or refreshes UI.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(define-error 'herdr-session-app-document-error
  "Herdr app document error")

(cl-defstruct (herdr-session-app-document
               (:constructor herdr-session-app-document--make))
  machine
  machine-id
  core-id
  name
  raw-value
  raw-value-present-p
  version
  status
  dirty
  loading
  read-ticket
  last-event-version
  last-error)

(defun herdr-session-app-document--json-object-p (value)
  "Return non-nil when VALUE is an association-list JSON object."
  (and (listp value)
       (or (null value) (consp (car value)))))

(defun herdr-session-app-document--json-get
    (object key &optional default)
  "Return KEY from JSON OBJECT, or DEFAULT."
  (let ((cell
         (and (herdr-session-app-document--json-object-p object)
              (assoc-string key object))))
    (if cell (cdr cell) default)))

(defun herdr-session-app-document--set-json
    (object key value)
  "Return mutable JSON OBJECT with KEY set to VALUE."
  (let ((cell (assoc-string key object)))
    (if cell
        (setcdr cell value)
      (setq object (cons (cons key value) object))))
  object)

(cl-defun herdr-session-app-document-create
    (&key machine machine-id core-id (name "herdr-app"))
  "Create an empty local or remote document slot.

MACHINE is nil for the current Core and otherwise the machine alias.
MACHINE-ID is the permanent machine/Core id when known.  NAME defaults
to the shared Herdr App document."
  (unless (and (stringp name) (not (string-empty-p name)))
    (signal 'herdr-session-app-document-error
            (list "Document name must be a non-empty string" name)))
  (herdr-session-app-document--make
   :machine machine
   :machine-id (or machine-id core-id)
   :core-id (or core-id machine-id)
   :name name
   :raw-value nil
   :raw-value-present-p nil
   :version 0
   :status 'unavailable
   :dirty t
   :loading nil
   :last-event-version nil
   :last-error nil))

(defun herdr-session-app-document--ensure-slot (slot)
  "Require SLOT to be an app document record."
  (unless (herdr-session-app-document-p slot)
    (signal 'herdr-session-app-document-error
            (list "Expected an app document slot" slot)))
  slot)

(defun herdr-session-app-document-apply-get
    (slot result &optional expected-version)
  "Apply a successful `doc.get' RESULT to SLOT.

RESULT contains `value' and `version'.  A JSON null value is cached as
nil while SLOT's ready status distinguishes it from unavailable data.
EXPECTED-VERSION, when supplied, must match the returned CAS version."
  (herdr-session-app-document--ensure-slot slot)
  (unless (herdr-session-app-document--json-object-p result)
    (signal 'herdr-session-app-document-error
            (list "doc.get result is not an object" result)))
  (let ((value-cell (assoc-string "value" result))
        (version (herdr-session-app-document--json-get
                  result "version")))
    (unless value-cell
      (signal 'herdr-session-app-document-error
              (list "doc.get result lacks value" result)))
    (unless (and (integerp version) (>= version 0))
      (signal 'herdr-session-app-document-error
              (list "doc.get result has invalid version" version)))
    (when (and expected-version
               (not (equal expected-version version)))
      (signal 'herdr-session-app-document-error
              (list "doc.get returned an unexpected version"
                    expected-version version)))
    (setf (herdr-session-app-document-raw-value slot)
          (let ((value (cdr value-cell)))
            (if (eq value :null) nil (copy-tree value t)))
          (herdr-session-app-document-raw-value-present-p slot) t
          (herdr-session-app-document-version slot) version
          (herdr-session-app-document-status slot) 'ready
          (herdr-session-app-document-dirty slot) nil
          (herdr-session-app-document-loading slot) nil
          (herdr-session-app-document-last-error slot) nil)
    slot))

(defun herdr-session-app-document--error-kind (error-object)
  "Return the stable kind from JSON-RPC ERROR-OBJECT."
  (let ((data
         (herdr-session-app-document--json-get error-object "data")))
    (or (herdr-session-app-document--json-get data "kind")
        (herdr-session-app-document--json-get error-object "kind"))))

(defun herdr-session-app-document--mark-error
    (slot error-object &optional conflict)
  "Mark SLOT errored from ERROR-OBJECT, or conflicted when CONFLICT."
  (setf (herdr-session-app-document-status slot)
        (if (or conflict
                (equal
                 (herdr-session-app-document--error-kind error-object)
                 "conflict"))
            'conflict
          'error)
        (herdr-session-app-document-dirty slot) t
        (herdr-session-app-document-loading slot) nil
        (herdr-session-app-document-last-error slot)
        (copy-tree error-object t))
  slot)

(defun herdr-session-app-document-apply-set
    (slot result &optional expected-version)
  "Apply a `doc.set' RESULT to SLOT.

RESULT may be a successful `{version}' object or a JSON-RPC error
object.  A conflict remains dirty and records the error.  A successful
write clears dirty/loading and advances SLOT's cached CAS version.
EXPECTED-VERSION validates a successful write."
  (herdr-session-app-document--ensure-slot slot)
  (cond
   ((and (herdr-session-app-document--json-object-p result)
         (assoc-string "error" result))
    (herdr-session-app-document--mark-error
     slot
     (herdr-session-app-document--json-get result "error")))
   ((and (herdr-session-app-document--json-object-p result)
         (assoc-string "kind" result))
    (herdr-session-app-document--mark-error slot result))
   (t
    (let ((version
           (herdr-session-app-document--json-get
            result "version")))
      (unless (and (integerp version) (>= version 0))
        (signal 'herdr-session-app-document-error
                (list "doc.set result has invalid version"
                      result)))
      (when (and expected-version
                 (not (equal expected-version version)))
        (signal 'herdr-session-app-document-error
                (list "doc.set returned an unexpected version"
                      expected-version version)))
      (setf (herdr-session-app-document-version slot) version
            (herdr-session-app-document-status slot) 'ready
            (herdr-session-app-document-dirty slot) nil
            (herdr-session-app-document-loading slot) nil
            (herdr-session-app-document-last-error slot) nil)
      slot))))

(defun herdr-session-app-document-mark-dirty
    (slot &optional event-version)
  "Mark SLOT dirty after a document event.

EVENT-VERSION is retained as the newest invalidation version.  This
does not fetch the document."
  (herdr-session-app-document--ensure-slot slot)
  (when (and event-version
             (or (null
                  (herdr-session-app-document-last-event-version slot))
                 (> event-version
                    (herdr-session-app-document-last-event-version
                     slot))))
    (setf (herdr-session-app-document-last-event-version slot)
          event-version))
  (setf (herdr-session-app-document-dirty slot) t
        (herdr-session-app-document-loading slot) nil
        (herdr-session-app-document-status slot)
        (if (eq (herdr-session-app-document-status slot) 'unavailable)
            'unavailable
          (if (herdr-session-app-document-raw-value-present-p slot)
              'ready
            'loading)))
  slot)

(defun herdr-session-app-document-mark-loading
    (slot &optional force-loading)
  "Mark SLOT as loading a document read.
FORCE-LOADING exposes loading even when a retained raw value exists."
  (herdr-session-app-document--ensure-slot slot)
  (setf (herdr-session-app-document-loading slot) t
        (herdr-session-app-document-status slot)
        (cond
         ((memq (herdr-session-app-document-status slot)
                '(conflict error))
          (herdr-session-app-document-status slot))
         (force-loading 'loading)
         ((eq (herdr-session-app-document-status slot) 'unavailable)
          'loading)
         ((herdr-session-app-document-raw-value-present-p slot)
          'ready)
         (t 'loading)))
  slot)

(defun herdr-session-app-document-mark-unavailable
    (slot &optional reason)
  "Mark SLOT unavailable for REASON, retaining its last cached value."
  (herdr-session-app-document--ensure-slot slot)
  (setf (herdr-session-app-document-status slot) 'unavailable
        (herdr-session-app-document-loading slot) nil
        (herdr-session-app-document-last-error slot) reason)
  slot)

(defun herdr-session-app-document-mark-error
    (slot error)
  "Mark SLOT errored by ERROR, retaining raw value and version."
  (herdr-session-app-document--ensure-slot slot)
  (herdr-session-app-document--mark-error slot error))

(defun herdr-session-app-document-request-get
    (slot &optional timeout)
  "Return a typed `doc.get' request descriptor for SLOT."
  (herdr-session-app-document--ensure-slot slot)
  (let* ((machine
          (herdr-session-app-document-machine slot))
         (params
          (append
           (list (cons "name"
                       (herdr-session-app-document-name slot)))
           (when machine
             (list (cons "on" machine))))))
    (list :kind 'doc-get
          :method "doc.get"
          :machine machine
          :machine-id
          (herdr-session-app-document-machine-id slot)
          :name (herdr-session-app-document-name slot)
          :params params
          :timeout timeout
          :expected-version nil)))

(defun herdr-session-app-document-request-set
    (slot value &optional version timeout)
  "Return a typed `doc.set' descriptor for SLOT, VALUE and VERSION.

VERSION defaults to SLOT's cached CAS version."
  (herdr-session-app-document--ensure-slot slot)
  (let* ((machine
          (herdr-session-app-document-machine slot))
         (version
          (or version
              (herdr-session-app-document-version slot)))
         (params
          (append
           (list (cons "name"
                       (herdr-session-app-document-name slot))
                 (cons "value"
                       (if value (copy-tree value t) :null))
                 (cons "version" version))
           (when machine
             (list (cons "on" machine))))))
    (unless (and (integerp version) (>= version 0))
      (signal 'herdr-session-app-document-error
              (list "Document CAS version must be nonnegative"
                    version)))
    (list :kind 'doc-set
          :method "doc.set"
          :machine machine
          :machine-id
          (herdr-session-app-document-machine-id slot)
          :name (herdr-session-app-document-name slot)
          :params params
          :timeout timeout
          :expected-version version
          :value (copy-tree value t))))

(provide 'herdr-session-app-document)

;;; herdr-session-app-document.el ends here
