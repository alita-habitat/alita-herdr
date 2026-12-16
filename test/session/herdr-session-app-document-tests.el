;;; herdr-session-app-document-tests.el --- App document slot tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the pure app-document cache, availability and CAS state machine.

;;; Code:

(require 'ert)
(require 'herdr-session-app-document)

(ert-deftest herdr-test-app-document-ready-null-is-not-unavailable ()
  "A successful null read has ready status and a cached nil value."
  (let* ((slot (herdr-session-app-document-create :name "herdr-app"))
         (slot
          (herdr-session-app-document-apply-get
           slot
           '(("value" . :null)
             ("version" . 0)))))
    (should (eq (herdr-session-app-document-status slot) 'ready))
    (should (herdr-session-app-document-raw-value-present-p slot))
    (should-not (herdr-session-app-document-raw-value slot))
    (should (= 0 (herdr-session-app-document-version slot)))
    (should-not (herdr-session-app-document-dirty slot))
    (herdr-session-app-document-mark-unavailable slot "offline")
    (should (eq (herdr-session-app-document-status slot) 'unavailable))
    (should (herdr-session-app-document-raw-value-present-p slot))
    (should-not (herdr-session-app-document-raw-value slot))
    (should (equal "offline"
                   (herdr-session-app-document-last-error slot)))))

(ert-deftest herdr-test-app-document-get-version-and-raw-value ()
  "A read replaces the cached raw value and CAS version together."
  (let* ((slot
          (herdr-session-app-document-create
           :machine "remote"
           :machine-id "core-remote"))
         (value '(("spaces" . [])))
         (slot
          (herdr-session-app-document-apply-get
           slot
           `(("value" . ,value)
             ("version" . 9)))))
    (should (eq (herdr-session-app-document-status slot) 'ready))
    (should (equal value
                   (herdr-session-app-document-raw-value slot)))
    (should (= 9 (herdr-session-app-document-version slot)))
    (should (equal "remote"
                   (herdr-session-app-document-machine slot)))
    (should (equal "core-remote"
                   (herdr-session-app-document-machine-id slot)))))

(ert-deftest herdr-test-app-document-dirty-keeps-last-value ()
  "Document events dirty a ready slot without erasing its last value."
  (let* ((slot
          (herdr-session-app-document-create)
          )
         (slot
          (herdr-session-app-document-apply-get
           slot
           '(("value" . (("spaces" . [])))
             ("version" . 4)))))
    (herdr-session-app-document-mark-dirty slot 6)
    (should (herdr-session-app-document-dirty slot))
    (should (eq (herdr-session-app-document-status slot) 'ready))
    (should (= 4 (herdr-session-app-document-version slot)))
    (should (= 6
               (herdr-session-app-document-last-event-version
                slot)))
    (should
     (herdr-session-app-document-raw-value-present-p slot))))

(ert-deftest herdr-test-app-document-set-success-and-conflict ()
  "Successful writes advance CAS; conflicts remain dirty and preserve data."
  (let* ((slot
          (herdr-session-app-document-create))
         (slot
          (herdr-session-app-document-apply-set
           slot '(("version" . 2)) 2)))
    (should (eq (herdr-session-app-document-status slot) 'ready))
    (should (= 2 (herdr-session-app-document-version slot)))
    (herdr-session-app-document-apply-set
     slot
     '(("error"
        ("message" . "document is at version 3")
        ("data" . (("kind" . "conflict"))))))
    (should (eq (herdr-session-app-document-status slot) 'conflict))
    (should (herdr-session-app-document-dirty slot))
    (should (= 2 (herdr-session-app-document-version slot)))
    (should
     (herdr-session-app-document-last-error slot))))

(ert-deftest herdr-test-app-document-typed-requests-use-current-version ()
  "Get and set descriptors carry typed metadata and the current CAS version."
  (let* ((slot
          (herdr-session-app-document-create
           :machine "remote"
           :name "herdr-app"))
         (slot
          (herdr-session-app-document-apply-get
           slot
           '(("value" . :null)
             ("version" . 7))))
         (get
          (herdr-session-app-document-request-get slot))
         (set
          (herdr-session-app-document-request-set
           slot '(("spaces" . [])))))
    (should (eq (plist-get get :kind) 'doc-get))
    (should (equal "doc.get" (plist-get get :method)))
    (should (equal "remote"
                   (cdr (assoc-string
                         "on" (plist-get get :params)))))
    (should (eq (plist-get set :kind) 'doc-set))
    (should (= 7 (plist-get set :expected-version)))
    (should (= 7
               (cdr (assoc-string
                     "version" (plist-get set :params)))))))

;;; herdr-session-app-document-tests.el ends here
