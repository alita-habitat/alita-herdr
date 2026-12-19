;;; herdr-session-tests.el --- Session coordination tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise Session record identity, document coordination/reconciliation,
;; CAS conflict handling and read-only projection construction.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-session)
(require 'herdr-test-helper)

(defconst herdr-test-session-core-id "core-local-7")

(defun herdr-test-session--terminal
    (address &optional cwd created-ms)
  "Return a minimal real Core Terminal at ADDRESS and CWD."
  `(("address" . ,address)
    ("state" . "live")
    ("pid" . 4242)
    ("cwd" . ,(or cwd "/tmp"))
    ("created_ms" . ,(or created-ms 1000))
    ("identity" . "ghostty 1.2")
    ("title" . "real title")))

(defun herdr-test-session--snapshot (seq &rest terminals)
  "Return a JSON event snapshot at SEQ with TERMINALS."
  `(("seq" . ,seq)
    ("terminals" . ,(vconcat terminals))))

(defun herdr-test-session--new ()
  "Return an isolated Session with a stable Core id."
  (herdr-session-create
   's1 herdr-test-session-core-id "local-host"))

(defun herdr-test-session--fixture (name)
  "Return herdr-app fixture NAME as parsed JSON."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name
      (concat "test/fixtures/herdr-app-" name ".json")
      (herdr-test--project-root)))
    (json-parse-string
     (buffer-substring-no-properties
      (point-min) (point-max))
     :object-type 'alist
     :array-type 'array
     :null-object :null
     :false-object :false)))

(ert-deftest herdr-test-session-record-core-identity-and-port ()
  "Session record keeps stable identity and emits descriptors through its port."
  (let* ((session (herdr-test-session--new))
         (published nil)
         (notification
          (herdr-session-publish-notification
           session 'test-notification '(:value 1)
           'corr '(:connection-generation 1))))
    (herdr-session-set-notification-port
     session
     (lambda (_session descriptor)
       (setq published descriptor)))
    (herdr-session--notify
     session 'test-notification '(:value 2)
     nil '(:connection-generation 1))
    (should (eq (herdr-session-id session) 's1))
    (should (equal herdr-test-session-core-id
                   (herdr-session-core-id session)))
    (should (hash-table-p
             (herdr-session-terminal-registry session)))
    (should (hash-table-p
             (herdr-session-document-slots session)))
    (should (eq (plist-get notification :type)
                'session/notification))
    (should (eq (plist-get notification :source)
                'session))
    (should-not (plist-member notification :event-id))
    (should
     (eq (plist-get
          (plist-get published :payload)
          :notification-type)
         'test-notification))))

(ert-deftest herdr-test-session-document-reconciliation ()
  "Shared references project as bound, dangling and unavailable."
  (let* ((session (herdr-test-session--new))
         (slot
          (herdr-session-register-app-document
           session
           (herdr-session-app-document-create)))
         (single
          (herdr-test-session--fixture
           "single-terminal"))
         (dangling
          (herdr-test-session--fixture "dangling")))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session--snapshot
      1 (herdr-test-session--terminal "t1")))
    (herdr-session-document-get-result
     session slot
     (list (cons "value" single)
           (cons "version" 3)))
    (let* ((projection (herdr-session-project session))
           (references
            (plist-get projection :references))
           (document
            (car (plist-get projection :documents))))
      (should (= 1 (length references)))
      (should (eq (plist-get (car references) :status)
                  'bound))
      (should (= 3 (plist-get document :version)))
      (should (equal
               (herdr-session-terminal-key
                herdr-test-session-core-id "t1")
               (plist-get (car references)
                          :terminal-key))))
    (herdr-session-document-get-result
     session slot
     (list (cons "value" dangling)
           (cons "version" 4)))
    (should
     (eq (plist-get
          (car
           (herdr-session-reconcile-documents session))
          :status)
         'dangling))
    (herdr-session-mark-document-unavailable
     session nil "herdr-app" "offline")
    (should
     (eq (plist-get
          (car
           (herdr-session-reconcile-documents session))
          :status)
         'unavailable))
    (should
     (herdr-session--document-shared-model
      session slot))))

(ert-deftest herdr-test-session-read-ticket-port-removed ()
  "Losing the request port cannot revive a superseded read."
  (let* ((session (herdr-test-session--new))
         (slot (herdr-session-register-app-document session nil "herdr-app")))
    (herdr-session-set-document-request-port session (lambda (&rest _) 1))
    (herdr-session-request-document-get session nil)
    (herdr-session-set-document-request-port session nil)
    (herdr-session-request-document-get session nil nil t)
    (herdr-session--handle-doc-reply
     session '(("id" . 1) ("result" . (("version" . 2) ("value" . :null)))))
    (should (= 0 (herdr-session-app-document-version slot)))
    (should-not (herdr-session-app-document-loading slot))
    (should (eq 'unavailable (herdr-session-app-document-status slot)))))

(ert-deftest herdr-test-session-read-ticket-reentrant-dispatch ()
  "An older dispatch cannot register or fail after a nested replacement."
  (dolist (outcome '(success failure))
    (let* ((session (herdr-test-session--new))
           (slot (herdr-session-register-app-document session nil "herdr-app"))
           (pending (herdr-session-pending-document-requests session))
           (id 0))
      (herdr-session-set-document-request-port
       session (lambda (_ _request)
                 (pcase (cl-incf id)
                   (1 (herdr-session-request-document-get session nil nil t)
                      (if (eq outcome 'failure) (error "obsolete") 1))
                   (n n))))
      (herdr-session-request-document-get session nil)
      (should-not (gethash 1 pending))
      (should (gethash 2 pending))
      (should (herdr-session-app-document-loading slot))
      (should-not (herdr-session-last-error session))
      (herdr-session-request-document-set session nil "herdr-app" '(("spaces" . [])))
      (herdr-session-request-document-get session nil "other")
      (herdr-session-request-document-get session nil nil t)
      (should-not (gethash 2 pending))
      (should (gethash 3 pending))
      (should (gethash 4 pending))
      (should (gethash 5 pending)))))

(ert-deftest herdr-test-session-cas-conflict-requests-fresh-get ()
  "A set conflict remains dirty and emits a fresh get, not a blind retry."
  (let* ((session (herdr-test-session--new))
         (slot
          (herdr-session-register-app-document
           session
           (herdr-session-app-document-create)))
         (requests nil))
    (herdr-session-app-document-apply-get
     slot '(("value" . (("spaces" . [])))
             ("version" . 3)))
    (herdr-session-set-document-request-port
     session
     (lambda (_session request)
       (push request requests)
       200))
    (herdr-session-document-set-result
     session slot
     '(("error"
        ("message" . "document is at version 4")
        ("data" . (("kind" . "conflict"))))))
    (should (eq (herdr-session-app-document-status slot)
                'conflict))
    (should (herdr-session-app-document-dirty slot))
    (should (= 1 (length requests)))
    (should (eq (plist-get (car requests) :kind)
                'doc-get))))

(ert-deftest herdr-test-session-doc-set-success-publishes-fresh-loaded ()
  "A successful doc.set publishes loaded with the new model, not stale state."
  (let* ((session (herdr-test-session--new))
         (slot
          (herdr-session-register-app-document
           session
           (herdr-session-app-document-create)))
         (notifications nil)
         (value
          '(("spaces" .
             [ (("id" . "s1")
                ("name" . "Alpha")
                ("folder" . "/tmp/alpha")
                ("tabs" . [])) ]))))
    (setf (herdr-session-app-document-raw-value slot)
          '(("spaces" . []))
          (herdr-session-app-document-raw-value-present-p slot) t
          (herdr-session-app-document-version slot) 3
          (herdr-session-app-document-status slot) 'ready)
    (herdr-session--parse-document-slot session slot)
    (herdr-session-set-notification-port
     session
     (lambda (_session descriptor)
       (push descriptor notifications)))
    (let* ((request
            (herdr-session-app-document-request-set slot value 3))
           (request-id 77))
      (puthash
       request-id
       (list :slot slot :request request)
       (herdr-session-pending-document-requests session))
      (herdr-session--handle-doc-reply
       session
       (list (cons "id" request-id)
             (cons "result" (list (cons "version" 4))))))
    (should (= 4 (herdr-session-app-document-version slot)))
    (should (eq 'ready (herdr-session-app-document-status slot)))
    (should (equal value
                   (herdr-session-app-document-raw-value slot)))
    (should
     (equal
      '(session-document-loaded)
      (mapcar
       (lambda (descriptor)
         (plist-get (plist-get descriptor :payload)
                    :notification-type))
       notifications)))
    (should
     (equal
      "s1"
      (plist-get
       (car
        (plist-get
         (herdr-session--document-shared-model
          session slot)
         :spaces))
       :id)))))

(ert-deftest herdr-test-session-projection-is-a-copy ()
  "Projection copies Terminal and shared-model data away from Session."
  (let* ((session (herdr-test-session--new))
         (slot
          (herdr-session-register-app-document
           session
           (herdr-session-app-document-create))))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session--snapshot
      1 (herdr-test-session--terminal "t1")))
    (herdr-session-document-get-result
     session slot
     (list
      (cons "value"
            (herdr-test-session--fixture
             "single-terminal"))
      (cons "version" 1)))
    (let* ((projection (herdr-session-project session))
           (entry
            (car (plist-get projection :terminals)))
           (record (plist-get entry :record)))
      (setf (plist-get record :cwd) "/mutated")
      (setf (plist-get
             (car (plist-get projection :documents))
             :version)
            999)
      (should (equal "/tmp"
                     (plist-get
                      (herdr-session-terminal session "t1")
                      :cwd)))
      (should (= 1
                 (herdr-session-app-document-version
                  slot))))))

(ert-deftest herdr-test-session-local-remote-reconciliation ()
  "Remote aliases resolve through permanent machine ids without guessing."
  (let* ((session (herdr-test-session--new))
         (local-slot
          (herdr-session-register-app-document
           session
           (herdr-session-app-document-create)))
         (remote-document
          (herdr-test-session--fixture
           "remote-terminal"))
         remote-slot)
    (herdr-session-register-machine
     session "rohan" "core-remote-9" "remote-host" "connected")
    (setq remote-slot
          (herdr-session-register-app-document
           session "rohan" "herdr-app"))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session--snapshot
      1
      (herdr-test-session--terminal "t1")
      (herdr-test-session--terminal "rohan/t7" "/remote")))
    (herdr-session-document-get-result
     session local-slot
     '(("value" . :null) ("version" . 0)))
    (herdr-session-document-get-result
     session remote-slot
     (list (cons "value" remote-document)
           (cons "version" 2)))
    (should
     (equal
      '(:core-id "core-remote-9" :address "t7")
      (plist-get
       (herdr-session-terminal session "rohan/t7")
       :key)))
    (should (= 2
               (length
                (herdr-session-machines session))))
    (should (equal "core-remote-9"
                   (herdr-session-app-document-machine-id
                    remote-slot)))
    (let* ((references
            (herdr-session-reconcile-documents session))
           (remote-reference
            (cl-find-if
             (lambda (reference)
               (equal
                "pane-remote"
                (plist-get reference :pane-id)))
             references)))
      (should (= 1 (length references)))
      (should (eq (plist-get remote-reference :status)
                  'bound))
      (should
       (equal
        (list :core-id "core-remote-9" :address "t7")
        (plist-get remote-reference :terminal-key))))
    (herdr-session-apply-event
     session
     '(("seq" . 2)
       ("type" . "removed")
       ("terminal" . "rohan/t7")
       ("data" . ())))
    (should-not
     (herdr-session-terminal session "rohan/t7"))
    (should
     (eq (plist-get
          (car
           (herdr-session-reconcile-documents session))
          :status)
         'dangling))
    (herdr-session-mark-document-unavailable
     session "rohan" "herdr-app" "offline")
    (should
     (eq (herdr-session-app-document-status remote-slot)
         'unavailable))
    (should (herdr-session--document-shared-model
             session remote-slot))
    (should
     (eq (herdr-session-app-document-status local-slot)
         'ready))))

(ert-deftest herdr-test-session-machine-fallback-never-uses-alias-as-id ()
  "An alias without a permanent id yields unavailable rather than guessed identity."
  (let* ((session (herdr-test-session--new))
         (slot
          (herdr-session-register-app-document
           session "unknown-route" "herdr-app")))
    (herdr-session-register-machine
     session "unknown-route" nil "unknown-host" "unreachable")
    (herdr-session-document-get-result
     session slot
     (list
      (cons "value"
            (herdr-test-session--fixture "remote-terminal"))
      (cons "version" 1)))
    (should-not
     (herdr-session-app-document-machine-id slot))
    (let ((reference
           (car
            (herdr-session-reconcile-documents session))))
      (should (eq (plist-get reference :status)
                  'unavailable))
      (should-not (plist-get reference :terminal-key)))))

(ert-deftest herdr-test-session-machine-availability-document-recovery ()
  "Machine transitions preserve models and drive loading/get/ready recovery."
  (let* ((session (herdr-test-session--new))
         (slot
          (progn
            (herdr-session-register-machine
             session "rohan" "core-rohan-9" "rohan-host"
             "connected")
            (herdr-session-register-app-document
             session "rohan" "herdr-app")))
         (remote-document
          (herdr-test-session--fixture "remote-terminal"))
         (requests nil)
         (notifications nil)
         (next-id 50))
    (herdr-session-apply-snapshot
     session
     (herdr-test-session--snapshot
      1
      (herdr-test-session--terminal "rohan/t7" "/remote")))
    (herdr-session-set-notification-port
     session
     (lambda (_session descriptor)
       (push descriptor notifications)))
    (herdr-session-set-document-request-port
     session
     (lambda (_session request)
       (push request requests)
       (prog1 next-id
         (setq next-id (1+ next-id)))))
    (herdr-session-document-get-result
     session slot
     (list (cons "value" remote-document)
           (cons "version" 3)))
    (setq requests nil notifications nil)
    (let ((offline
           '(("machines" .
              [(("name" . "rohan")
                ("id" . "core-rohan-9")
                ("host" . "rohan-host")
                ("state" . "disconnected")
                ("why" . "ssh timeout")
                ("since_ms" . 123456))]))))
      (herdr-session--refresh-machines-from-result
       session offline)
      (let ((route (herdr-session-machine session "rohan")))
        (should (eq (plist-get route :state) 'unavailable))
        (should (equal (plist-get route :alias) "rohan"))
        (should (equal (plist-get route :core-id)
                       "core-rohan-9"))
        (should (equal (plist-get route :name)
                       "rohan-host"))
        (should (equal (plist-get route :reason)
                       "ssh timeout"))
        (should (= (plist-get route :since-ms) 123456)))
      (should (eq (herdr-session-app-document-status slot)
                  'unavailable))
      (should (herdr-session--document-shared-model session slot))
      (should-not requests)
      (should
       (eq (plist-get
            (car (herdr-session-reconcile-documents session))
            :status)
           'unavailable))
      (let ((count (length notifications)))
        (herdr-session--refresh-machines-from-result
         session offline)
        (should (= count (length notifications)))
        (should-not requests))
      (let ((reason-only
             '(("machines" .
                [(("name" . "rohan")
                  ("id" . "core-rohan-9")
                  ("host" . "rohan-host")
                  ("state" . "disconnected")
                  ("why" . "login required")
                  ("since_ms" . 123456))]))))
        (let ((count (length notifications)))
          (herdr-session--refresh-machines-from-result
           session reason-only)
          (should (= count (length notifications)))
          (should-not requests)
          (should (equal "login required"
                         (plist-get
                          (herdr-session-machine session "rohan")
                          :reason))))))
    (let ((online
           '(("machines" .
              [(("name" . "rohan")
                ("id" . "core-rohan-9")
                ("host" . "rohan-host")
                ("state" . "connected")
                ("why" . :null)
                ("since_ms" . :null))]))))
      (herdr-session--refresh-machines-from-result
       session online)
      (should (herdr-session-machine-available-p
               session "rohan"))
      (should (eq (herdr-session-app-document-status slot)
                  'loading))
      (should (= 1 (length requests)))
      (should (equal (plist-get (car requests) :machine)
                     "rohan")))
    (herdr-session--handle-doc-reply
     session
     (list (cons "id" 50)
           (cons
            "result"
            (list (cons "value" remote-document)
                  (cons "version" 4)))))
    (should (eq (herdr-session-app-document-status slot) 'ready))
    (should (= 4 (herdr-session-app-document-version slot)))
    (should
     (eq (plist-get
          (car (herdr-session-reconcile-documents session))
          :status)
         'bound))
    (let ((request-count (length requests))
          (new-cycle
           '(("machines" .
              [(("name" . "rohan")
                ("id" . "core-rohan-9")
                ("host" . "rohan-host")
                ("state" . "connected")
                ("why" . :null)
                ("since_ms" . 777))]))))
      (herdr-session--refresh-machines-from-result
       session new-cycle)
      (should (= (1+ request-count) (length requests)))
      (should (eq (herdr-session-app-document-status slot)
                  'loading)))))

(ert-deftest herdr-test-session-machine-order-is-not-a-cycle ()
  "Machine list ordering does not trigger reads or notifications."
  (let* ((session (herdr-test-session--new))
         (a-slot
          (progn
            (herdr-session-register-machine
             session "a" "core-a" "host-a" "connected")
            (herdr-session-register-app-document
             session "a" "herdr-app")))
         (b-slot
          (progn
            (herdr-session-register-machine
             session "b" "core-b" "host-b" "connected")
            (herdr-session-register-app-document
             session "b" "herdr-app")))
         (requests 0)
         (notifications 0)
         (view-a
          '("name" . "a"))
         (view-b
          '("name" . "b")))
    (setf view-a
          '(("name" . "a")
            ("id" . "core-a")
            ("host" . "host-a")
            ("state" . "connected")
            ("since_ms" . :null))
          view-b
          '(("name" . "b")
            ("id" . "core-b")
            ("host" . "host-b")
            ("state" . "connected")
            ("since_ms" . :null)))
    (herdr-session-document-get-result
     session a-slot
     '(("value" . (("spaces" . [])))
       ("version" . 1)))
    (herdr-session-document-get-result
     session b-slot
     '(("value" . (("spaces" . [])))
       ("version" . 1)))
    (herdr-session-set-document-request-port
     session
     (lambda (_session _request)
       (setq requests (1+ requests))
       99))
    (herdr-session-set-notification-port
     session
     (lambda (_session _descriptor)
       (setq notifications (1+ notifications))))
    (herdr-session--refresh-machines-from-result
     session
     (list (cons "machines" (vector view-b view-a))))
    (should (= 0 requests))
    (should (= 0 notifications))
    (herdr-session--refresh-machines-from-result
     session
     (list (cons "machines" (vector view-a view-b))))
    (should (= 0 requests))
    (should (= 0 notifications))
    (should
     (equal '("a" "b")
            (delq nil
                  (mapcar
                   (lambda (route) (plist-get route :alias))
                   (herdr-session-machines session)))))))

(ert-deftest herdr-test-session-machine-failure-and-missing-alias-retain-state ()
  "Machine-list failure is passive; omission preserves id/model but marks down."
  (let* ((session (herdr-test-session--new))
         (slot
          (progn
            (herdr-session-register-machine
             session "rohan" "core-rohan-9" "rohan-host"
             "connected")
            (herdr-session-register-app-document
             session "rohan" "herdr-app")))
         (requests 0)
         (document
          (herdr-test-session--fixture "remote-terminal")))
    (herdr-session-set-document-request-port
     session
     (lambda (_session _request)
       (setq requests (1+ requests))
       70))
    (herdr-session-document-get-result
     session slot
     (list (cons "value" document)
           (cons "version" 2)))
    (setq requests 0)
    (herdr-session-machine-list-failure
     session '(error "machine list unavailable"))
    (should (eq (plist-get
                 (herdr-session-machine session "rohan")
                 :state)
                'available))
    (should (eq (herdr-session-app-document-status slot) 'ready))
    (should (= 0 requests))
    (should-error
     (herdr-session--refresh-machines-from-result
      session '(("terminals" . [])))
     :type 'herdr-session-error)
    (should (eq (plist-get
                 (herdr-session-machine session "rohan")
                 :state)
                'available))
    (herdr-session--refresh-machines-from-result
     session '(("machines" . [])))
    (let ((route (herdr-session-machine session "rohan")))
      (should (equal (plist-get route :core-id)
                     "core-rohan-9"))
      (should (eq (plist-get route :state) 'unavailable))
      (should (equal (plist-get route :reason)
                     "machine missing from machine.list")))
    (should (eq (herdr-session-app-document-status slot)
                'unavailable))
    (should (herdr-session--document-shared-model session slot))
    (should (= 0 requests))))

(ert-deftest herdr-test-session-late-document-result-stays-unavailable ()
  "A late successful get retains raw/model but cannot overwrite unavailability."
  (let* ((session (herdr-test-session--new))
         (slot
          (progn
            (herdr-session-register-machine
             session "rohan" "core-rohan-9" "rohan-host"
             "connected")
            (herdr-session-register-app-document
             session "rohan" "herdr-app")))
         (old-document
          '(("spaces" . []) ("marker" . "old")))
         (new-document
          '(("spaces" . []) ("marker" . "late"))))
    (herdr-session-document-get-result
     session slot
     (list (cons "value" old-document)
           (cons "version" 1)))
    (herdr-session--refresh-machines-from-result
     session
     '(("machines" .
        [(("name" . "rohan")
          ("id" . "core-rohan-9")
          ("host" . "rohan-host")
          ("state" . "unreachable")
          ("why" . "offline")
          ("since_ms" . 99))])))
    (herdr-session-document-get-result
     session slot
     (list (cons "value" new-document)
           (cons "version" 2)))
    (should (eq (herdr-session-app-document-status slot)
                'unavailable))
    (should (= 2 (herdr-session-app-document-version slot)))
    (should (equal "late"
                   (cdr
                    (assoc-string
                     "marker"
                     (herdr-session-app-document-raw-value
                      slot)))))
    (should (equal "late"
                   (cdr
                    (assoc-string
                     "marker"
                     (plist-get
                      (herdr-session--document-shared-model
                       session slot)
                      :raw-value)))))))

;;; herdr-session-tests.el ends here
