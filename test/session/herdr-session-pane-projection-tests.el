;;; herdr-session-pane-projection-tests.el --- Session Pane projection tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Freeze the pure Session Pane projection contract: stable keys, document
;; order, nested Pane trees, Stack active children, hidden/floating retention,
;; exact Terminal binding status, Agent paths, counts, lookups and unknown
;; field preservation.  The projection must stay read-only.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-session)
(require 'herdr-session-pane-projection)
(require 'herdr-session-shared-model)
(require 'herdr-session-terminal)
(require 'herdr-test-helper)

(defconst herdr-test-pane--machine-id "core-pane-test")

(defun herdr-test-pane--document
    (json &optional machine-id status)
  "Return a Session document plist around normalized JSON."
  (list :machine-id (or machine-id herdr-test-pane--machine-id)
        :name "herdr-app"
        :status (or status 'ready)
        :version 1
        :shared-model
        (herdr-session-shared-model-normalize json)))

(defun herdr-test-pane--terminal
    (address &optional state availability status)
  "Return a minimal exact Terminal record at ADDRESS.
STATE defaults to live, AVAILABILITY to available and STATUS to nil, so
the record only produces an Agent when STATUS is a status word."
  (let ((state (or state 'live)))
    (list :key
          (herdr-session-terminal-key
           herdr-test-pane--machine-id address)
          :core-id herdr-test-pane--machine-id
          :address address
          :unqualified-address address
          :name (format "terminal-%s" address)
          :state state
          :availability (or availability 'available)
          :status status
          :title (format "title-%s" address)
          :cwd (format "/tmp/%s" address)
          :raw (list (cons "address" address)
                     (cons "state" (symbol-name state))))))

(defun herdr-test-pane--build (json &optional terminals agents)
  "Build a projection for JSON with TERMINALS and optional AGENTS."
  (herdr-session-pane-projection-build
   (list (herdr-test-pane--document json))
   terminals agents))

(defun herdr-test-pane--space (projection &optional index)
  "Return PROJECTION's space at INDEX."
  (nth (or index 0) (plist-get projection :spaces)))

(defun herdr-test-pane--tab (space &optional index)
  "Return SPACE's Tab at INDEX."
  (nth (or index 0) (plist-get space :tabs)))

(defun herdr-test-pane--pane (tab pane-id)
  "Return TAB's Pane named PANE-ID."
  (cl-find-if
   (lambda (pane)
     (equal pane-id (plist-get pane :pane-id)))
   (plist-get tab :panes)))

(defun herdr-test-pane--pane-ids (panes)
  "Return PANES' Pane ids in order."
  (mapcar (lambda (pane) (plist-get pane :pane-id)) panes))

(defun herdr-test-pane--display-ids (tab)
  "Return TAB's display Pane ids in order."
  (herdr-test-pane--pane-ids (plist-get tab :display-panes)))

(defun herdr-test-pane--pane-key (pane-id)
  "Return a stable Pane key for PANE-ID in the default fixture scope."
  (herdr-session-pane-projection-pane-key
   herdr-test-pane--machine-id "space-a" "tab-a" pane-id))

;;;; Stable keys and simple trees

(ert-deftest herdr-test-pane-projection-single-block-tree ()
  "One block is one Pane with machine-scoped stable keys."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
            "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
            "\"name\":\"main\",\"root\":{\"id\":\"tab-a\","
            "\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t1\"}}}]}]}")))
         (space (herdr-test-pane--space projection))
         (tab (herdr-test-pane--tab space))
         (pane (car (plist-get tab :panes))))
    (should (= 1 (length (plist-get projection :spaces))))
    (should
     (equal (list :machine-id herdr-test-pane--machine-id
                  :space-id "space-a")
            (plist-get space :space-key)))
    (should
     (equal (list :machine-id herdr-test-pane--machine-id
                  :space-id "space-a" :tab-id "tab-a")
            (plist-get tab :tab-key)))
    (should
     (equal (list :machine-id herdr-test-pane--machine-id
                  :space-id "space-a" :tab-id "tab-a"
                  :pane-id "tab-a")
            (plist-get pane :pane-key)))
    (should (equal (plist-get (plist-get tab :root) :node-id)
                   (plist-get pane :pane-id)))
    (should (= 1 (plist-get space :tab-count)))
    (should (= 1 (plist-get tab :pane-count)))
    (should (= 1 (plist-get tab :terminal-count)))
    (should (plist-get pane :display-p))
    (should (eq (plist-get pane :binding-status) 'dangling))
    (should (= 1 (length (plist-get tab :display-panes))))))

(ert-deftest herdr-test-pane-projection-three-pane-row-order ()
  "A three-leaf row keeps document order, child sizes and counts."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
            "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
            "\"name\":\"main\",\"root\":{\"id\":\"root\","
            "\"type\":\"row\",\"children\":["
            "{\"id\":\"p1\",\"type\":\"block\",\"size\":"
            "{\"weight\":1},\"content\":{\"terminal\":\"t1\"}},"
            "{\"id\":\"p2\",\"type\":\"block\",\"size\":"
            "{\"weight\":2},\"content\":{\"terminal\":\"t2\"}},"
            "{\"id\":\"p3\",\"type\":\"block\",\"size\":"
            "{\"weight\":3},\"content\":{\"mod\":\"notes\"}}]}}]}]}")))
         (tab
          (herdr-test-pane--tab
           (herdr-test-pane--space projection)))
         (root (plist-get tab :root)))
    (should (eq (plist-get root :type) 'row))
    (should (equal '("p1" "p2" "p3")
                   (mapcar (lambda (child)
                             (plist-get child :node-id))
                           (plist-get root :children))))
    (should (equal '("p1" "p2" "p3")
                   (herdr-test-pane--pane-ids
                    (plist-get tab :panes))))
    (should (equal '("p1" "p2" "p3")
                   (herdr-test-pane--display-ids tab)))
    (should (= 3 (plist-get tab :pane-count)))
    (should (= 2 (plist-get tab :terminal-count)))
    (should
     (= 1
        (cdr (assoc-string
              "weight"
              (plist-get (car (plist-get root :children)) :size)))))
    (should (= 0 (plist-get tab :agent-count)))))

(ert-deftest herdr-test-pane-projection-four-pane-nested-row-column ()
  "Nested row/column containers retain hierarchy and depth-first order."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
            "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
            "\"name\":\"main\",\"root\":{\"id\":\"root\","
            "\"type\":\"row\",\"children\":["
            "{\"id\":\"left\",\"type\":\"column\",\"children\":["
            "{\"id\":\"p1\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t1\"}},"
            "{\"id\":\"p2\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t2\"}}]},"
            "{\"id\":\"right\",\"type\":\"column\",\"children\":["
            "{\"id\":\"p3\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t3\"}},"
            "{\"id\":\"p4\",\"type\":\"block\",\"content\":"
            "{\"mod\":\"notes\"}}]}]}}]}]}")))
         (tab
          (herdr-test-pane--tab
           (herdr-test-pane--space projection)))
         (root (plist-get tab :root))
         (left (car (plist-get root :children)))
         (right (cadr (plist-get root :children))))
    (should (eq (plist-get root :type) 'row))
    (should (eq (plist-get left :type) 'column))
    (should (eq (plist-get right :type) 'column))
    (should (= 2 (length (plist-get left :children))))
    (should (= 2 (length (plist-get right :children))))
    (should (equal '("p1" "p2" "p3" "p4")
                   (herdr-test-pane--pane-ids
                    (plist-get tab :panes))))
    (should (equal '("p1" "p2" "p3" "p4")
                   (herdr-test-pane--display-ids tab)))
    (should (= 4 (plist-get tab :pane-count)))
    (should (= 3 (plist-get tab :terminal-count)))))

;;;; Stack

(ert-deftest herdr-test-pane-projection-stack-active-child-is-display-leaf ()
  "A Stack displays only its shared active child, retaining all children."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
            "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
            "\"name\":\"main\",\"root\":{\"id\":\"root\","
            "\"type\":\"stack\",\"active\":\"p2\",\"children\":["
            "{\"id\":\"p1\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t1\"}},"
            "{\"id\":\"p2\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t2\"}},"
            "{\"id\":\"p3\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t3\"}}]}}]}]}")))
         (tab
          (herdr-test-pane--tab
           (herdr-test-pane--space projection)))
         (root (plist-get tab :root)))
    (should (eq (plist-get root :type) 'stack))
    (should (equal "p2" (plist-get root :active)))
    (should (equal "p2" (plist-get root :active-child-id)))
    (should (equal '("p1" "p2" "p3")
                   (herdr-test-pane--pane-ids
                    (plist-get tab :panes))))
    (should (equal '("p2") (herdr-test-pane--display-ids tab)))
    (should-not (plist-get (herdr-test-pane--pane tab "p1")
                           :display-p))
    (should (plist-get (herdr-test-pane--pane tab "p2") :display-p))
    (should-not (plist-get (herdr-test-pane--pane tab "p3")
                           :display-p))))

(ert-deftest herdr-test-pane-projection-stack-falls-back-to-first-visible ()
  "Missing, stale or hidden Stack active markers show the first visible child."
  (dolist (case
           (list
            (list
             "no-active"
             (concat
              "{\"id\":\"root\",\"type\":\"stack\",\"children\":["
              "{\"id\":\"p1\",\"type\":\"block\","
              "\"content\":{\"terminal\":\"t1\"}},"
              "{\"id\":\"p2\",\"type\":\"block\","
              "\"content\":{\"terminal\":\"t2\"}}]}")
             "p1"
             2)
            (list
             "stale-active"
             (concat
              "{\"id\":\"root\",\"type\":\"stack\","
              "\"active\":\"gone\",\"children\":["
              "{\"id\":\"p1\",\"type\":\"block\","
              "\"content\":{\"terminal\":\"t1\"}},"
              "{\"id\":\"p2\",\"type\":\"block\","
              "\"content\":{\"terminal\":\"t2\"}}]}")
             "p1"
             2)
            (list
             "hidden-active"
             (concat
              "{\"id\":\"root\",\"type\":\"stack\","
              "\"active\":\"p3\",\"children\":["
              "{\"id\":\"p1\",\"type\":\"block\","
              "\"hidden\":true,\"content\":{\"terminal\":\"t1\"}},"
              "{\"id\":\"p2\",\"type\":\"block\","
              "\"content\":{\"terminal\":\"t2\"}},"
              "{\"id\":\"p3\",\"type\":\"block\","
              "\"hidden\":true,\"content\":"
              "{\"terminal\":\"t3\"}}]}")
             "p2"
             3)))
    (let* ((root-json (nth 1 case))
           (expected (nth 2 case))
           (expected-count (nth 3 case))
           (projection
            (herdr-test-pane--build
             (concat
              "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
              "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
              "\"name\":\"main\",\"root\":" root-json "}]}]}")))
           (tab
            (herdr-test-pane--tab
             (herdr-test-pane--space projection))))
      (should (equal (list expected)
                     (herdr-test-pane--display-ids tab)))
      (should (equal expected
                     (plist-get (plist-get tab :root)
                                :active-child-id)))
      (should (= expected-count
                 (length (plist-get tab :panes)))))))

;;;; Hidden and floating Panes

(ert-deftest herdr-test-pane-projection-hidden-and-floating-retained ()
  "Hidden subtrees and floating blocks stay addressable but not displayed."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
            "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
            "\"name\":\"main\",\"root\":{\"id\":\"root\","
            "\"type\":\"row\",\"children\":["
            "{\"id\":\"hidden\",\"type\":\"column\",\"hidden\":true,"
            "\"children\":["
            "{\"id\":\"h1\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t1\"}},"
            "{\"id\":\"h2\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t2\"}}]},"
            "{\"id\":\"p3\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t3\"}}],"
            "\"floating\":["
            "{\"id\":\"f1\",\"content\":{\"terminal\":\"t4\"},"
            "\"edge\":\"left\"},"
            "{\"id\":\"f2\",\"content\":{\"mod\":\"notes\"},"
            "\"edge\":\"right\"}]}}]}]}")
           (list (herdr-test-pane--terminal "t1")
                 (herdr-test-pane--terminal "t2")
                 (herdr-test-pane--terminal "t3")
                 (herdr-test-pane--terminal "t4"))))
         (tab
          (herdr-test-pane--tab
           (herdr-test-pane--space projection)))
         (root (plist-get tab :root))
         (floating (plist-get root :floating)))
    (should (equal '("h1" "h2" "p3" "f1" "f2")
                   (herdr-test-pane--pane-ids
                    (plist-get tab :panes))))
    (should (equal '("p3") (herdr-test-pane--display-ids tab)))
    (should (= 5 (plist-get tab :pane-count)))
    (should (= 4 (plist-get tab :terminal-count)))
    (should-not (plist-get (herdr-test-pane--pane tab "h1")
                           :display-p))
    (should-not (plist-get (herdr-test-pane--pane tab "f1")
                           :display-p))
    (should (plist-get (herdr-test-pane--pane tab "f1")
                       :floating-p))
    (should (eq (plist-get (herdr-test-pane--pane tab "f1")
                           :binding-status)
                'bound))
    (should (= 2 (length floating)))
    (should (equal "left" (plist-get (car floating) :edge)))
    (should (equal "right" (plist-get (cadr floating) :edge)))))

;;;; Terminal binding status

(ert-deftest herdr-test-pane-projection-terminal-binding-statuses ()
  "Missing, dangling, ended, lost and bound Terminal references differ."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
            "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
            "\"name\":\"main\",\"root\":{\"id\":\"root\","
            "\"type\":\"row\",\"children\":["
            "{\"id\":\"bound\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t1\"}},"
            "{\"id\":\"dangling\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t2\"}},"
            "{\"id\":\"ended\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t3\"}},"
            "{\"id\":\"missing\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"\"}},"
            "{\"id\":\"lost\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t4\"}}]}}]}]}")
           (list (herdr-test-pane--terminal "t1")
                 (herdr-test-pane--terminal "t3" 'finished nil nil)
                 (herdr-test-pane--terminal "t4" 'live 'lost))))
         (tab
          (herdr-test-pane--tab
           (herdr-test-pane--space projection)))
         (bound (herdr-test-pane--pane tab "bound"))
         (dangling (herdr-test-pane--pane tab "dangling"))
         (ended (herdr-test-pane--pane tab "ended"))
         (missing (herdr-test-pane--pane tab "missing"))
         (lost (herdr-test-pane--pane tab "lost")))
    (should (eq (plist-get bound :binding-status) 'bound))
    (should (plist-get bound :live-p))
    (should-not (plist-get bound :placeholder-p))
    (should (eq (plist-get dangling :binding-status) 'dangling))
    (should-not (plist-get dangling :terminal-facts))
    (should (plist-get dangling :placeholder-p))
    (should (eq (plist-get ended :binding-status) 'ended))
    (should (eq (plist-get ended :terminal-state) 'finished))
    (should (plist-get ended :ended-p))
    (should (plist-get ended :placeholder-p))
    (should (eq (plist-get missing :binding-status) 'missing))
    (should-not (plist-get missing :terminal-key))
    (should (plist-get missing :placeholder-p))
    (should (eq (plist-get lost :binding-status) 'bound))
    (should (eq (plist-get lost :terminal-availability) 'lost))
    (should (plist-get lost :lost-p))
    (should (plist-get lost :placeholder-p))
    (should (= 5 (plist-get tab :terminal-count)))))

(ert-deftest herdr-test-pane-projection-qualified-terminal-address-binds ()
  "A qualified Terminal address resolves against the unqualified stable key."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
            "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
            "\"name\":\"main\",\"root\":{\"id\":\"root\","
            "\"type\":\"block\",\"content\":{\"terminal\":\""
            herdr-test-pane--machine-id "/t1\"}}}]}]}")
           (list (herdr-test-pane--terminal "t1"))))
         (pane
          (herdr-test-pane--pane
           (herdr-test-pane--tab
            (herdr-test-pane--space projection))
           "root")))
    (should (eq (plist-get pane :binding-status) 'bound))
    (should (equal
             (herdr-session-terminal-key
              herdr-test-pane--machine-id "t1")
             (plist-get pane :terminal-key)))))

;;;; Non-terminal placeholders

(ert-deftest herdr-test-pane-projection-nonterminal-placeholders ()
  "Mod, context and Agent Panes keep type, original key and placeholder."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
            "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
            "\"name\":\"main\",\"root\":{\"id\":\"root\","
            "\"type\":\"row\",\"children\":["
            "{\"id\":\"mod-pane\",\"type\":\"block\",\"content\":"
            "{\"mod\":\"notes\",\"props\":{\"theme\":\"dark\"}}},"
            "{\"id\":\"context-pane\",\"type\":\"block\",\"content\":"
            "{\"tab\":\"active\",\"pane\":\"focused\"}},"
            "{\"id\":\"agent-pane\",\"type\":\"block\",\"content\":"
            "{\"agent\":\"focused\"}}]}}]}]}")))
         (tab
          (herdr-test-pane--tab
           (herdr-test-pane--space projection)))
         (mod-pane (herdr-test-pane--pane tab "mod-pane"))
         (context-pane (herdr-test-pane--pane tab "context-pane"))
         (agent-pane (herdr-test-pane--pane tab "agent-pane")))
    (should (eq (plist-get mod-pane :content-type) 'mod))
    (should (equal "notes" (plist-get mod-pane :mod)))
    (should (equal "dark"
                   (cdr (assoc-string "theme"
                                      (plist-get mod-pane :props)))))
    (should (eq (plist-get context-pane :content-type) 'context))
    (should (equal "active" (plist-get context-pane :context-tab)))
    (should (equal "focused"
                   (plist-get context-pane :context-pane)))
    (should (eq (plist-get agent-pane :content-type) 'agent))
    (should (equal "focused" (plist-get agent-pane :agent)))
    (dolist (pane (list mod-pane context-pane agent-pane))
      (should (plist-get pane :placeholder-p))
      (should-not (plist-get pane :terminal-key))
      (should (herdr-session-pane-projection-pane-key-p
               (plist-get pane :pane-key))))
    (should (= 3 (plist-get tab :pane-count)))
    (should (= 0 (plist-get tab :terminal-count)))
    (should (= 0 (plist-get tab :agent-count)))))

;;;; Multiple documents, Spaces and Tabs

(ert-deftest herdr-test-pane-projection-multiple-spaces-tabs-and-machines ()
  "Document order and machine-scoped keys survive multiple Spaces/Tabs."
  (let* ((first
          (herdr-test-pane--document
           (concat
            "{\"spaces\":["
            "{\"id\":\"s1\",\"name\":\"one-s1\",\"folder\":\"/1\","
            "\"tabs\":[{\"id\":\"t1\",\"name\":\"one-tab\","
            "\"root\":{\"id\":\"r1\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t1\"}}},"
            "{\"id\":\"t2\",\"name\":\"two-tab\",\"root\":"
            "{\"id\":\"r2\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t2\"}}}]},"
            "{\"id\":\"s2\",\"name\":\"one-s2\",\"folder\":\"/2\","
            "\"tabs\":[{\"id\":\"t3\",\"name\":\"three-tab\","
            "\"root\":{\"id\":\"r3\",\"type\":\"block\",\"content\":"
            "{\"mod\":\"notes\"}}}]}]}")
           "machine-one"))
         (second
          (herdr-test-pane--document
           "{\"spaces\":[{\"id\":\"s1\",\"name\":\"two-s1\",\"folder\":\"/3\",\"tabs\":[{\"id\":\"t1\",\"name\":\"other-tab\",\"root\":{\"id\":\"r1\",\"type\":\"block\",\"content\":{\"terminal\":\"t1\"}}}]}]}"
           "machine-two"))
         (projection
          (herdr-session-pane-projection-build
           (list first second) nil))
         (spaces (plist-get projection :spaces)))
    (should (equal '("one-s1" "one-s2" "two-s1")
                   (mapcar (lambda (space)
                             (plist-get space :name))
                           spaces)))
    (should (equal '("one-tab" "two-tab")
                   (mapcar (lambda (tab)
                             (plist-get tab :name))
                           (plist-get (nth 0 spaces) :tabs))))
    (should (equal (list :machine-id "machine-one" :space-id "s1")
                   (plist-get (nth 0 spaces) :space-key)))
    (should (equal (list :machine-id "machine-two" :space-id "s1")
                   (plist-get (nth 2 spaces) :space-key)))
    (should-not
     (equal (plist-get (nth 0 spaces) :space-key)
            (plist-get (nth 2 spaces) :space-key)))
    (should
     (equal "two-s1"
            (plist-get
             (herdr-session-pane-projection-space
              projection
              (herdr-session-pane-projection-space-key
               "machine-two" "s1"))
             :name)))
    (should
     (equal "other-tab"
            (plist-get
             (herdr-session-pane-projection-tab
              projection
              (herdr-session-pane-projection-tab-key
               "machine-two" "s1" "t1"))
             :name)))
    (should
     (equal "one-tab"
            (plist-get
             (herdr-session-pane-projection-tab
              projection
              (herdr-session-pane-projection-tab-key
               "machine-one" "s1" "t1"))
             :name)))))

(ert-deftest herdr-test-pane-projection-stable-key-validation ()
  "Key constructors reject empty scopes and predicates reject bare ids."
  (should-not (herdr-session-pane-projection-space-key-p "s1"))
  (should-not (herdr-session-pane-projection-tab-key-p
               '(:machine-id "m" :space-id "s")))
  (should-not (herdr-session-pane-projection-pane-key-p
               '(:machine-id "m" :space-id "s" :tab-id "t")))
  (should-error
   (herdr-session-pane-projection-space-key "" "s")
   :type 'herdr-session-pane-projection-error)
  (should-error
   (herdr-session-pane-projection-tab-key "m" "" "t")
   :type 'herdr-session-pane-projection-error)
  (should-error
   (herdr-session-pane-projection-pane-key "m" "s" "t" "")
   :type 'herdr-session-pane-projection-error)
  (should
   (herdr-session-pane-projection-pane-key-p
    (herdr-session-pane-projection-pane-key "m" "s" "t" "p"))))

;;;; Lookups

(ert-deftest herdr-test-pane-projection-active-tab-lookup-and-fallback ()
  "Active Tab lookup accepts only the same Space and falls back to Tab one."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
            "\"folder\":\"/a\",\"tabs\":["
            "{\"id\":\"t1\",\"name\":\"one\",\"root\":{\"id\":\"r1\","
            "\"type\":\"block\",\"content\":{\"mod\":\"notes\"}}},"
            "{\"id\":\"t2\",\"name\":\"two\",\"root\":{\"id\":\"r2\","
            "\"type\":\"block\",\"content\":{\"mod\":\"notes\"}}}]}]}")))
         (space-key
          (herdr-session-pane-projection-space-key
           herdr-test-pane--machine-id "space-a"))
         (t1
          (herdr-session-pane-projection-tab-key
           herdr-test-pane--machine-id "space-a" "t1"))
         (t2
          (herdr-session-pane-projection-tab-key
           herdr-test-pane--machine-id "space-a" "t2"))
         (other
          (herdr-session-pane-projection-tab-key
           herdr-test-pane--machine-id "other-space" "t2")))
    (should
     (equal "two"
            (plist-get
             (herdr-session-pane-projection-active-tab
              projection space-key t2)
             :name)))
    (should
     (equal "one"
            (plist-get
             (herdr-session-pane-projection-active-tab
              projection space-key t1)
             :name)))
    (should
     (equal "one"
            (plist-get
             (herdr-session-pane-projection-active-tab
              projection space-key other)
             :name)))
    (should
     (equal "one"
            (plist-get
             (herdr-session-pane-projection-active-tab
              projection space-key nil)
             :name)))
    (should-not
     (herdr-session-pane-projection-active-tab
      projection
      (herdr-session-pane-projection-space-key
       herdr-test-pane--machine-id "missing-space")
      t1))))

(ert-deftest herdr-test-pane-projection-pane-lookup-and-path ()
  "Pane lookup reaches hidden/floating Panes and rejects foreign keys."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
            "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
            "\"name\":\"main\",\"root\":{\"id\":\"root\","
            "\"type\":\"row\",\"children\":["
            "{\"id\":\"visible\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t1\"}},"
            "{\"id\":\"hidden\",\"type\":\"block\",\"hidden\":true,"
            "\"content\":{\"terminal\":\"t2\"}}],"
            "\"floating\":[{\"id\":\"float\",\"content\":"
            "{\"terminal\":\"t3\"}}]}}]}]}")))
         (visible-key (herdr-test-pane--pane-key "visible"))
         (hidden-key (herdr-test-pane--pane-key "hidden"))
         (float-key (herdr-test-pane--pane-key "float"))
         (visible
          (herdr-session-pane-projection-pane projection visible-key)))
    (should visible)
    (should (plist-get visible :display-p))
    (should
     (herdr-session-pane-projection-pane projection hidden-key))
    (should-not
     (plist-get
      (herdr-session-pane-projection-pane projection hidden-key)
      :display-p))
    (should
     (plist-get
      (herdr-session-pane-projection-pane projection float-key)
      :floating-p))
    (should-not
     (herdr-session-pane-projection-pane
      projection
      (herdr-session-pane-projection-pane-key
       herdr-test-pane--machine-id "space-a" "tab-a" "unknown")))
    (should-not
     (herdr-session-pane-projection-pane
      projection
      (herdr-session-pane-projection-pane-key
       "other-machine" "space-a" "tab-a" "visible")))
    (should-not
     (herdr-session-pane-projection-pane projection "not-a-key"))
    (let ((path
           (herdr-session-pane-projection-pane-path
            projection hidden-key)))
      (should (equal hidden-key (plist-get path :pane-key)))
      (should (equal "space-a" (plist-get path :space-id)))
      (should (equal "tab-a" (plist-get path :tab-id)))
      (should (equal "hidden" (plist-get path :pane-id)))
      (should-not (plist-get path :display-p)))))

;;;; Agents

(ert-deftest herdr-test-pane-projection-agent-path-by-terminal-key ()
  "Agents resolve to the Space/Tab/Pane that references their Terminal key."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":["
            "{\"id\":\"space-a\",\"name\":\"A\",\"folder\":\"/a\","
            "\"tabs\":[{\"id\":\"tab-a\",\"name\":\"main\",\"root\":"
            "{\"id\":\"root\",\"type\":\"row\",\"children\":["
            "{\"id\":\"p1\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t1\"}},"
            "{\"id\":\"p2\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t2\"}}]}}]},"
            "{\"id\":\"space-b\",\"name\":\"B\",\"folder\":\"/b\","
            "\"tabs\":[{\"id\":\"tab-b\",\"name\":\"other\",\"root\":"
            "{\"id\":\"root-b\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t9\"}}}]}]}")
           (list (herdr-test-pane--terminal "t1" 'live 'available
                                            "working")
                 (herdr-test-pane--terminal "t2" 'live 'available
                                            "idle")
                 (herdr-test-pane--terminal "t9" 'live 'available
                                            "blocked")
                 (herdr-test-pane--terminal "t8" 'live 'available
                                            "done"))))
         (t2-key (herdr-session-terminal-key
                  herdr-test-pane--machine-id "t2"))
         (t8-key (herdr-session-terminal-key
                  herdr-test-pane--machine-id "t8"))
         (path
          (herdr-session-pane-projection-agent-path projection t2-key)))
    (should (= 4 (length (plist-get projection :agents))))
    (should
     (equal (herdr-test-pane--pane-key "p2")
            (plist-get path :pane-key)))
    (should
     (equal (herdr-session-pane-projection-space-key
             herdr-test-pane--machine-id "space-a")
            (plist-get path :space-key)))
    (should (plist-get path :display-p))
    (should-not
     (herdr-session-pane-projection-agent-path projection t8-key))
    (should
     (plist-get
      (herdr-session-pane-projection-agent projection t8-key)
      :terminal-address))
    (should (= 2
               (plist-get
                (herdr-test-pane--space projection 0)
                :agent-count)))
    (should (= 1
               (plist-get
                (herdr-test-pane--space projection 1)
                :agent-count)))
    (should (= 3 (length (plist-get projection :agent-paths))))
    (should
     (equal (herdr-session-terminal-key
             herdr-test-pane--machine-id "t1")
            (car (car (plist-get projection :agent-paths)))))))

(ert-deftest herdr-test-pane-projection-agent-path-prefers-display-pane ()
  "A later display Pane wins over an earlier hidden reference."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
            "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
            "\"name\":\"main\",\"root\":{\"id\":\"root\","
            "\"type\":\"row\",\"children\":["
            "{\"id\":\"hidden\",\"type\":\"block\",\"hidden\":true,"
            "\"content\":{\"terminal\":\"t1\"}},"
            "{\"id\":\"visible\",\"type\":\"block\",\"content\":"
            "{\"terminal\":\"t1\"}}]}}]}]}")
           (list (herdr-test-pane--terminal "t1" 'live 'available
                                            "working"))))
         (key (herdr-session-terminal-key
               herdr-test-pane--machine-id "t1"))
         (path
          (herdr-session-pane-projection-agent-path projection key)))
    (should (equal "visible" (plist-get path :pane-id)))
    (should (plist-get path :display-p))))

;;;; Unknown fields

(ert-deftest herdr-test-pane-projection-preserves-unknown-fields ()
  "Unknown document, Space, Tab, Node, Content and floating fields survive."
  (let* ((projection
          (herdr-test-pane--build
           (concat
            "{\"future_document\":{\"revision\":3},\"spaces\":[{"
            "\"id\":\"space-a\",\"name\":\"A\",\"folder\":\"/a\","
            "\"future_space_field\":\"keep\",\"tabs\":[{"
            "\"id\":\"tab-a\",\"name\":\"main\",\"future_tab\":[1,2],"
            "\"root\":{\"id\":\"root\",\"type\":\"row\","
            "\"future_node_field\":{\"x\":1},\"children\":[{"
            "\"id\":\"p1\",\"type\":\"block\",\"future_pane\":"
            "\"keep\",\"content\":{\"terminal\":\"t1\","
            "\"future_content_field\":true}}],\"floating\":[{"
            "\"id\":\"f1\",\"content\":{\"mod\":\"notes\","
            "\"future_float_content\":\"keep\"},\"edge\":\"left\","
            "\"future_floating_field\":\"keep\"}]}}]}]}")))
         (space (herdr-test-pane--space projection))
         (tab (herdr-test-pane--tab space))
         (root (plist-get tab :root))
         (pane (herdr-test-pane--pane tab "p1"))
         (floating (car (plist-get root :floating)))
         (document (car (plist-get projection :documents))))
    (should (equal 3
                   (cdr (assoc-string
                         "revision"
                         (cdr (assoc-string
                               "future_document"
                               (plist-get document :unknown)))))))
    (should (assoc-string "future_space_field"
                          (plist-get space :unknown)))
    (should (assoc-string "future_tab"
                          (plist-get tab :unknown)))
    (should (assoc-string "future_node_field"
                          (plist-get root :unknown)))
    (should (assoc-string "future_pane"
                          (plist-get pane :unknown)))
    (should (assoc-string "future_content_field"
                          (plist-get (plist-get pane :content)
                                     :unknown)))
    (should (assoc-string "future_floating_field"
                          (plist-get floating :unknown)))
    (should (assoc-string
             "future_float_content"
             (plist-get (plist-get floating :content)
                        :unknown)))))

;;;; Read-only properties

(ert-deftest herdr-test-pane-projection-is-read-only-and-deterministic ()
  "Building twice equals and never mutates models, buffers or windows."
  (let* ((json
          (concat
           "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
           "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
           "\"name\":\"main\",\"root\":{\"id\":\"root\","
           "\"type\":\"row\",\"children\":["
           "{\"id\":\"p1\",\"type\":\"block\",\"content\":"
           "{\"terminal\":\"t1\"}},"
           "{\"id\":\"p2\",\"type\":\"block\",\"content\":"
           "{\"mod\":\"notes\"}}]}}]}]}"))
         (document (herdr-test-pane--document json))
         (model (plist-get document :shared-model))
         (before (copy-tree model t))
         (windows (length (window-list)))
         (buffers (length (buffer-list)))
         (first
          (herdr-session-pane-projection-build
           (list document)
           (list (herdr-test-pane--terminal "t1"))))
         (second
          (herdr-session-pane-projection-build
           (list document)
           (list (herdr-test-pane--terminal "t1"))))
         (space (herdr-test-pane--space first))
         (tab (herdr-test-pane--tab space))
         (pane (herdr-test-pane--pane tab "p1")))
    (should (equal first second))
    (should (equal before model))
    (should (= windows (length (window-list))))
    (should (= buffers (length (buffer-list))))
    (plist-put space :name "mutated")
    (plist-put pane :title "mutated")
    (setcar (plist-get pane :raw) (cons "id" "mutated"))
    (let* ((model-space (car (plist-get model :spaces)))
           (model-tab (car (plist-get model-space :tabs)))
           (model-root (plist-get model-tab :root))
           (model-pane (car (plist-get model-root :children))))
      (should (equal "A" (plist-get model-space :name)))
      (should (equal "p1" (plist-get model-pane :id))))))

(ert-deftest herdr-test-pane-projection-empty-document-invents-nothing ()
  "An empty shared document produces no Spaces, Tabs, Panes or Agents."
  (let* ((projection
          (herdr-test-pane--build "{}"))
         (document (car (plist-get projection :documents))))
    (should-not (plist-get projection :spaces))
    (should-not (plist-get projection :agents))
    (should-not (plist-get projection :agent-paths))
    (should (= 0 (plist-get document :space-count)))))

;;;; Session facade

(ert-deftest herdr-test-pane-projection-session-facade-uses-exact-facts ()
  "The Session facade projects documents and exact Terminal/Agent facts."
  (let* ((core-id "core-pane-session")
         (session
          (herdr-session-create 'pane-session core-id "local-host"))
         (slot
          (herdr-session-register-app-document
           session
           (herdr-session-app-document-create)))
         (json
          (concat
           "{\"spaces\":[{\"id\":\"space-a\",\"name\":\"A\","
           "\"folder\":\"/a\",\"tabs\":[{\"id\":\"tab-a\","
           "\"name\":\"main\",\"root\":{\"id\":\"root\","
           "\"type\":\"row\",\"children\":["
           "{\"id\":\"p1\",\"type\":\"block\",\"content\":"
           "{\"terminal\":\"t1\"}},"
           "{\"id\":\"p2\",\"type\":\"block\",\"content\":"
           "{\"terminal\":\"t2\"}}]}}]}]}"))
         (value
          (herdr-session-shared-model-parse json))
         (before-windows (length (window-list))))
    (herdr-session-apply-snapshot
     session
     `(("seq" . 1)
       ("terminals" .
        ,(vconcat
          (list `(("address" . "t1")
                  ("state" . "live")
                  ("pid" . 4242)
                  ("cwd" . "/tmp/a")
                  ("created_ms" . 1000)
                  ("status" . "working")
                  ("title" . "Terminal One")))))))
    (herdr-session-document-get-result
     session slot
     (list (cons "value" value)
           (cons "version" 3)))
    (let* ((projection (herdr-session-pane-projection session))
           (space (herdr-test-pane--space projection))
           (tab (herdr-test-pane--tab space))
           (bound (herdr-test-pane--pane tab "p1"))
           (dangling (herdr-test-pane--pane tab "p2"))
           (agent-key (herdr-session-terminal-key core-id "t1"))
           (path
            (herdr-session-pane-projection-agent-path
             projection agent-key)))
      (should (eq (plist-get bound :binding-status) 'bound))
      (should (plist-get bound :live-p))
      (should (eq (plist-get dangling :binding-status) 'dangling))
      (should (= 1 (length (plist-get projection :agents))))
      (should (= 1 (plist-get space :agent-count)))
      (should (equal "p1" (plist-get path :pane-id)))
      (should (equal core-id
                     (plist-get (plist-get bound :terminal-key)
                                :core-id)))
      (should (= before-windows (length (window-list)))))))

;;; herdr-session-pane-projection-tests.el ends here
