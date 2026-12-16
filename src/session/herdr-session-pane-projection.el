;;; herdr-session-pane-projection.el --- Pure Session pane projection -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Build a read-only, deterministic projection of every Space, Herdr Tab and
;; Pane in the normalized `herdr-app' shared model.  Keys are scoped by the
;; document's machine/Core id.  Terminal references are resolved against exact
;; Session Terminal facts, and Agents are addressed by their Terminal key.
;;
;; The projection is pure data: it never creates Emacs windows and never
;; mutates Session documents, shared models or Terminal records.  Hidden and
;; floating Pane trees are retained for lookup but are not display leaves.
;; Stack nodes expose their shared active child and display exactly one
;; visible child.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'herdr-session-shared-model)
(require 'herdr-session-terminal)

(declare-function herdr-session-project "herdr-session" (session))

(define-error 'herdr-session-pane-projection-error
  "Invalid Herdr Session pane projection")

(defconst herdr-session-pane-projection-version 1
  "Version of the read-only Session Pane projection shape.")

;;;; Generic helpers

(defun herdr-session-pane-projection--copy (value)
  "Return a deep copy of VALUE including JSON vectors and alists."
  (cond
   ((vectorp value)
    (vconcat
     (mapcar #'herdr-session-pane-projection--copy value)))
   ((consp value)
    (cons (herdr-session-pane-projection--copy (car value))
          (herdr-session-pane-projection--copy (cdr value))))
   (t value)))

(defun herdr-session-pane-projection--nonempty-string-p (value)
  "Return non-nil when VALUE is a non-empty string."
  (and (stringp value)
       (not (string-empty-p value))))

(defun herdr-session-pane-projection--copy-unknown (value)
  "Return a deep copy of normalized unknown-field VALUE."
  (herdr-session-pane-projection--copy value))

;;;; Stable keys

(defun herdr-session-pane-projection-space-key (machine-id space-id)
  "Return the stable Space key for MACHINE-ID and SPACE-ID.
MACHINE-ID is the document's machine/Core scope; a bare space-id is never
a key."
  (unless (and (herdr-session-pane-projection--nonempty-string-p
                machine-id)
               (herdr-session-pane-projection--nonempty-string-p
                space-id))
    (signal 'herdr-session-pane-projection-error
            (list "Space key requires non-empty machine-id and space-id"
                  machine-id space-id)))
  (list :machine-id machine-id :space-id space-id))

(defun herdr-session-pane-projection-tab-key
    (machine-id space-id tab-id)
  "Return the stable Herdr Tab key for MACHINE-ID, SPACE-ID and TAB-ID."
  (append
   (herdr-session-pane-projection-space-key machine-id space-id)
   (list :tab-id
         (progn
           (unless (herdr-session-pane-projection--nonempty-string-p
                    tab-id)
             (signal 'herdr-session-pane-projection-error
                     (list "Tab key requires a non-empty tab-id" tab-id)))
           tab-id))))

(defun herdr-session-pane-projection-pane-key
    (machine-id space-id tab-id pane-id)
  "Return the stable Pane key for MACHINE-ID through PANE-ID."
  (append
   (herdr-session-pane-projection-tab-key
    machine-id space-id tab-id)
   (list :pane-id
         (progn
           (unless (herdr-session-pane-projection--nonempty-string-p
                    pane-id)
             (signal 'herdr-session-pane-projection-error
                     (list "Pane key requires a non-empty pane-id"
                           pane-id)))
           pane-id))))

(defun herdr-session-pane-projection-space-key-p (value)
  "Return non-nil when VALUE is a valid stable Space key."
  (and (listp value)
       (null (plist-get value :tab-id))
       (null (plist-get value :pane-id))
       (herdr-session-pane-projection--nonempty-string-p
        (plist-get value :machine-id))
       (herdr-session-pane-projection--nonempty-string-p
        (plist-get value :space-id))))

(defun herdr-session-pane-projection-tab-key-p (value)
  "Return non-nil when VALUE is a valid stable Herdr Tab key."
  (and (listp value)
       (null (plist-get value :pane-id))
       (herdr-session-pane-projection--nonempty-string-p
        (plist-get value :machine-id))
       (herdr-session-pane-projection--nonempty-string-p
        (plist-get value :space-id))
       (herdr-session-pane-projection--nonempty-string-p
        (plist-get value :tab-id))))

(defun herdr-session-pane-projection-pane-key-p (value)
  "Return non-nil when VALUE is a valid stable Pane key."
  (and (listp value)
       (herdr-session-pane-projection--nonempty-string-p
        (plist-get value :machine-id))
       (herdr-session-pane-projection--nonempty-string-p
        (plist-get value :space-id))
       (herdr-session-pane-projection--nonempty-string-p
        (plist-get value :tab-id))
       (herdr-session-pane-projection--nonempty-string-p
        (plist-get value :pane-id))))

(defun herdr-session-pane-projection--tab-key-from-pane-key (pane-key)
  "Return the Tab key prefix of valid PANE-KEY, or nil."
  (and (herdr-session-pane-projection-pane-key-p pane-key)
       (list :machine-id (plist-get pane-key :machine-id)
             :space-id (plist-get pane-key :space-id)
             :tab-id (plist-get pane-key :tab-id))))

;;;; Terminal facts and Agent facts

(defun herdr-session-pane-projection--terminal-record (entry)
  "Return the Terminal record in ENTRY.
ENTRY is either a Terminal record or a Session projection wrapper with
:key and :record."
  (or (plist-get entry :record) entry))

(defun herdr-session-pane-projection--terminal-table (terminals)
  "Return a stable Terminal key to exact record table from TERMINALS."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (entry terminals)
      (let* ((record
              (herdr-session-pane-projection--terminal-record entry))
             (key (plist-get record :key)))
        (when (herdr-session-terminal-key-p key)
          (puthash key record table))))
    table))

(defun herdr-session-pane-projection--terminal-key
    (machine-id address)
  "Return the stable Terminal key for ADDRESS under MACHINE-ID, or nil.
An address carrying a `core/' prefix supplies its own Core scope when the
document has no machine id."
  (when (herdr-session-pane-projection--nonempty-string-p address)
    (let ((core-id
           (or (and (herdr-session-pane-projection--nonempty-string-p
                     machine-id)
                    machine-id)
               (and (string-match "\\`\\([^/]+\\)/" address)
                    (match-string 1 address)))))
      (when (herdr-session-pane-projection--nonempty-string-p core-id)
        (herdr-session-terminal-key core-id address)))))

(defun herdr-session-pane-projection--binding (address context)
  "Return Pane Terminal binding fields for ADDRESS in CONTEXT.
CONTEXT carries the document status, machine id and exact Terminal table."
  (let* ((machine-id (plist-get context :machine-id))
         (document-status (plist-get context :document-status))
         (key
          (herdr-session-pane-projection--terminal-key
           machine-id address))
         (record
          (and key
               (gethash key (plist-get context :terminals))))
         (state (and record (plist-get record :state)))
         (availability
          (or (and record (plist-get record :availability))
              (and (eq state 'live) 'available)))
         (status
          (cond
           ((not (eq document-status 'ready)) 'unavailable)
           ((not (herdr-session-pane-projection--nonempty-string-p
                  address))
            'missing)
           ((null key) 'missing)
           ((null record) 'dangling)
           ((eq state 'finished) 'ended)
           (t 'bound))))
    (list :terminal-key key
          :binding-status status
          :terminal-state state
          :terminal-availability availability
          :terminal-facts
          (and record
               (herdr-session-pane-projection--copy record)))))

(defun herdr-session-pane-projection--terminal-key-less-p (left right)
  "Return non-nil when Terminal key LEFT sorts before RIGHT."
  (or (string< (or (plist-get left :core-id) "")
               (or (plist-get right :core-id) ""))
      (and (equal (plist-get left :core-id)
                  (plist-get right :core-id))
           (string< (or (plist-get left :address) "")
                    (or (plist-get right :address) "")))))

(defun herdr-session-pane-projection--agent-key-less-p (left right)
  "Return non-nil when LEFT's Terminal key sorts before RIGHT's."
  (herdr-session-pane-projection--terminal-key-less-p
   (plist-get left :key)
   (plist-get right :key)))

(defun herdr-session-pane-projection--agents (terminals agents)
  "Return ordered Agents from TERMINALS or explicit AGENTS.
An explicit AGENTS list is authoritative Session projection data.  When it
is omitted, Agents are derived with the Session Terminal rule."
  (if agents
      agents
    (sort
     (delq nil
           (mapcar
            (lambda (entry)
              (let* ((record
                      (herdr-session-pane-projection--terminal-record
                       entry))
                     (agent (herdr-session-terminal-agent record)))
                (and agent
                     (herdr-session-terminal-key-p
                      (plist-get agent :key))
                     agent)))
            terminals))
     #'herdr-session-pane-projection--agent-key-less-p)))

(defun herdr-session-pane-projection--agent-table (agents)
  "Return a Terminal key to Agent table from AGENTS."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (agent agents)
      (let ((key (plist-get agent :key)))
        (when (herdr-session-terminal-key-p key)
          (puthash key agent table))))
    table))

;;;; Pane and Node projection

(defun herdr-session-pane-projection--stack-selected-child (node)
  "Return NODE's effective Stack child, or nil.
The shared `active' value selects by child id or zero-based index.  A
missing, unknown or hidden selection falls back to the first visible child."
  (let* ((children (plist-get node :children))
         (active (plist-get node :active))
         (selected
          (cond
           ((stringp active)
            (cl-find active children
                     :key (lambda (child)
                            (plist-get child :id))
                     :test #'equal))
           ((and (integerp active)
                 (>= active 0)
                 (< active (length children)))
            (nth active children))
           (t nil))))
    (or (and selected
             (not (plist-get selected :hidden))
             selected)
        (cl-find-if (lambda (child)
                      (not (plist-get child :hidden)))
                    children))))

(defun herdr-session-pane-projection--first-string (&rest values)
  "Return the first non-empty string among VALUES."
  (let (found)
    (while (and values (not found))
      (let ((value (car values)))
        (when (herdr-session-pane-projection--nonempty-string-p value)
          (setq found value)))
      (setq values (cdr values)))
    found))

(defun herdr-session-pane-projection--display-title
    (pane content-fields)
  "Return PANE's display title using CONTENT-FIELDS facts."
  (let* ((content (plist-get pane :content))
         (type (plist-get content-fields :content-type))
         (terminal (plist-get content-fields :terminal-facts)))
    (or (herdr-session-pane-projection--first-string
         (plist-get pane :title)
         (and terminal (plist-get terminal :title))
         (and terminal (plist-get terminal :name))
         (and (eq type 'mod) (plist-get content :mod))
         (and (eq type 'context) (plist-get content :tab))
         (and (eq type 'context) (plist-get content :pane))
         (and (eq type 'agent) (plist-get content :agent))
         (plist-get pane :id))
        "")))

(defun herdr-session-pane-projection--content-fields (content context)
  "Return Pane content fields for normalized CONTENT in CONTEXT.
Terminal content carries its exact binding status; non-terminal content
stays a placeholder descriptor with its original type and fields."
  (let ((type (and content (plist-get content :type))))
    (cond
     ((eq type 'terminal)
      (let* ((address (plist-get content :terminal))
             (binding
              (herdr-session-pane-projection--binding
               address context))
             (status (plist-get binding :binding-status))
             (availability
              (plist-get binding :terminal-availability))
             (facts (plist-get binding :terminal-facts))
             (live (and (eq status 'bound)
                        (eq availability 'available))))
        (append
         (list :content-type 'terminal
               :terminal-address
               (herdr-session-pane-projection--copy address)
               :terminal-p t
               :live-p (and live t)
               :placeholder-p (not live)
               :lost-p (and (eq availability 'lost) t)
               :ended-p (and (eq status 'ended) t)
               :terminal-title
               (and facts
                    (herdr-session-pane-projection--copy
                     (plist-get facts :title))))
         binding
         (list
          :content
          (herdr-session-pane-projection--copy content)))))
     ((eq type 'mod)
      (list :content-type 'mod
            :mod (herdr-session-pane-projection--copy
                  (plist-get content :mod))
            :props (herdr-session-pane-projection--copy
                    (plist-get content :props))
            :placeholder-p t
            :content (herdr-session-pane-projection--copy content)))
     ((eq type 'context)
      (list :content-type 'context
            :context-tab (herdr-session-pane-projection--copy
                          (plist-get content :tab))
            :context-pane (herdr-session-pane-projection--copy
                           (plist-get content :pane))
            :placeholder-p t
            :content (herdr-session-pane-projection--copy content)))
     ((eq type 'agent)
      (list :content-type 'agent
            :agent (herdr-session-pane-projection--copy
                    (plist-get content :agent))
            :placeholder-p t
            :content (herdr-session-pane-projection--copy content)))
     (t
      (list :content-type 'unknown
            :placeholder-p t
            :content (herdr-session-pane-projection--copy content))))))

(defun herdr-session-pane-projection--pane-fields
    (pane context floating-p)
  "Return stable Pane fields for PANE in CONTEXT.
PANE is a normalized block Node or a normalized floating descriptor.
FLOATING-P marks floating blocks, which are retained but never display."
  (let* ((machine-id (plist-get context :machine-id))
         (space-id (plist-get context :space-id))
         (tab-id (plist-get context :tab-id))
         (pane-id (plist-get pane :id))
         (pane-key
          (and (herdr-session-pane-projection--nonempty-string-p
                machine-id)
               (herdr-session-pane-projection--nonempty-string-p
                space-id)
               (herdr-session-pane-projection--nonempty-string-p tab-id)
               (herdr-session-pane-projection--nonempty-string-p
                pane-id)
               (herdr-session-pane-projection-pane-key
                machine-id space-id tab-id pane-id)))
         (content-fields
          (herdr-session-pane-projection--content-fields
           (plist-get pane :content) context))
         (terminal-key (plist-get content-fields :terminal-key))
         (agent
          (and terminal-key
               (gethash terminal-key
                        (plist-get context :agents)))))
    (append
     (list :space-key
           (herdr-session-pane-projection--copy
            (plist-get context :space-key))
           :space-id (herdr-session-pane-projection--copy space-id)
           :tab-key
           (herdr-session-pane-projection--copy
            (plist-get context :tab-key))
           :tab-id (herdr-session-pane-projection--copy tab-id)
           :pane-key pane-key
           :pane-id (herdr-session-pane-projection--copy pane-id)
           :floating-p (and floating-p t)
           :display-title
           (herdr-session-pane-projection--display-title
            pane content-fields)
           :agent-p (and agent t)
           :agent-key
           (and agent
                (herdr-session-pane-projection--copy terminal-key)))
     content-fields
     (when floating-p
       (list :edge (herdr-session-pane-projection--copy
                    (plist-get pane :edge))
             :align (herdr-session-pane-projection--copy
                     (plist-get pane :align))
             :peek (herdr-session-pane-projection--copy
                    (plist-get pane :peek)))))))

(defun herdr-session-pane-projection--node (node context display-p)
  "Project normalized NODE in CONTEXT.
DISPLAY-P says whether ancestors allow this node to be shown.  Hidden nodes
and non-selected Stack children keep their structure but not display."
  (let* ((type (plist-get node :type))
         (hidden (and (plist-get node :hidden) t))
         (visible (and display-p (not hidden)))
         (children (plist-get node :children))
         (stack-p (eq type 'stack))
         (selected (and stack-p
                        (herdr-session-pane-projection--stack-selected-child
                         node)))
         (selected-id (and selected (plist-get selected :id)))
         (child-display
          (lambda (child)
            (and visible
                 (if stack-p
                     (equal (plist-get child :id) selected-id)
                   t))))
         (projected-children
          (mapcar
           (lambda (child)
             (herdr-session-pane-projection--node
              child context (funcall child-display child)))
           children))
         (floating
          (mapcar
           (lambda (item)
             (herdr-session-pane-projection--floating-pane
              item context))
           (plist-get node :floating))))
    (append
     (list :node-id
           (herdr-session-pane-projection--copy
            (plist-get node :id))
           :type type
           :pane-p (and (eq type 'block) t)
           :children projected-children
           :floating floating
           :active
           (herdr-session-pane-projection--copy
            (plist-get node :active))
           :active-child-id
           (herdr-session-pane-projection--copy selected-id)
           :hidden hidden
           :size
           (herdr-session-pane-projection--copy
            (plist-get node :size))
           :min
           (herdr-session-pane-projection--copy
            (plist-get node :min))
           :max
           (herdr-session-pane-projection--copy
            (plist-get node :max))
           :title
           (herdr-session-pane-projection--copy
            (plist-get node :title))
           :header
           (herdr-session-pane-projection--copy
            (plist-get node :header))
           :display-p (and visible t)
           :raw (herdr-session-pane-projection--copy
                 (plist-get node :raw))
           :unknown
           (herdr-session-pane-projection--copy-unknown
            (plist-get node :unknown)))
     (and (eq type 'block)
          (herdr-session-pane-projection--pane-fields
           node context nil)))))

(defun herdr-session-pane-projection--floating-pane (item context)
  "Project normalized floating ITEM in CONTEXT as a non-display Pane.
Floating blocks keep their content, edge placement and unknown fields."
  (let ((hidden (and (plist-get item :hidden) t)))
    (append
     (list :node-id
           (herdr-session-pane-projection--copy
            (plist-get item :id))
           :type 'block
           :pane-p t
           :children nil
           :floating nil
           :active nil
           :active-child-id nil
           :hidden hidden
           :size
           (herdr-session-pane-projection--copy
            (plist-get item :size))
           :min nil
           :max nil
           :title
           (herdr-session-pane-projection--copy
            (plist-get item :title))
           :header nil
           :display-p nil
           :raw (herdr-session-pane-projection--copy
                 (plist-get item :raw))
           :unknown
           (herdr-session-pane-projection--copy-unknown
            (plist-get item :unknown)))
     (herdr-session-pane-projection--pane-fields
      item context t))))

(defun herdr-session-pane-projection--tab-panes (node)
  "Return NODE's block and floating Panes in document order."
  (let (panes)
    (cl-labels
        ((walk (current)
           (when (eq (plist-get current :type) 'block)
             (push current panes))
           (dolist (child (plist-get current :children))
             (walk child))
           (dolist (floating (plist-get current :floating))
             (walk floating))))
      (walk node))
    (nreverse panes)))

(defun herdr-session-pane-projection--unique-agent-count
    (panes agent-table)
  "Return the number of distinct Agent Terminal keys referenced by PANES."
  (let ((seen (make-hash-table :test #'equal))
        (count 0))
    (dolist (pane panes)
      (let ((key (plist-get pane :terminal-key)))
        (when (and key
                   (gethash key agent-table)
                   (not (gethash key seen)))
          (puthash key t seen)
          (cl-incf count))))
    count))

(defun herdr-session-pane-projection--tab
    (tab machine-id space-id space-key context)
  "Project normalized TAB under MACHINE-ID, SPACE-ID and SPACE-KEY.
CONTEXT carries document status, Terminal and Agent facts."
  (let* ((tab-id (plist-get tab :id))
         (tab-key
          (and (herdr-session-pane-projection--nonempty-string-p
                machine-id)
               (herdr-session-pane-projection--nonempty-string-p
                space-id)
               (herdr-session-pane-projection--nonempty-string-p tab-id)
               (herdr-session-pane-projection-tab-key
                machine-id space-id tab-id)))
         (tab-context
          (append context
                  (list :space-key
                        (herdr-session-pane-projection--copy space-key)
                        :tab-key
                        (herdr-session-pane-projection--copy tab-key)
                        :tab-id tab-id)))
         (root
          (herdr-session-pane-projection--node
           (plist-get tab :root) tab-context t))
         (panes
          (herdr-session-pane-projection--tab-panes root))
         (display-panes
          (cl-remove-if-not
           (lambda (pane) (plist-get pane :display-p))
           panes))
         (agent-table (plist-get context :agents)))
    (list :space-key
          (herdr-session-pane-projection--copy space-key)
          :tab-key
          (herdr-session-pane-projection--copy tab-key)
          :tab-id (herdr-session-pane-projection--copy tab-id)
          :name
          (herdr-session-pane-projection--copy
           (plist-get tab :name))
          :pane-count (length panes)
          :terminal-count
          (cl-count-if
           (lambda (pane)
             (eq (plist-get pane :content-type) 'terminal))
           panes)
          :agent-count
          (herdr-session-pane-projection--unique-agent-count
           panes agent-table)
          :panes panes
          :display-panes display-panes
          :root root
          :raw (herdr-session-pane-projection--copy
                (plist-get tab :raw))
          :unknown
          (herdr-session-pane-projection--copy-unknown
           (plist-get tab :unknown)))))

(defun herdr-session-pane-projection--space
    (space machine-id document-status context)
  "Project normalized SPACE under MACHINE-ID and DOCUMENT-STATUS."
  (let* ((space-id (plist-get space :id))
         (space-key
          (and (herdr-session-pane-projection--nonempty-string-p
                machine-id)
               (herdr-session-pane-projection--nonempty-string-p
                space-id)
               (herdr-session-pane-projection-space-key
                machine-id space-id)))
         (agent-table (plist-get context :agents))
         (space-context
          (append context
                  (list :machine-id
                        (herdr-session-pane-projection--copy machine-id)
                        :space-id
                        (herdr-session-pane-projection--copy space-id)
                        :document-status document-status)))
         (tabs
          (mapcar
           (lambda (tab)
             (herdr-session-pane-projection--tab
              tab machine-id space-id space-key space-context))
           (plist-get space :tabs))))
    (list :space-key
          (herdr-session-pane-projection--copy space-key)
          :machine-id
          (herdr-session-pane-projection--copy machine-id)
          :space-id (herdr-session-pane-projection--copy space-id)
          :name
          (herdr-session-pane-projection--copy
           (plist-get space :name))
          :folder
          (herdr-session-pane-projection--copy
           (plist-get space :folder))
          :tab-count (length tabs)
          :agent-count
          (herdr-session-pane-projection--unique-agent-count
           (cl-loop
            for tab in tabs
            append
            (copy-sequence (plist-get tab :panes)))
           agent-table)
          :tabs tabs
          :document-status document-status
          :raw (herdr-session-pane-projection--copy
                (plist-get space :raw))
          :unknown
          (herdr-session-pane-projection--copy-unknown
           (plist-get space :unknown)))))

;;;; Agent paths and documents

(defun herdr-session-pane-projection--agent-paths (spaces)
  "Return a Terminal key to first Pane path table from SPACES.
A displayable Pane wins over an earlier hidden or floating reference; the
first reference in document order wins otherwise."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (space spaces)
      (dolist (tab (plist-get space :tabs))
        (dolist (pane (plist-get tab :panes))
          (let* ((terminal-key (plist-get pane :terminal-key))
                 (pane-key (plist-get pane :pane-key))
                 (display (plist-get pane :display-p))
                 (existing (and terminal-key
                                (gethash terminal-key table))))
            (when (and terminal-key pane-key)
              (when (or (null existing)
                        (and display
                             (not (plist-get existing :display-p))))
                (puthash
                 terminal-key
                 (list :space-key
                       (herdr-session-pane-projection--copy
                        (plist-get pane :space-key))
                       :tab-key
                       (herdr-session-pane-projection--copy
                        (plist-get pane :tab-key))
                       :pane-key
                       (herdr-session-pane-projection--copy pane-key)
                       :space-id
                       (herdr-session-pane-projection--copy
                        (plist-get space :space-id))
                       :tab-id
                       (herdr-session-pane-projection--copy
                        (plist-get tab :tab-id))
                       :pane-id
                       (herdr-session-pane-projection--copy
                        (plist-get pane :pane-id))
                       :display-p (and display t))
                 table)))))))
    table))

(defun herdr-session-pane-projection--agent-entry
    (agent path)
  "Return a projected Agent copy of AGENT with PATH attached."
  (append
   (herdr-session-pane-projection--copy agent)
   (list :path
         (and path
              (herdr-session-pane-projection--copy path))
         :space-key
         (and path
              (herdr-session-pane-projection--copy
               (plist-get path :space-key)))
         :tab-key
         (and path
              (herdr-session-pane-projection--copy
               (plist-get path :tab-key)))
         :pane-key
         (and path
              (herdr-session-pane-projection--copy
               (plist-get path :pane-key)))
         :display-p
         (and path (plist-get path :display-p)))))

(defun herdr-session-pane-projection--document
    (document context)
  "Project DOCUMENT's Spaces in CONTEXT."
  (let* ((machine-id (plist-get document :machine-id))
         (status (or (plist-get document :status) 'ready))
         (model (plist-get document :shared-model))
         (spaces
          (if (listp model)
              (mapcar
               (lambda (space)
                 (herdr-session-pane-projection--space
                  space machine-id status context))
               (plist-get model :spaces))
            nil)))
    (cons
     (list :machine-id
           (herdr-session-pane-projection--copy machine-id)
           :name
           (herdr-session-pane-projection--copy
            (plist-get document :name))
           :status status
           :version
           (herdr-session-pane-projection--copy
            (plist-get document :version))
           :space-count (length spaces)
           :unknown
           (herdr-session-pane-projection--copy-unknown
            (and (listp model) (plist-get model :unknown))))
     spaces)))

(defun herdr-session-pane-projection-build
    (documents terminals &optional agents)
  "Return a read-only Pane projection of DOCUMENTS and TERMINALS.

DOCUMENTS is an ordered list of Session document plists carrying at least
:machine-id, :status and :shared-model.  TERMINALS is a list of exact
Session Terminal records or their projection wrappers.  AGENTS, when
supplied, is the Session's ordered Agent list; otherwise Agents are derived
from TERMINALS with the exact Session rule.

Spaces, Tabs, Panes, Terminal references and Agents follow document order.
No Space, Tab, Pane, Terminal or Agent is invented."
  (let* ((terminal-table
          (herdr-session-pane-projection--terminal-table terminals))
         (agent-list
          (herdr-session-pane-projection--agents terminals agents))
         (agent-table
          (herdr-session-pane-projection--agent-table agent-list))
         (context
          (list :terminals terminal-table
                :agents agent-table))
         (document-results
          (mapcar
           (lambda (document)
             (herdr-session-pane-projection--document
              document context))
           documents))
         (spaces
          (cl-loop for result in document-results
                   append (copy-sequence (cdr result))))
         (paths
          (herdr-session-pane-projection--agent-paths spaces)))
    (list
     :schema 'herdr-session-pane-projection
     :projection-version herdr-session-pane-projection-version
     :documents (mapcar #'car document-results)
     :spaces spaces
     :agents
     (mapcar
      (lambda (agent)
        (herdr-session-pane-projection--agent-entry
         agent
         (gethash (plist-get agent :key) paths)))
      agent-list)
     :agent-paths
     (let (alist)
       (maphash
        (lambda (key path)
          (push (cons (herdr-session-pane-projection--copy key)
                      (herdr-session-pane-projection--copy path))
                alist))
        paths)
       (sort alist
             (lambda (left right)
               (herdr-session-pane-projection--terminal-key-less-p
                (car left) (car right))))))))

(defun herdr-session-pane-projection (session)
  "Return the read-only Pane projection for SESSION.
The result covers every Space, Herdr Tab and Pane in all document slots and
resolves Terminal references against SESSION's exact Terminal registry."
  (let ((source (herdr-session-project session)))
    (herdr-session-pane-projection-build
     (plist-get source :documents)
     (plist-get source :terminals)
     (plist-get source :agents))))

;;;; Lookup

(defun herdr-session-pane-projection-space
    (projection space-key)
  "Return PROJECTION's Space for valid SPACE-KEY, or nil."
  (and (herdr-session-pane-projection-space-key-p space-key)
       (cl-find-if
        (lambda (space)
          (equal space-key (plist-get space :space-key)))
        (plist-get projection :spaces))))

(defun herdr-session-pane-projection-tab
    (projection tab-key)
  "Return PROJECTION's Herdr Tab for valid TAB-KEY, or nil."
  (let (found)
    (when (herdr-session-pane-projection-tab-key-p tab-key)
      (dolist (space (plist-get projection :spaces))
        (dolist (tab (plist-get space :tabs))
          (when (and (not found)
                     (equal tab-key (plist-get tab :tab-key)))
            (setq found tab)))))
    found))

(defun herdr-session-pane-projection-active-tab
    (projection space-key active-tab-key)
  "Return SPACE-KEY's active Tab in PROJECTION.
ACTIVE-TAB-KEY is used only when it belongs to that Space.  A missing or
stale active key falls back to the first Tab in document order, or nil."
  (let ((space
         (herdr-session-pane-projection-space projection space-key)))
    (when space
      (or (and (herdr-session-pane-projection-tab-key-p active-tab-key)
               (cl-find-if
                (lambda (tab)
                  (equal active-tab-key
                         (plist-get tab :tab-key)))
                (plist-get space :tabs)))
          (car (plist-get space :tabs))))))

(defun herdr-session-pane-projection-pane
    (projection pane-key)
  "Return PROJECTION's Pane for valid PANE-KEY, or nil.
Hidden, floating and non-selected Stack Panes remain addressable."
  (let* ((tab-key
          (herdr-session-pane-projection--tab-key-from-pane-key
           pane-key))
         (tab
          (and tab-key
               (herdr-session-pane-projection-tab
                projection tab-key))))
    (and tab
         (cl-find-if
          (lambda (pane)
            (equal pane-key (plist-get pane :pane-key)))
          (plist-get tab :panes)))))

(defun herdr-session-pane-projection-pane-path
    (projection pane-key)
  "Return the stable path of PANE-KEY in PROJECTION, or nil."
  (let ((pane
         (herdr-session-pane-projection-pane projection pane-key)))
    (when pane
      (list :space-key
            (herdr-session-pane-projection--copy
             (plist-get pane :space-key))
            :tab-key
            (herdr-session-pane-projection--copy
             (plist-get pane :tab-key))
            :pane-key
            (herdr-session-pane-projection--copy
             (plist-get pane :pane-key))
            :space-id
            (herdr-session-pane-projection--copy
             (plist-get pane :space-id))
            :tab-id
            (herdr-session-pane-projection--copy
             (plist-get pane :tab-id))
            :pane-id
            (herdr-session-pane-projection--copy
             (plist-get pane :pane-id))
            :display-p
            (and (plist-get pane :display-p) t)))))

(defun herdr-session-pane-projection-display-leaves
    (projection tab-key)
  "Return TAB-KEY's display Pane leaves in document order.
Hidden Panes, floating Panes and non-selected Stack children are omitted."
  (let ((tab
         (herdr-session-pane-projection-tab projection tab-key)))
    (and tab
         (herdr-session-pane-projection--copy
          (plist-get tab :display-panes)))))

(defun herdr-session-pane-projection-agent
    (projection terminal-key)
  "Return PROJECTION's Agent whose identity is TERMINAL-KEY, or nil."
  (and (herdr-session-terminal-key-p terminal-key)
       (cl-find-if
        (lambda (agent)
          (equal terminal-key (plist-get agent :key)))
        (plist-get projection :agents))))

(defun herdr-session-pane-projection-agent-path
    (projection terminal-key)
  "Return the Space/Tab/Pane path for TERMINAL-KEY's Agent, or nil.
A Terminal with no placed Pane has no Agent path."
  (let ((agent
         (herdr-session-pane-projection-agent
          projection terminal-key)))
    (and agent
         (herdr-session-pane-projection--copy
          (plist-get agent :path)))))

(provide 'herdr-session-pane-projection)

;;; herdr-session-pane-projection.el ends here
