;;; herdr-session-shared-model.el --- Pure herdr-app shared model -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Parse and normalize the Herdr App `herdr-app' JSON document without doing
;; I/O.  Every normalized object retains its exact parsed source so Terminal,
;; Mod, order, Node fields and unknown fields survive serialization.  Pane is
;; a block Node, not a separate record.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(define-error 'herdr-session-shared-model-error
  "Invalid Herdr shared document")

(defconst herdr-session-shared-model-document-known-fields
  '("spaces"))

(defconst herdr-session-shared-model-space-known-fields
  '("id" "name" "folder" "tabs"))

(defconst herdr-session-shared-model-tab-known-fields
  '("id" "name" "root"))

(defconst herdr-session-shared-model-node-known-fields
  '("id" "type" "content" "children" "active" "header" "size" "min" "max"
    "hidden" "title" "background" "border" "radius" "corners" "shadow"
    "padding" "focus" "gap" "divider" "floating" "movable" "closable"
    "resizable" "titlebar" "traffic_lights" "preview" "terminal_menu"
    "link_handlers" "toast" "window_drag" "window_blur" "options"))

(defconst herdr-session-shared-model-content-known-fields
  '("terminal" "mod" "props" "tab" "context" "pane" "agent"))

(defconst herdr-session-shared-model-floating-known-fields
  '("id" "content" "edge" "align" "peek" "size" "hidden" "title"
    "background" "border" "radius" "shadow" "padding" "focus"))

(defun herdr-session-shared-model--json-object-p (value)
  "Return non-nil when VALUE is an association-list JSON object."
  (and (listp value)
       (or (null value) (consp (car value)))))

(defun herdr-session-shared-model--json-array-p (value)
  "Return non-nil when VALUE is a JSON array representation."
  (or (vectorp value) (listp value)))

(defun herdr-session-shared-model--cell (object key)
  "Return OBJECT's association cell for KEY."
  (and (herdr-session-shared-model--json-object-p object)
       (assoc-string key object)))

(defun herdr-session-shared-model--get
    (object key &optional default)
  "Return KEY from JSON OBJECT, or DEFAULT."
  (let ((cell (herdr-session-shared-model--cell object key)))
    (if cell (cdr cell) default)))

(defun herdr-session-shared-model--has-p (object key)
  "Return non-nil when JSON OBJECT explicitly contains KEY."
  (not (null (herdr-session-shared-model--cell object key))))

(defun herdr-session-shared-model--array (value)
  "Return JSON array VALUE as a list."
  (append value nil))

(defun herdr-session-shared-model--optional-json (value)
  "Return VALUE unless it is JSON null."
  (unless (eq value :null) value))

(defun herdr-session-shared-model--unknown-fields
    (object known)
  "Return OBJECT fields whose string names are absent from KNOWN."
  (let (unknown)
    (dolist (cell object)
      (let ((key
             (cond
              ((stringp (car-safe cell)) (car cell))
              ((symbolp (car-safe cell))
               (symbol-name (car cell)))
              (t ""))))
        (unless (member key known)
          (push (cons (car cell) (copy-tree (cdr cell) t))
                unknown))))
    (nreverse unknown)))

(defun herdr-session-shared-model-parse (value)
  "Parse VALUE as a `herdr-app' JSON document.

VALUE may be JSON text or an association-list JSON object.  Parsed
arrays are vectors and JSON null is :null so nil can also mean an
omitted optional value."
  (cond
   ((stringp value)
    (condition-case err
        (json-parse-string
         value
         :object-type 'alist
         :array-type 'array
         :null-object :null
         :false-object :false)
      (error
       (signal 'herdr-session-shared-model-error
               (list "Cannot parse herdr-app document"
                     (error-message-string err))))))
   ((herdr-session-shared-model--json-object-p value)
    (copy-tree value t))
   (t
    (signal 'herdr-session-shared-model-error
            (list "herdr-app document must be JSON text or an object"
                  value)))))

(defun herdr-session-shared-model--default-root ()
  "Return the Rust `empty_root' shape used by a Tab without root."
  '(("id" . "")
    ("type" . "row")
    ("children" . [])))

(defun herdr-session-shared-model--content (content)
  "Return normalized Content from CONTENT, preserving unknown fields."
  (unless (herdr-session-shared-model--json-object-p content)
    (signal 'herdr-session-shared-model-error
            (list "Node content is not an object" content)))
  (cond
   ((herdr-session-shared-model--cell content "terminal")
    (list :type 'terminal
          :terminal
          (herdr-session-shared-model--get content "terminal")
          :raw content
          :unknown
          (herdr-session-shared-model--unknown-fields
           content
           herdr-session-shared-model-content-known-fields)))
   ((herdr-session-shared-model--cell content "mod")
    (list :type 'mod
          :mod (herdr-session-shared-model--get content "mod")
          :props (herdr-session-shared-model--get content "props")
          :raw content
          :unknown
          (herdr-session-shared-model--unknown-fields
           content
           herdr-session-shared-model-content-known-fields)))
   ((or (herdr-session-shared-model--cell content "tab")
        (herdr-session-shared-model--cell content "context"))
    (list :type 'context
          :tab (or (herdr-session-shared-model--get content "tab")
                   (herdr-session-shared-model--get content "context"))
          :pane (herdr-session-shared-model--get content "pane")
          :raw content
          :unknown
          (herdr-session-shared-model--unknown-fields
           content
           herdr-session-shared-model-content-known-fields)))
   ((herdr-session-shared-model--cell content "agent")
    (list :type 'agent
          :agent (herdr-session-shared-model--get content "agent")
          :raw content
          :unknown
          (herdr-session-shared-model--unknown-fields
           content
           herdr-session-shared-model-content-known-fields)))
   (t
    (list :type 'unknown
          :raw content
          :unknown (copy-tree content t)))))

(defun herdr-session-shared-model--floating-item (item)
  "Return normalized floating block ITEM with source and unknown fields.
Floating blocks are layout nodes that sit over their parent; they never
become Pane tree children."
  (unless (herdr-session-shared-model--json-object-p item)
    (signal 'herdr-session-shared-model-error
            (list "Floating block is not an object" item)))
  (let ((content
         (herdr-session-shared-model--optional-json
          (herdr-session-shared-model--get item "content"))))
    (list :id (or (herdr-session-shared-model--get item "id") "")
          :content
          (and content
               (herdr-session-shared-model--content content))
          :edge
          (herdr-session-shared-model--optional-json
           (herdr-session-shared-model--get item "edge"))
          :align
          (herdr-session-shared-model--optional-json
           (herdr-session-shared-model--get item "align"))
          :peek
          (herdr-session-shared-model--optional-json
           (herdr-session-shared-model--get item "peek"))
          :size
          (herdr-session-shared-model--optional-json
           (herdr-session-shared-model--get item "size"))
          :hidden
          (eq (herdr-session-shared-model--get item "hidden") t)
          :title
          (herdr-session-shared-model--optional-json
           (herdr-session-shared-model--get item "title"))
          :raw item
          :unknown
          (herdr-session-shared-model--unknown-fields
           item herdr-session-shared-model-floating-known-fields))))

(defun herdr-session-shared-model--node (node)
  "Return normalized layout NODE with source and unknown fields.
Node order, Stack `active', `hidden', `size'/`min'/`max', `title',
`header' and floating blocks are retained so callers never re-parse raw
JSON to read shared layout structure."
  (unless (herdr-session-shared-model--json-object-p node)
    (signal 'herdr-session-shared-model-error
            (list "Layout node is not an object" node)))
  (let* ((type (herdr-session-shared-model--get node "type"))
         (children
          (herdr-session-shared-model--get node "children" []))
         (content
          (herdr-session-shared-model--get node "content"))
         (floating
          (herdr-session-shared-model--get node "floating" [])))
    (unless (member type '("block" "row" "column" "stack"))
      (signal 'herdr-session-shared-model-error
              (list "Layout node has unknown type" type)))
    (unless (herdr-session-shared-model--json-array-p children)
      (signal 'herdr-session-shared-model-error
              (list "Layout node children are not an array" children)))
    (unless (or (eq floating :null)
                (herdr-session-shared-model--json-array-p floating))
      (signal 'herdr-session-shared-model-error
              (list "Layout node floating is not an array" floating)))
    (when (and (equal type "block") (null content))
      (signal 'herdr-session-shared-model-error
              (list "Block node lacks content" node)))
    (list :id (or (herdr-session-shared-model--get node "id") "")
          :type (intern type)
          :content
          (and content
               (herdr-session-shared-model--content content))
          :children
          (mapcar #'herdr-session-shared-model--node
                  (herdr-session-shared-model--array children))
          :active
          (herdr-session-shared-model--optional-json
           (herdr-session-shared-model--get node "active"))
          :hidden
          (eq (herdr-session-shared-model--get node "hidden") t)
          :size
          (herdr-session-shared-model--optional-json
           (herdr-session-shared-model--get node "size"))
          :min
          (herdr-session-shared-model--optional-json
           (herdr-session-shared-model--get node "min"))
          :max
          (herdr-session-shared-model--optional-json
           (herdr-session-shared-model--get node "max"))
          :title
          (herdr-session-shared-model--optional-json
           (herdr-session-shared-model--get node "title"))
          :header
          (herdr-session-shared-model--optional-json
           (herdr-session-shared-model--get node "header"))
          :floating
          (if (eq floating :null)
              nil
            (mapcar #'herdr-session-shared-model--floating-item
                    (herdr-session-shared-model--array floating)))
          :pane-p (equal type "block")
          :raw node
          :unknown
          (herdr-session-shared-model--unknown-fields
           node herdr-session-shared-model-node-known-fields))))

(defun herdr-session-shared-model--tab (tab)
  "Return normalized shared TAB."
  (unless (herdr-session-shared-model--json-object-p tab)
    (signal 'herdr-session-shared-model-error
            (list "Shared tab is not an object" tab)))
  (let* ((id (or (herdr-session-shared-model--get tab "id") ""))
         (root-cell (herdr-session-shared-model--cell tab "root"))
         (root
          (if root-cell
              (cdr root-cell)
            (herdr-session-shared-model--default-root))))
    (list :id id
          :name (or (herdr-session-shared-model--get tab "name") "")
          :root (herdr-session-shared-model--node root)
          :raw tab
          :unknown
          (herdr-session-shared-model--unknown-fields
           tab herdr-session-shared-model-tab-known-fields))))

(defun herdr-session-shared-model--space (space)
  "Return normalized shared SPACE."
  (unless (herdr-session-shared-model--json-object-p space)
    (signal 'herdr-session-shared-model-error
            (list "Shared space is not an object" space)))
  (let ((tabs
         (herdr-session-shared-model--get space "tabs" [])))
    (unless (herdr-session-shared-model--json-array-p tabs)
      (signal 'herdr-session-shared-model-error
              (list "Shared space tabs are not an array" tabs)))
    (list :id (or (herdr-session-shared-model--get space "id") "")
          :name (or (herdr-session-shared-model--get space "name") "")
          :folder
          (or (herdr-session-shared-model--get space "folder") "")
          :tabs
          (mapcar #'herdr-session-shared-model--tab
                  (herdr-session-shared-model--array tabs))
          :raw space
          :unknown
          (herdr-session-shared-model--unknown-fields
           space
           herdr-session-shared-model-space-known-fields))))

(defun herdr-session-shared-model-normalize (document)
  "Normalize parsed or textual DOCUMENT into the Herdr App schema.

Missing Space/Tab/Node fields follow the Rust serde defaults.  No
default Space, Tab, Pane or Terminal is invented."
  (let ((raw (herdr-session-shared-model-parse document)))
    (when (eq raw :null)
      (setq raw nil))
    (unless (or (null raw)
                (herdr-session-shared-model--json-object-p raw))
      (signal 'herdr-session-shared-model-error
              (list "herdr-app document must be an object" raw)))
    (let ((spaces
           (if raw
               (herdr-session-shared-model--get raw "spaces" [])
             [])))
      (unless (herdr-session-shared-model--json-array-p spaces)
        (signal 'herdr-session-shared-model-error
                (list "Document spaces are not an array" spaces)))
      (list :schema 'herdr-app-document
            :raw-value (copy-tree raw t)
            :spaces
            (mapcar #'herdr-session-shared-model--space
                    (herdr-session-shared-model--array spaces))
            :unknown
            (and raw
                 (herdr-session-shared-model--unknown-fields
                  raw
                  herdr-session-shared-model-document-known-fields))))))

(defun herdr-session-shared-model--serializable (value)
  "Return VALUE with alist object keys accepted by `json-serialize'."
  (cond
   ((vectorp value)
    (vconcat
     (mapcar #'herdr-session-shared-model--serializable value)))
   ((and (listp value)
         value
         (consp (car value)))
    (mapcar
     (lambda (cell)
       (cons
        (let ((key (car cell)))
          (if (stringp key) (intern key) key))
        (herdr-session-shared-model--serializable (cdr cell))))
     value))
   (t value)))

(defun herdr-session-shared-model-serialize (document)
  "Serialize DOCUMENT without dropping known or unknown fields.

DOCUMENT may be normalized or raw.  Normalized objects serialize their
retained exact source value."
  (let ((raw
         (cond
          ((and (listp document)
                (eq (plist-get document :schema)
                    'herdr-app-document))
           (plist-get document :raw-value))
          (t
           (herdr-session-shared-model-parse document)))))
    (condition-case err
        (json-serialize
         (herdr-session-shared-model--serializable
          (cond
           ((or (null raw) (eq raw :null))
            '((spaces . [])))
           (t raw)))
         :null-object nil
         :false-object :false)
      (error
       (signal 'herdr-session-shared-model-error
               (list "Cannot serialize herdr-app document"
                     (error-message-string err)))))))

(defun herdr-session-shared-model--node-references
    (node space-id tab-id)
  "Return Terminal references below NODE in depth-first order."
  (let ((content (plist-get node :content))
        references)
    (when (and content
               (eq (plist-get content :type) 'terminal))
      (push (list :space-id space-id
                  :tab-id tab-id
                  :pane-id (plist-get node :id)
                  :node-id (plist-get node :id)
                  :terminal
                  (plist-get content :terminal))
            references))
    (dolist (child (plist-get node :children))
      (setq references
            (nconc
             references
             (herdr-session-shared-model--node-references
              child space-id tab-id))))
    (let ((floating
           (herdr-session-shared-model--get
            (plist-get node :raw) "floating" [])))
      (when (herdr-session-shared-model--json-array-p floating)
        (dolist (item
                 (herdr-session-shared-model--array floating))
          (let* ((content
                  (herdr-session-shared-model--get
                   item "content"))
                 (terminal-cell
                  (herdr-session-shared-model--cell
                   content "terminal")))
            (when terminal-cell
              (setq references
                    (nconc
                     references
                     (list
                      (list :space-id space-id
                            :tab-id tab-id
                            :pane-id
                            (or
                             (herdr-session-shared-model--get
                              item "id")
                             "")
                            :node-id
                            (or
                             (herdr-session-shared-model--get
                              item "id")
                             "")
                            :terminal (cdr terminal-cell))))))))))
    references))

(defun herdr-session-shared-model-terminal-references (document)
  "Return ordered Pane Terminal references from normalized DOCUMENT.

Each result is a plist with :space-id, :tab-id, :pane-id, :node-id and
:terminal.  These are references, not ownership or independent entities."
  (let ((document
         (if (and (listp document)
                  (eq (plist-get document :schema)
                      'herdr-app-document))
             document
           (herdr-session-shared-model-normalize document)))
        references)
    (dolist (space (plist-get document :spaces))
      (dolist (tab (plist-get space :tabs))
        (setq references
              (nconc
               references
               (herdr-session-shared-model--node-references
                (plist-get tab :root)
                (plist-get space :id)
                (plist-get tab :id))))))
    references))

(provide 'herdr-session-shared-model)

;;; herdr-session-shared-model.el ends here
