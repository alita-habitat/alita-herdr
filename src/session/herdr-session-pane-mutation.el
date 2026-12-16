;;; herdr-session-pane-mutation.el --- Pure herdr-app Pane tree mutation -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Pure structural edits for the `herdr-app' document.  This module copies the
;; raw JSON value, applies one Herdr App compatible Pane split or removal, and
;; returns the new value plus a data-only description of what was removed.  It
;; performs no I/O, owns no pending transaction and never touches a Terminal
;; address or buffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(define-error 'herdr-session-pane-mutation-error
  "Invalid Herdr Pane document mutation")

(defconst herdr-session-pane-mutation-split-orientations
  '("row" "column")
  "Accepted split orientations.
`row' places the new Pane to the right and `column' places it below.")

(defun herdr-session-pane-mutation--json-object-p (value)
  "Return non-nil when VALUE is an association-list JSON object."
  (and (listp value)
       (or (null value) (consp (car value)))))

(defun herdr-session-pane-mutation--array-p (value)
  "Return non-nil when VALUE is a JSON array representation."
  (or (vectorp value) (listp value)))

(defun herdr-session-pane-mutation--copy (value)
  "Return a deep copy of JSON VALUE including vectors and alists."
  (cond
   ((vectorp value)
    (vconcat (mapcar #'herdr-session-pane-mutation--copy value)))
   ((consp value)
    (cons (herdr-session-pane-mutation--copy (car value))
          (herdr-session-pane-mutation--copy (cdr value))))
   (t value)))

(defun herdr-session-pane-mutation--cell (object key)
  "Return OBJECT's association cell for KEY."
  (and (herdr-session-pane-mutation--json-object-p object)
       (assoc-string key object)))

(defun herdr-session-pane-mutation--get (object key &optional default)
  "Return KEY from JSON OBJECT, or DEFAULT."
  (let ((cell (herdr-session-pane-mutation--cell object key)))
    (if cell (cdr cell) default)))

(defun herdr-session-pane-mutation--set (object key value)
  "Set KEY to VALUE in mutable JSON OBJECT and return OBJECT."
  (let ((cell (herdr-session-pane-mutation--cell object key)))
    (if cell
        (setcdr cell value)
      (setcdr object (cons (car object) (cdr object)))
      (setcar object (cons key value))))
  object)

(defun herdr-session-pane-mutation--delete-key (object key)
  "Delete KEY from mutable JSON OBJECT and return OBJECT."
  (let ((cells
         (cl-remove-if
          (lambda (cell)
            (equal key (car-safe cell)))
          object)))
    (when cells
      (setcar object (car cells))
      (setcdr object (cdr cells)))
    object))

(defun herdr-session-pane-mutation--array (value)
  "Return JSON array VALUE as a list."
  (if (herdr-session-pane-mutation--array-p value)
      (append value nil)
    nil))

(defun herdr-session-pane-mutation--panes (node)
  "Return NODE's main-tree Pane blocks in document order."
  (let (panes)
    (when (equal "block" (herdr-session-pane-mutation--get node "type"))
      (push node panes))
    (dolist (child
             (herdr-session-pane-mutation--array
              (herdr-session-pane-mutation--get node "children" [])))
      (setq panes
            (nconc panes
                   (herdr-session-pane-mutation--panes child))))
    panes))

(defun herdr-session-pane-mutation--space (raw space-id)
  "Return RAW's Space with SPACE-ID, or nil."
  (cl-find-if
   (lambda (space)
     (equal space-id
            (herdr-session-pane-mutation--get space "id")))
   (herdr-session-pane-mutation--array
    (herdr-session-pane-mutation--get raw "spaces" []))))

(defun herdr-session-pane-mutation--tab (space tab-id)
  "Return SPACE's Herdr Tab with TAB-ID, or nil."
  (and space
       (cl-find-if
        (lambda (tab)
          (equal tab-id
                 (herdr-session-pane-mutation--get tab "id")))
        (herdr-session-pane-mutation--array
         (herdr-session-pane-mutation--get space "tabs" [])))))

(defun herdr-session-pane-mutation--terminal-address (node)
  "Return NODE's Terminal address when NODE carries Terminal content.
Main-tree Panes and floating blocks both use a `content.terminal' value."
  (let ((content
         (herdr-session-pane-mutation--get node "content")))
    (and (herdr-session-pane-mutation--json-object-p content)
         (let ((address
                (herdr-session-pane-mutation--get
                 content "terminal")))
           (and (stringp address)
                (not (string-empty-p address))
                address)))))

(defun herdr-session-pane-mutation--weight (node)
  "Return NODE's numeric weight, or nil for absent or pixel sizes."
  (let ((size (herdr-session-pane-mutation--get node "size")))
    (when (herdr-session-pane-mutation--json-object-p size)
      (let ((weight
             (herdr-session-pane-mutation--get size "weight")))
        (and (numberp weight) weight)))))

(defun herdr-session-pane-mutation--set-weight (node weight)
  "Set NODE's `size' to WEIGHT and return NODE."
  (herdr-session-pane-mutation--set
   node "size" (list (cons "weight" weight)))
  node)

(defun herdr-session-pane-mutation--update-weight (node weight)
  "Set NODE's `size.weight' to WEIGHT, preserving other `size' fields.
Unlike `herdr-session-pane-mutation--set-weight' this only touches the
weight cell, so a measured Pane size never drops unrelated document data."
  (let ((size (herdr-session-pane-mutation--get node "size")))
    (if (consp size)
        (herdr-session-pane-mutation--set size "weight" weight)
      (herdr-session-pane-mutation--set
       node "size" (list (cons "weight" weight)))))
  node)

(defun herdr-session-pane-mutation--hidden-p (node)
  "Return non-nil when NODE is marked hidden in the document."
  (let ((hidden (herdr-session-pane-mutation--get node "hidden")))
    (and hidden (not (eq hidden :false)))))

(defun herdr-session-pane-mutation--pixel-sized-p (node)
  "Return non-nil when NODE carries a fixed `size.px' value."
  (let ((size (herdr-session-pane-mutation--get node "size")))
    (and (herdr-session-pane-mutation--json-object-p size)
         (numberp (herdr-session-pane-mutation--get size "px")))))

(defun herdr-session-pane-mutation--child-index (node child-id)
  "Return NODE's direct child index for CHILD-ID, or nil."
  (let ((index 0)
        found)
    (dolist (child
             (herdr-session-pane-mutation--array
              (herdr-session-pane-mutation--get node "children" [])))
      (when (and (not found)
                 (equal child-id
                        (herdr-session-pane-mutation--get child "id")))
        (setq found index))
      (setq index (1+ index)))
    found))

(defun herdr-session-pane-mutation--find-parent (node target-id)
  "Return the node in NODE's subtree directly containing TARGET-ID."
  (let ((children
         (herdr-session-pane-mutation--array
          (herdr-session-pane-mutation--get node "children" []))))
    (if (cl-find-if
         (lambda (child)
           (equal target-id
                  (herdr-session-pane-mutation--get child "id")))
         children)
        node
      (cl-loop for child in children
               thereis
               (herdr-session-pane-mutation--find-parent
                child target-id)))))

(defun herdr-session-pane-mutation--find-node (node target-id)
  "Return NODE's descendant with TARGET-ID, or nil."
  (or (and (equal target-id
                  (herdr-session-pane-mutation--get node "id"))
           node)
      (cl-loop for child in
               (herdr-session-pane-mutation--array
                (herdr-session-pane-mutation--get node "children" []))
               thereis
               (herdr-session-pane-mutation--find-node
                child target-id))))

(defun herdr-session-pane-mutation--stack-child (node)
  "Return NODE's effective visible Stack child, or nil.
The `active' value selects by child id or zero-based index; a missing,
unknown or hidden selection falls back to the first visible child."
  (let* ((children
          (herdr-session-pane-mutation--array
           (herdr-session-pane-mutation--get node "children" [])))
         (active (herdr-session-pane-mutation--get node "active"))
         (selected
          (cond
           ((stringp active)
            (cl-find active children
                     :key (lambda (child)
                            (herdr-session-pane-mutation--get child "id"))
                     :test #'equal))
           ((and (integerp active)
                 (>= active 0)
                 (< active (length children)))
            (nth active children))
           (t nil))))
    (or (and selected
             (not (herdr-session-pane-mutation--hidden-p selected))
             selected)
        (cl-find-if
         (lambda (child)
           (not (herdr-session-pane-mutation--hidden-p child)))
         children))))

(defun herdr-session-pane-mutation--display-children (node)
  "Return NODE's children that take part in the display tree.
Hidden children are omitted.  A Stack contributes only its active child,
because the other Stack children have no Window and no share of the
parent's space."
  (let ((type (herdr-session-pane-mutation--get node "type")))
    (cond
     ((equal type "stack")
      (let ((child (herdr-session-pane-mutation--stack-child node)))
        (and child (list child))))
     ((member type '("row" "column"))
      (cl-remove-if
       #'herdr-session-pane-mutation--hidden-p
       (herdr-session-pane-mutation--array
        (herdr-session-pane-mutation--get node "children" []))))
     (t nil))))

(defun herdr-session-pane-mutation--new-pane (pane-id address)
  "Return a new Terminal Pane block PANE-ID referencing ADDRESS."
  (list (cons "id" pane-id)
        (cons "type" "block")
        (cons "content" (list (cons "terminal" address)))))

(defun herdr-session-pane-mutation--wrap-target
    (target new-node container-id orientation)
  "Wrap TARGET in a new ORIENTATION container with NEW-NODE.
The wrapper takes TARGET's slot size and TARGET loses its own size, matching
Herdr App's fresh split container."
  (let ((size-cell
         (herdr-session-pane-mutation--cell target "size"))
        (wrapper
         (list (cons "id" container-id)
               (cons "type" orientation)
               (cons "children" (vector target new-node)))))
    (when size-cell
      (herdr-session-pane-mutation--set
       wrapper "size"
       (herdr-session-pane-mutation--copy (cdr size-cell)))
      (herdr-session-pane-mutation--delete-key target "size"))
    wrapper))

(defun herdr-session-pane-mutation--insert-sibling
    (parent target new-node)
  "Insert NEW-NODE after TARGET in same-axis PARENT.
The new Pane and TARGET split TARGET's share, or the new Pane gets half of a
default share when TARGET uses a pixel size."
  (let* ((cell
          (herdr-session-pane-mutation--cell parent "children"))
         (children (herdr-session-pane-mutation--array (cdr cell)))
         (index
          (cl-position
           target children
           :test (lambda (needle candidate)
                   (eq needle candidate)))))
    (when index
      (let* ((target-weight
              (herdr-session-pane-mutation--weight target))
             (share (or target-weight 1.0))
             (half (/ share 2.0)))
        (when target-weight
          (herdr-session-pane-mutation--set-weight target half))
        (herdr-session-pane-mutation--set-weight new-node half)
        (setcdr
         cell
         (vconcat
          (cl-subseq children 0 (1+ index))
          (list new-node)
          (nthcdr (1+ index) children)))))
    index))

(defun herdr-session-pane-mutation--split-root
    (root target orientation new-node container-id)
  "Split TARGET in ROOT using ORIENTATION and NEW-NODE.
CONTAINER-ID names a wrapper when TARGET's parent has another axis.  Return a
cons of ROOT and non-nil when the split was applied."
  (if (equal target
             (herdr-session-pane-mutation--get root "id"))
      ;; The Tab root itself is the Pane: wrap it in place.
      (cons (herdr-session-pane-mutation--wrap-target
             root new-node container-id orientation)
            t)
    (let ((parent
           (herdr-session-pane-mutation--find-parent root target)))
      (when parent
        (let ((target-node
               (herdr-session-pane-mutation--find-node parent target)))
          (when target-node
            (if (equal orientation
                       (herdr-session-pane-mutation--get parent "type"))
                (progn
                  (herdr-session-pane-mutation--insert-sibling
                   parent target-node new-node)
                  (cons root t))
              (let* ((cell
                      (herdr-session-pane-mutation--cell
                       parent "children"))
                     (children
                      (herdr-session-pane-mutation--array (cdr cell)))
                     (index
                      (cl-position
                       target-node children
                       :test (lambda (needle candidate)
                               (eq needle candidate)))))
                (when index
                  (setq children
                        (cl-subseq children 0 index))
                  (setq children
                        (append
                         children
                         (list
                          (herdr-session-pane-mutation--wrap-target
                           target-node new-node container-id orientation))
                         (nthcdr (1+ index)
                                 (herdr-session-pane-mutation--array
                                  (cdr cell)))))
                  (setcdr cell (vconcat children))
                  (cons root t))))))))))

(defun herdr-session-pane-mutation-split
    (raw machine-id space-id tab-id target-pane-id new-pane-id
         container-id terminal-address orientation)
  "Split TARGET-PANE-ID in RAW with a new Terminal Pane.
Return a plist with `:raw', `:pane-id' and `:container-id', or nil when the
target Tab/Pane is absent.  MACHINE-ID is accepted for key documentation and
error context.  ORIENTATION is `row' (right) or `column' (down).  The result
never reuses TERMINAL-ADDRESS and never copies a buffer or Terminal reference."
  (unless (member orientation
                  herdr-session-pane-mutation-split-orientations)
    (signal 'herdr-session-pane-mutation-error
            (list "Split orientation must be row or column"
                  orientation)))
  (dolist (value (list space-id tab-id target-pane-id
                       new-pane-id container-id terminal-address))
    (unless (and (stringp value) (not (string-empty-p value)))
      (signal 'herdr-session-pane-mutation-error
              (list "Split requires non-empty stable ids and address"
                    machine-id value))))
  (unless (equal target-pane-id new-pane-id)
    (let* ((copy (herdr-session-pane-mutation--copy raw))
           (space
            (herdr-session-pane-mutation--space copy space-id))
           (tab
            (herdr-session-pane-mutation--tab space tab-id))
           (root-cell
            (and tab
                 (herdr-session-pane-mutation--cell tab "root"))))
      (when root-cell
        (let* ((root (cdr root-cell))
               (new-node
                (herdr-session-pane-mutation--new-pane
                 new-pane-id terminal-address))
               (result
                (herdr-session-pane-mutation--split-root
                 root target-pane-id orientation new-node container-id)))
          (when (cdr result)
            (setcdr root-cell (car result))
            (list :raw copy
                  :status 'applied
                  :machine-id machine-id
                  :space-id space-id
                  :tab-id tab-id
                  :pane-id new-pane-id
                  :container-id container-id
                  :terminal-address terminal-address
                  :orientation orientation)))))))

(defun herdr-session-pane-mutation--removed-pane
    (node space-id tab-id &optional floating-p)
  "Return removal metadata for NODE in SPACE-ID/TAB-ID."
  (list :space-id space-id
        :tab-id tab-id
        :pane-id (herdr-session-pane-mutation--get node "id")
        :terminal-address
        (herdr-session-pane-mutation--terminal-address node)
        :floating-p (and floating-p t)))

(defun herdr-session-pane-mutation--match-function
    (pane-id terminal-address)
  "Return a predicate matching PANE-ID or TERMINAL-ADDRESS."
  (lambda (node)
    (or (and pane-id
             (equal pane-id
                    (herdr-session-pane-mutation--get node "id")))
        (and (null pane-id)
             terminal-address
             (equal terminal-address
                    (herdr-session-pane-mutation--terminal-address
                     node))))))

(defun herdr-session-pane-mutation--adjust-neighbor-weight
    (parent index removed)
  "Give REMOVED's share to PARENT's neighbor at INDEX, matching Herdr App."
  (when (member (herdr-session-pane-mutation--get parent "type")
                '("row" "column"))
    (let* ((removed-weight
            (herdr-session-pane-mutation--weight removed))
           (children
            (herdr-session-pane-mutation--array
             (herdr-session-pane-mutation--get parent "children" [])))
           (neighbor
            (if (> index 0)
                (nth (1- index) children)
              (nth 1 children))))
      (when (and removed-weight neighbor)
        (let ((neighbor-weight
               (herdr-session-pane-mutation--weight neighbor)))
          (when neighbor-weight
            (herdr-session-pane-mutation--set-weight
             neighbor (+ neighbor-weight removed-weight))))))))

(defun herdr-session-pane-mutation--adjust-stack-active
    (parent index removed)
  "Replace PARENT Stack's removed active child at INDEX."
  (when (equal "stack"
               (herdr-session-pane-mutation--get parent "type"))
    (let ((active
           (herdr-session-pane-mutation--get parent "active")))
      (when (equal active
                   (herdr-session-pane-mutation--get removed "id"))
        (let* ((children
                (herdr-session-pane-mutation--array
                 (herdr-session-pane-mutation--get
                  parent "children" [])))
               (remaining
                (append (cl-subseq children 0 index)
                        (nthcdr (1+ index) children))))
          (herdr-session-pane-mutation--set
           parent "active"
           (herdr-session-pane-mutation--get
            (or (nth index remaining)
                (car (last remaining)))
            "id")))))))

(defun herdr-session-pane-mutation--remove-one
    (node match space-id tab-id)
  "Remove one matching child below NODE.
MATCH is the predicate.  SPACE-ID and TAB-ID label the removal.  Return the
removal metadata or nil."
  (let ((children-cell
         (herdr-session-pane-mutation--cell node "children"))
        (floating-cell
         (herdr-session-pane-mutation--cell node "floating"))
        (floating-removed nil)
        removed)
    ;; Floating blocks are addressable but never part of the display tree.
    (when (and (not removed) floating-cell)
      (let* ((items
              (herdr-session-pane-mutation--array
               (cdr floating-cell)))
             (index
              (cl-position-if match items)))
        (when index
          (setq removed (nth index items)
                floating-removed t)
          (setcdr floating-cell
                  (vconcat (cl-subseq items 0 index)
                           (nthcdr (1+ index) items))))))
    ;; Main layout children, in document order.
    (when (and (not removed) children-cell)
      (let* ((children
              (herdr-session-pane-mutation--array
               (cdr children-cell)))
             (index (cl-position-if match children)))
        (if index
            (progn
              (setq removed (nth index children))
              (herdr-session-pane-mutation--adjust-neighbor-weight
               node index removed)
              (herdr-session-pane-mutation--adjust-stack-active
               node index removed)
              (setcdr children-cell
                      (vconcat (cl-subseq children 0 index)
                               (nthcdr (1+ index) children))))
          (cl-loop for child in children
                   thereis
                   (setq removed
                         (herdr-session-pane-mutation--remove-one
                          child match space-id tab-id))))))
    (when removed
      (herdr-session-pane-mutation--removed-pane
       removed space-id tab-id floating-removed))))

(defun herdr-session-pane-mutation--collapse (node)
  "Collapse NODE's row/column children in place.
Empty row/column children vanish; a row/column left with one child gives way
to that child and inherits its slot size.  Stacks and NODE itself are kept."
  (let ((cell (herdr-session-pane-mutation--cell node "children")))
    (when cell
      (let ((children
             (herdr-session-pane-mutation--array (cdr cell))))
        (dolist (child children)
          (herdr-session-pane-mutation--collapse child))
        (unless (equal "stack"
                       (herdr-session-pane-mutation--get node "type"))
          (setq children
                (cl-remove-if
                 (lambda (child)
                   (and (member
                         (herdr-session-pane-mutation--get child "type")
                         '("row" "column"))
                        (null
                         (herdr-session-pane-mutation--array
                          (herdr-session-pane-mutation--get
                           child "children" [])))))
                 children))
          (dolist (child children)
            (when (and (member
                        (herdr-session-pane-mutation--get child "type")
                        '("row" "column"))
                       (= 1
                          (length
                           (herdr-session-pane-mutation--array
                            (herdr-session-pane-mutation--get
                             child "children" [])))))
              (let* ((only
                      (car
                       (herdr-session-pane-mutation--array
                        (herdr-session-pane-mutation--get
                         child "children" []))))
                     (size
                      (herdr-session-pane-mutation--cell child "size")))
                (setcar child (car only))
                (setcdr child (cdr only))
                (herdr-session-pane-mutation--delete-key child "size")
                (when size
                  (herdr-session-pane-mutation--set
                   child "size"
                   (herdr-session-pane-mutation--copy (cdr size))))))))
        (setcdr cell (vconcat children))))))

(defun herdr-session-pane-mutation--remove-tab
    (raw space space-id tab-id removed)
  "Remove TAB-ID from mutable SPACE in RAW and cascade an empty Space."
  (let* ((tabs-cell
          (herdr-session-pane-mutation--cell space "tabs"))
         (tabs
          (herdr-session-pane-mutation--array (cdr tabs-cell))))
    (setcdr tabs-cell
            (vconcat
             (cl-remove-if
              (lambda (tab)
                (equal tab-id
                       (herdr-session-pane-mutation--get tab "id")))
              tabs)))
    (push tab-id (plist-get removed :removed-tab-ids))
    (when (and (null
                (herdr-session-pane-mutation--array
                 (herdr-session-pane-mutation--get space "tabs" [])))
               (herdr-session-pane-mutation--space raw space-id))
      (let ((spaces-cell
             (herdr-session-pane-mutation--cell raw "spaces")))
        (setcdr spaces-cell
                (vconcat
                 (cl-remove-if
                  (lambda (candidate)
                    (equal space-id
                           (herdr-session-pane-mutation--get
                            candidate "id")))
                  (herdr-session-pane-mutation--array
                   (cdr spaces-cell)))))
        (push space-id (plist-get removed :removed-space-ids))))
    removed))

(cl-defun herdr-session-pane-mutation-remove
    (raw &key pane-id terminal-address)
  "Remove Pane PANE-ID or every Pane referencing TERMINAL-ADDRESS from RAW.
Return a plist with `:raw', `:changed-p', `:removed-panes',
`:removed-tab-ids' and `:removed-space-ids'.  Empty Tabs and Spaces are
removed according to the Herdr App cascade.  Repeating the call on the result
is a no-op."
  (unless (or pane-id terminal-address)
    (signal 'herdr-session-pane-mutation-error
            '("Pane removal needs a pane id or Terminal address")))
  (let ((copy (herdr-session-pane-mutation--copy raw))
        (match
         (herdr-session-pane-mutation--match-function
          pane-id terminal-address))
        (removed (list :removed-panes nil
                       :removed-tab-ids nil
                       :removed-space-ids nil))
        changed)
    (dolist (space
             (herdr-session-pane-mutation--array
              (herdr-session-pane-mutation--get copy "spaces" [])))
      (let ((space-id
             (herdr-session-pane-mutation--get space "id")))
        (dolist (tab
                 (herdr-session-pane-mutation--array
                  (herdr-session-pane-mutation--get
                   space "tabs" [])))
          (let* ((tab-id
                  (herdr-session-pane-mutation--get tab "id"))
                 (root-cell
                  (herdr-session-pane-mutation--cell tab "root")))
            (when root-cell
              (let ((removal nil)
                    (root-removed-p
                     (funcall match (cdr root-cell))))
                (if root-removed-p
                    (progn
                      (push
                       (herdr-session-pane-mutation--removed-pane
                        (cdr root-cell) space-id tab-id)
                       (plist-get removed :removed-panes))
                      (setq removal t))
                  (while
                      (setq removal
                            (herdr-session-pane-mutation--remove-one
                             (cdr root-cell) match space-id tab-id))
                    (push removal (plist-get removed :removed-panes))
                    (setq changed t)))
                (when (or root-removed-p
                          (null
                           (herdr-session-pane-mutation--panes
                            (cdr root-cell))))
                  (herdr-session-pane-mutation--remove-tab
                   copy space space-id tab-id removed)
                  (setq changed t))
                (unless root-removed-p
                  (herdr-session-pane-mutation--collapse
                   (cdr root-cell)))))))))
    (list :raw copy
          :changed-p (and changed t)
          :removed-panes
          (nreverse (plist-get removed :removed-panes))
          :removed-tab-ids
          (nreverse (plist-get removed :removed-tab-ids))
          :removed-space-ids
          (nreverse (plist-get removed :removed-space-ids)))))

;;;; Measured Pane sizes

(defun herdr-session-pane-mutation--geometry-split-type (geometry)
  "Return GEOMETRY's row/column split type symbol, or nil for a leaf."
  (let ((type (plist-get geometry :type)))
    (and (memq type '(row column)) type)))

(defun herdr-session-pane-mutation--geometry-extent (geometry parent-type)
  "Return GEOMETRY's extent along PARENT-TYPE's split axis."
  (pcase parent-type
    ('row (plist-get geometry :width))
    ('column (plist-get geometry :height))
    (_ (plist-get geometry :width))))

(defun herdr-session-pane-mutation--integer-weights (extents)
  "Return integer weights for EXTENTS that keep their exact ratio.
A common divisor is removed, so 3:1 stays 3 and 1 instead of becoming a
fraction of the parent."
  (let ((divisor (apply #'cl-gcd extents)))
    (mapcar (lambda (extent) (/ extent divisor)) extents)))

(defun herdr-session-pane-mutation--apply-sibling-weights
    (children geometries parent-type changed)
  "Write integer weights for CHILDREN measured by GEOMETRIES.
All siblings are updated together.  A parent containing a fixed `px' child
keeps its share model untouched.  CHANGED is a cons cell whose car records
an actual difference.  Return non-nil when the group is display-safe."
  (if (cl-find-if #'herdr-session-pane-mutation--pixel-sized-p children)
      t
    (let ((extents
           (mapcar
            (lambda (geometry)
              (herdr-session-pane-mutation--geometry-extent
               geometry parent-type))
            geometries)))
      (if (not (cl-every (lambda (extent)
                           (and (integerp extent) (> extent 0)))
                         extents))
          t
        (let ((weights
               (herdr-session-pane-mutation--integer-weights extents)))
          (cl-mapc
           (lambda (child weight)
             (unless (equal weight
                            (herdr-session-pane-mutation--weight child))
               (setcar changed t)
               (herdr-session-pane-mutation--update-weight
                child weight)))
           children weights)
          t)))))

(defun herdr-session-pane-mutation--sync-sizes-node
    (node geometry parent-type changed)
  "Validate NODE against GEOMETRY and write its children's integer weights.
PARENT-TYPE is the enclosing row/column type.  Return non-nil when NODE and
GEOMETRY describe the same displayed tree, so no sibling group is written
against a mismatched structure."
  (let ((type (herdr-session-pane-mutation--get node "type")))
    (cond
     ((equal type "block")
      (equal (herdr-session-pane-mutation--get node "id")
             (plist-get geometry :pane-id)))
     ((equal type "stack")
      (let ((child
             (car (herdr-session-pane-mutation--display-children node))))
        (and child
             (herdr-session-pane-mutation--sync-sizes-node
              child geometry parent-type changed))))
     ((member type '("row" "column"))
      (let ((children
             (herdr-session-pane-mutation--display-children node))
            (geometry-type
             (herdr-session-pane-mutation--geometry-split-type geometry)))
        (cond
         ((null children) t)
         ((null (cdr children))
          (herdr-session-pane-mutation--sync-sizes-node
           (car children) geometry parent-type changed))
         ((null geometry-type) nil)
         ((not (equal (symbol-name geometry-type) type)) nil)
         (t
          (let ((geometries (plist-get geometry :children)))
            (if (not (and (listp geometries)
                          (= (length children) (length geometries))))
                nil
              (if (cl-every
                   (lambda (child child-geometry)
                     (herdr-session-pane-mutation--sync-sizes-node
                      child child-geometry (intern type) changed))
                   children geometries)
                  (herdr-session-pane-mutation--apply-sibling-weights
                   children geometries (intern type) changed)
                nil)))))))
     (t nil))))

(defun herdr-session-pane-mutation-sync-sizes
    (raw space-id tab-id geometry)
  "Return RAW with displayed Pane weights measured from GEOMETRY.
GEOMETRY is a Pane Host window tree: leaves carry `:pane-id', `:width' and
`:height'; `row' and `column' nodes carry `:children'.  Only `size.weight'
is written, and only when every visible sibling in a parent already shares
an integer-or-absent weight model.  A parent with a fixed `px' child, a
hidden child count mismatch or a different visible structure is left
untouched.  Return a plist with `:raw' and `:changed-p'."
  (let* ((copy (herdr-session-pane-mutation--copy raw))
         (space (herdr-session-pane-mutation--space copy space-id))
         (tab (herdr-session-pane-mutation--tab space tab-id))
         (root-cell
          (and tab
               (herdr-session-pane-mutation--cell tab "root")))
         (changed (list nil)))
    (if (and root-cell
             geometry
             (herdr-session-pane-mutation--sync-sizes-node
              (cdr root-cell) geometry nil changed))
        (list :raw (if (car changed) copy raw)
              :changed-p (and (car changed) t))
      (list :raw raw :changed-p nil))))

;;;; Measured Pane structure

(defun herdr-session-pane-mutation--geometry-shape (geometry)
  "Return GEOMETRY's structural shape, or nil for an unidentified leaf."
  (let ((type (herdr-session-pane-mutation--geometry-split-type geometry)))
    (if type
        (let ((children
               (mapcar #'herdr-session-pane-mutation--geometry-shape
                       (plist-get geometry :children))))
          (and (cl-every #'identity children)
               (cons type children)))
      (let ((pane-id (plist-get geometry :pane-id)))
        (and (stringp pane-id)
             (not (string-empty-p pane-id))
             (list 'leaf pane-id))))))

(defun herdr-session-pane-mutation--view (node)
  "Return NODE's displayed structural view, or nil when it is incomplete.
Visible Panes and Stacks are leaves for structure purposes.  A Stack is
atomic so rebuilding never changes its `active' child.  A row/column with
one visible child is transparent, matching the projected Window tree."
  (let ((type (herdr-session-pane-mutation--get node "type")))
    (cond
     ((equal type "block")
      (let ((id (herdr-session-pane-mutation--get node "id")))
        (and (stringp id)
             (not (string-empty-p id))
             (list :kind 'pane :pane-id id :node node))))
     ((equal type "stack")
      (let ((child (herdr-session-pane-mutation--stack-child node)))
        (and child
             (let ((id (herdr-session-pane-mutation--get child "id")))
               (and (stringp id)
                    (list :kind 'stack :pane-id id :node node))))))
     ((member type '("row" "column"))
      (let ((views
             (mapcar #'herdr-session-pane-mutation--view
                     (herdr-session-pane-mutation--display-children node))))
        (cond
         ((memq nil views) nil)
         ((null views) (list :kind 'empty))
         ((null (cdr views)) (car views))
         (t (list :kind (intern type)
                  :node node
                  :children views)))))
     (t (list :kind 'empty)))))

(defun herdr-session-pane-mutation--view-shape (view)
  "Return VIEW's comparable structural shape."
  (pcase (plist-get view :kind)
    ((or 'pane 'stack) (list 'leaf (plist-get view :pane-id)))
    ('row (cons 'row
                (mapcar #'herdr-session-pane-mutation--view-shape
                        (plist-get view :children))))
    ('column (cons 'column
                   (mapcar #'herdr-session-pane-mutation--view-shape
                           (plist-get view :children))))
    (_ (list 'leaf nil))))

(defun herdr-session-pane-mutation--view-pane-ids (view)
  "Return VIEW's visible Pane ids."
  (let (ids)
    (cl-labels ((walk (current)
                  (pcase (plist-get current :kind)
                    ((or 'pane 'stack)
                     (push (plist-get current :pane-id) ids))
                    ((or 'row 'column)
                     (dolist (child (plist-get current :children))
                       (walk child))))))
      (walk view))
    (sort ids #'string<)))

(defun herdr-session-pane-mutation--geometry-pane-ids (geometry)
  "Return GEOMETRY's leaf Pane ids."
  (let (ids)
    (cl-labels ((walk (current)
                  (if (herdr-session-pane-mutation--geometry-split-type
                       current)
                      (dolist (child (plist-get current :children))
                        (walk child))
                    (push (plist-get current :pane-id) ids))))
      (walk geometry))
    (sort ids #'string<)))

(defun herdr-session-pane-mutation--hidden-in-tree-p (node)
  "Return non-nil when NODE or a descendant Pane node is hidden."
  (or (herdr-session-pane-mutation--hidden-p node)
      (cl-find-if
       #'herdr-session-pane-mutation--hidden-in-tree-p
       (herdr-session-pane-mutation--array
        (herdr-session-pane-mutation--get node "children" [])))))

(defun herdr-session-pane-mutation--view-index (view)
  "Return a Pane id to document node table for VIEW."
  (let ((table (make-hash-table :test #'equal)))
    (cl-labels ((walk (current)
                  (pcase (plist-get current :kind)
                    ((or 'pane 'stack)
                     (puthash (plist-get current :pane-id)
                              (plist-get current :node)
                              table))
                    ((or 'row 'column)
                     (dolist (child (plist-get current :children))
                       (walk child))))))
      (walk view))
    table))

(defun herdr-session-pane-mutation--view-containers (view)
  "Return VIEW's row and column document nodes in document order."
  (let (rows columns)
    (cl-labels ((walk (current)
                  (pcase (plist-get current :kind)
                    ('row
                     (push (plist-get current :node) rows)
                     (dolist (child (plist-get current :children))
                       (walk child)))
                    ('column
                     (push (plist-get current :node) columns)
                     (dolist (child (plist-get current :children))
                       (walk child))))))
      (walk view))
    (list (cons 'row (nreverse rows))
          (cons 'column (nreverse columns)))))

(defun herdr-session-pane-mutation--rebuild-view
    (geometry index pools new-id)
  "Rebuild GEOMETRY from INDEX and POOLS, creating ids with NEW-ID.
Reused container nodes keep their id, size and every unrelated field; only
their children array follows the new structure."
  (let ((type (herdr-session-pane-mutation--geometry-split-type geometry)))
    (if type
        (let* ((cell (assoc type pools))
               (children
                (mapcar
                 (lambda (child)
                   (herdr-session-pane-mutation--rebuild-view
                    child index pools new-id))
                 (plist-get geometry :children)))
               (node (or (car (cdr cell))
                         (progn
                           (unless (functionp new-id)
                             (signal 'herdr-session-pane-mutation-error
                                     '("Structure change needs new ids")))
                           (list (cons "id" (funcall new-id))
                                 (cons "type" (symbol-name type)))))))
          (setcdr cell (cdr (cdr cell)))
          (herdr-session-pane-mutation--set
           node "children" (vconcat children))
          node)
      (or (gethash (plist-get geometry :pane-id) index)
          (signal 'herdr-session-pane-mutation-error
                  (list "Measured Pane is absent from the document"
                        (plist-get geometry :pane-id)))))))

(defun herdr-session-pane-mutation-sync-structure
    (raw space-id tab-id geometry &optional new-id)
  "Return RAW's Tab tree rebuilt to match measured GEOMETRY.
GEOMETRY is a Pane Host tree.  `row' maps to a left/right split and
`column' to an up/down split.  Each visible Pane or Stack node is moved as a
whole, so a Stack keeps its `active' child and hidden Stack children.  Rows
and columns are reused in order, keeping their ids, `size' and unknown
fields; NEW-ID supplies an id only when the new structure needs an extra
container.  The Tab is left untouched when the shape already matches, when
Panes appear on only one side, or when the document hides part of the tree.
Return a plist with `:raw' and `:changed-p'."
  (let* ((copy (herdr-session-pane-mutation--copy raw))
         (space (herdr-session-pane-mutation--space copy space-id))
         (tab (herdr-session-pane-mutation--tab space tab-id))
         (root-cell
          (and tab
               (herdr-session-pane-mutation--cell tab "root"))))
    (if (not root-cell)
        (list :raw raw :changed-p nil)
      (let* ((root (cdr root-cell))
             (view
              (and (not
                    (herdr-session-pane-mutation--hidden-in-tree-p root))
                   (herdr-session-pane-mutation--view root)))
             (shape
              (and view
                   (herdr-session-pane-mutation--view-shape view)))
             (geometry-shape
              (herdr-session-pane-mutation--geometry-shape geometry)))
        (if (or (null view)
                (null geometry-shape)
                (equal shape geometry-shape)
                (not (equal
                      (herdr-session-pane-mutation--view-pane-ids view)
                      (herdr-session-pane-mutation--geometry-pane-ids
                       geometry))))
            (list :raw raw :changed-p nil)
          (let* ((index
                  (herdr-session-pane-mutation--view-index view))
                 (pools
                  (herdr-session-pane-mutation--view-containers view))
                 (new-root
                  (condition-case nil
                      (herdr-session-pane-mutation--rebuild-view
                       geometry index pools new-id)
                    (herdr-session-pane-mutation-error nil))))
            (if new-root
                (progn
                  (setcdr root-cell new-root)
                  (list :raw copy :changed-p t))
              (list :raw raw :changed-p nil))))))))

(defun herdr-session-pane-mutation-terminal-references (raw address)
  "Return every Pane reference to terminal ADDRESS in RAW.
Each result has `:space-id', `:tab-id', `:pane-id' and `:terminal-address'."
  (let (references)
    (dolist (space
             (herdr-session-pane-mutation--array
              (herdr-session-pane-mutation--get raw "spaces" [])))
      (let ((space-id
             (herdr-session-pane-mutation--get space "id")))
        (dolist (tab
                 (herdr-session-pane-mutation--array
                  (herdr-session-pane-mutation--get space "tabs" [])))
          (let ((tab-id
                 (herdr-session-pane-mutation--get tab "id")))
            (cl-labels
                ((walk (node)
                   (when (equal address
                                (herdr-session-pane-mutation--terminal-address
                                 node))
                     (push
                      (herdr-session-pane-mutation--removed-pane
                       node space-id tab-id)
                      references))
                   (dolist (child
                            (herdr-session-pane-mutation--array
                             (herdr-session-pane-mutation--get
                              node "children" [])))
                     (walk child))
                   (dolist (item
                            (herdr-session-pane-mutation--array
                             (herdr-session-pane-mutation--get
                              node "floating" [])))
                     (when (equal address
                                  (herdr-session-pane-mutation--terminal-address
                                   item))
                       (push
                        (herdr-session-pane-mutation--removed-pane
                         item space-id tab-id t)
                        references)))))
              (let ((root-cell
                     (herdr-session-pane-mutation--cell tab "root")))
                (when root-cell
                  (walk (cdr root-cell)))))))))
    (nreverse references)))

(defun herdr-session-pane-mutation-pane-present-p
    (raw space-id tab-id pane-id &optional terminal-address)
  "Return non-nil when RAW's TAB-ID still contains PANE-ID.
When TERMINAL-ADDRESS is non-nil the Pane must also reference it.  A nil
PANE-ID matches any Pane in the Tab that references TERMINAL-ADDRESS."
  (let* ((space
          (herdr-session-pane-mutation--space raw space-id))
         (tab
          (herdr-session-pane-mutation--tab space tab-id))
         (root-cell
          (and tab
               (herdr-session-pane-mutation--cell tab "root")))
         (matches
          (and root-cell
               (herdr-session-pane-mutation-terminal-references
                raw (or terminal-address "")))))
    (cond
     ((null root-cell) nil)
     (pane-id
      (let ((node
             (herdr-session-pane-mutation--find-node
              (cdr root-cell) pane-id)))
        (and node
             (or (null terminal-address)
                 (equal terminal-address
                        (herdr-session-pane-mutation--terminal-address
                         node)))
             t)))
     (terminal-address
      (cl-find-if
       (lambda (reference)
         (and (equal space-id (plist-get reference :space-id))
              (equal tab-id (plist-get reference :tab-id))))
       matches))
     (t nil))))

(provide 'herdr-session-pane-mutation)

;;; herdr-session-pane-mutation.el ends here
