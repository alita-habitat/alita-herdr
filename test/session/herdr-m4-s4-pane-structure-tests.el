;;; herdr-m4-s4-pane-structure-tests.el --- M4-S4 window structure write-back tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 9 coverage for rebuilding the document Tab tree from the real Emacs
;; Window tree: `row' is left/right, `column' is up/down, leaf Pane nodes and
;; Stack nodes move as whole document nodes, and an unchanged shape writes
;; nothing.  Hidden document content and Pane set mismatches stay untouched.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-session-pane-mutation)
(require 'herdr-app)

(defun herdr-m4-s4-structure--block (id address &optional weight)
  "Return a Terminal Pane ID at ADDRESS with WEIGHT."
  (append
   (list (cons "id" id)
         (cons "type" "block")
         (cons "content" (list (cons "terminal" address))))
   (when weight
     (list (cons "size" (list (cons "weight" weight)))))))

(defun herdr-m4-s4-structure--container (id type children &optional size)
  "Return a container ID of TYPE with CHILDREN and SIZE."
  (append
   (list (cons "id" id)
         (cons "type" type)
         (cons "children" (vconcat children)))
   (when size
     (list (cons "size" size)))))

(defun herdr-m4-s4-structure--document (root)
  "Return a raw document whose only Tab root is ROOT."
  (list
   (cons "custom-document" "preserved")
   (cons
    "spaces"
    (vector
     (list (cons "id" "space-a")
           (cons "name" "Space A")
           (cons "folder" "/tmp")
           (cons "tabs"
                 (vector
                  (list (cons "id" "tab-a")
                        (cons "name" "main")
                        (cons "root" root)))))))))

(defun herdr-m4-s4-structure--leaf (id width height)
  "Return a leaf geometry for ID with WIDTH and HEIGHT."
  (list :pane-id id :width width :height height))

(defun herdr-m4-s4-structure--split (type width height children)
  "Return a TYPE geometry with WIDTH, HEIGHT and CHILDREN."
  (list :type type :width width :height height :children children))

(defun herdr-m4-s4-structure--weight (raw id)
  "Return RAW's node ID weight."
  (let ((node (herdr-m4-s4-structure--node raw id)))
    (cdr (assoc "weight" (cdr (assoc "size" node))))))

(defun herdr-m4-s4-structure--root (raw)
  "Return RAW's only Tab root."
  (let* ((space (car (append (cdr (assoc "spaces" raw)) nil)))
         (tab (car (append (cdr (assoc "tabs" space)) nil))))
    (cdr (assoc "root" tab))))

(defun herdr-m4-s4-structure--node (raw id)
  "Return RAW's node ID."
  (herdr-session-pane-mutation--find-node
   (herdr-m4-s4-structure--root raw) id))

(defun herdr-m4-s4-structure--shape (node)
  "Return NODE's displayed shape with Pane and container ids.
A Stack is one leaf identified by its active child, matching the Window
tree that shows only the active child."
  (let ((type (cdr (assoc "type" node))))
    (cond
     ((equal type "block") (list 'leaf (cdr (assoc "id" node))))
     ((equal type "stack") (list 'leaf (cdr (assoc "active" node))))
     (t
      (cons (intern type)
            (mapcar #'herdr-m4-s4-structure--shape
                    (append (cdr (assoc "children" node)) nil)))))))

(defun herdr-m4-s4-structure--sync (raw geometry &optional new-id)
  "Synchronize RAW's structure from GEOMETRY."
  (herdr-session-pane-mutation-sync-structure
   raw "space-a" "tab-a" geometry new-id))

(ert-deftest herdr-m4-s4-structure-swap-reorders-only-children ()
  "A same-parent swap reorders children and keeps every node identity."
  (let* ((raw
          (herdr-m4-s4-structure--document
           (herdr-m4-s4-structure--container
            "root" "row"
            (list
             (herdr-m4-s4-structure--block
              "pane-a" "terminal-a" (cons "weight" 1))
             (herdr-m4-s4-structure--block
              "pane-b" "terminal-b" (cons "weight" 1))))))
         (geometry
          (herdr-m4-s4-structure--split
           'row 160 40
           (list (herdr-m4-s4-structure--leaf "pane-b" 120 40)
                 (herdr-m4-s4-structure--leaf "pane-a" 40 40))))
         (result (herdr-m4-s4-structure--sync raw geometry))
         (value (plist-get result :raw)))
    (should (plist-get result :changed-p))
    (should (equal '(row (leaf "pane-b") (leaf "pane-a"))
                   (herdr-m4-s4-structure--shape
                    (herdr-m4-s4-structure--root value))))
    ;; Node identity, content and unrelated fields survive.
    (should (equal "terminal-a"
                   (cdr (assoc "terminal"
                               (cdr (assoc "content"
                                           (herdr-m4-s4-structure--node
                                            value "pane-a")))))))
    (should (equal "preserved"
                   (cdr (assoc "custom-document" value))))
    (should (equal "root"
                   (cdr (assoc "id"
                               (herdr-m4-s4-structure--root value)))))))

(ert-deftest herdr-m4-s4-structure-cross-parent-move-keeps-nodes ()
  "Moving Panes across parents reuses the existing row and column nodes."
  (let* ((raw
          (herdr-m4-s4-structure--document
           (herdr-m4-s4-structure--container
            "root" "row"
            (list
             (herdr-m4-s4-structure--container
              "column-1" "column"
              (list (herdr-m4-s4-structure--block
                     "pane-a" "terminal-a" (cons "weight" 1))
                    (herdr-m4-s4-structure--block
                     "pane-b" "terminal-b" (cons "weight" 1))))
             (herdr-m4-s4-structure--block
              "pane-c" "terminal-c" (cons "weight" 1))))))
         ;; Window tree after swapping pane-a and pane-c.
         (geometry
          (herdr-m4-s4-structure--split
           'row 200 40
           (list
            (herdr-m4-s4-structure--split
             'column 100 40
             (list (herdr-m4-s4-structure--leaf "pane-c" 100 20)
                   (herdr-m4-s4-structure--leaf "pane-b" 100 20)))
            (herdr-m4-s4-structure--leaf "pane-a" 100 40))))
         (value (plist-get (herdr-m4-s4-structure--sync raw geometry) :raw)))
    (should (equal '(row (column (leaf "pane-c") (leaf "pane-b"))
                        (leaf "pane-a"))
                   (herdr-m4-s4-structure--shape
                    (herdr-m4-s4-structure--root value))))
    ;; Container ids and their size cells are reused, not regenerated.
    (should (herdr-m4-s4-structure--node value "column-1"))
    (should (equal "root"
                   (cdr (assoc "id"
                               (herdr-m4-s4-structure--root value)))))))

(ert-deftest herdr-m4-s4-structure-unchanged-shape-writes-nothing ()
  "An identical Window tree produces no document change."
  (let* ((raw
          (herdr-m4-s4-structure--document
           (herdr-m4-s4-structure--container
            "root" "row"
            (list (herdr-m4-s4-structure--block "pane-a" "terminal-a")
                  (herdr-m4-s4-structure--block "pane-b" "terminal-b")))))
         (geometry
          (herdr-m4-s4-structure--split
           'row 160 40
           (list (herdr-m4-s4-structure--leaf "pane-a" 80 40)
                 (herdr-m4-s4-structure--leaf "pane-b" 80 40))))
         (result (herdr-m4-s4-structure--sync raw geometry)))
    (should-not (plist-get result :changed-p))
    (should (eq raw (plist-get result :raw)))))

(ert-deftest herdr-m4-s4-structure-stack-moves-whole-and-keeps-active ()
  "A Stack moves as one node and never changes its active child."
  (let* ((stack
          (append
           (herdr-m4-s4-structure--container
            "stack-1" "stack"
            (list (herdr-m4-s4-structure--block "pane-a" "terminal-a")
                  (herdr-m4-s4-structure--block "pane-b" "terminal-b")))
           (list (cons "active" "pane-a"))))
         (raw
          (herdr-m4-s4-structure--document
           (herdr-m4-s4-structure--container
            "root" "row"
            (list stack
                  (herdr-m4-s4-structure--block
                   "pane-c" "terminal-c")))))
         ;; The Stack's Window and pane-c swap positions.
         (geometry
          (herdr-m4-s4-structure--split
           'row 160 40
           (list (herdr-m4-s4-structure--leaf "pane-c" 80 40)
                 (herdr-m4-s4-structure--leaf "pane-a" 80 40))))
         (value (plist-get (herdr-m4-s4-structure--sync raw geometry) :raw))
         (stack-node (herdr-m4-s4-structure--node value "stack-1")))
    (should (equal '(row (leaf "pane-c") (leaf "pane-a"))
                   (herdr-m4-s4-structure--shape
                    (herdr-m4-s4-structure--root value))))
    (should stack-node)
    (should (equal "pane-a" (cdr (assoc "active" stack-node))))
    (should (equal '("pane-a" "pane-b")
                   (mapcar (lambda (child) (cdr (assoc "id" child)))
                           (append (cdr (assoc "children" stack-node))
                                   nil))))))

(ert-deftest herdr-m4-s4-structure-pane-set-mismatch-writes-nothing ()
  "A Window Pane absent from the document leaves the Tab untouched."
  (let* ((raw
          (herdr-m4-s4-structure--document
           (herdr-m4-s4-structure--container
            "root" "row"
            (list (herdr-m4-s4-structure--block "pane-a" "terminal-a")
                  (herdr-m4-s4-structure--block "pane-b" "terminal-b")))))
         (geometry
          (herdr-m4-s4-structure--split
           'row 160 40
           (list (herdr-m4-s4-structure--leaf "pane-a" 80 40)
                 (herdr-m4-s4-structure--leaf "pane-x" 80 40))))
         (result (herdr-m4-s4-structure--sync raw geometry)))
    (should-not (plist-get result :changed-p))
    (should (eq raw (plist-get result :raw)))))

(ert-deftest herdr-m4-s4-structure-hidden-document-is-not-rebuilt ()
  "A Tab containing hidden Panes is never rebuilt from the visible tree."
  (let* ((raw
          (herdr-m4-s4-structure--document
           (herdr-m4-s4-structure--container
            "root" "row"
            (list
             (herdr-m4-s4-structure--block "pane-a" "terminal-a")
             (append
              (herdr-m4-s4-structure--block "pane-b" "terminal-b")
              (list (cons "hidden" t)))))))
         (geometry
          (herdr-m4-s4-structure--split
           'row 160 40
           (list (herdr-m4-s4-structure--leaf "pane-a" 80 40)
                 (herdr-m4-s4-structure--leaf "pane-b" 80 40))))
         (result (herdr-m4-s4-structure--sync raw geometry)))
    (should-not (plist-get result :changed-p))
    (should (eq raw (plist-get result :raw)))))

(ert-deftest herdr-m4-s4-structure-new-orientation-needs-a-fresh-container ()
  "A row that becomes a column reuses nothing and asks for one new id."
  (let* ((raw
          (herdr-m4-s4-structure--document
           (herdr-m4-s4-structure--container
            "root" "row"
            (list (herdr-m4-s4-structure--block
                   "pane-a" "terminal-a" (cons "weight" 1))
                  (herdr-m4-s4-structure--block
                   "pane-b" "terminal-b" (cons "weight" 1))))))
         (geometry
          (herdr-m4-s4-structure--split
           'column 100 40
           (list (herdr-m4-s4-structure--leaf "pane-a" 100 20)
                 (herdr-m4-s4-structure--leaf "pane-b" 100 20))))
         (result
          (herdr-m4-s4-structure--sync
           raw geometry (lambda () "container-new")))
         (value (plist-get result :raw)))
    (should (plist-get result :changed-p))
    (should (equal '(column (leaf "pane-a") (leaf "pane-b"))
                   (herdr-m4-s4-structure--shape
                    (herdr-m4-s4-structure--root value))))
    (should (equal "container-new"
                   (cdr (assoc "id"
                               (herdr-m4-s4-structure--root value)))))))

(ert-deftest herdr-m4-s4-structure-without-id-source-writes-nothing ()
  "A required new container without an id source leaves the document alone."
  (let* ((raw
          (herdr-m4-s4-structure--document
           (herdr-m4-s4-structure--container
            "root" "row"
            (list (herdr-m4-s4-structure--block "pane-a" "terminal-a")
                  (herdr-m4-s4-structure--block "pane-b" "terminal-b")))))
         (geometry
          (herdr-m4-s4-structure--split
           'column 100 40
           (list (herdr-m4-s4-structure--leaf "pane-a" 100 20)
                 (herdr-m4-s4-structure--leaf "pane-b" 100 20))))
         (result (herdr-m4-s4-structure--sync raw geometry)))
    (should-not (plist-get result :changed-p))
    (should (eq raw (plist-get result :raw)))))

(ert-deftest herdr-m4-s4-structure-app-value-applies-both-fields ()
  "The App seam writes reordered children and measured integer weights once."
  (let* ((target
          (list :raw
                (herdr-m4-s4-structure--document
                 (herdr-m4-s4-structure--container
                  "root" "row"
                  (list (herdr-m4-s4-structure--block
                         "pane-a" "terminal-a" (cons "weight" 1))
                        (herdr-m4-s4-structure--block
                         "pane-b" "terminal-b" (cons "weight" 1)))))
                :space-id "space-a"
                :tab-id "tab-a"
                :geometry
                (herdr-m4-s4-structure--split
                 'row 160 40
                 (list (herdr-m4-s4-structure--leaf "pane-b" 120 40)
                       (herdr-m4-s4-structure--leaf "pane-a" 40 40)))))
         (value-change (herdr-app--pane-layout-value target))
         (value (car value-change))
         (root (herdr-m4-s4-structure--root value)))
    (should (cdr value-change))
    (should (equal '(row (leaf "pane-b") (leaf "pane-a"))
                   (herdr-m4-s4-structure--shape root)))
    (should (= 3 (herdr-m4-s4-structure--weight value "pane-b")))
    (should (= 1 (herdr-m4-s4-structure--weight value "pane-a")))
    (should (equal "preserved"
                   (cdr (assoc "custom-document" value))))))

(provide 'herdr-m4-s4-pane-structure-tests)
;;; herdr-m4-s4-pane-structure-tests.el ends here
