;;; herdr-m4-s4-pane-size-tests.el --- M4-S4 measured Pane size tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 4 coverage for writing real Emacs Pane geometry back to the shared
;; `herdr-app' document.  The tests work on raw document values and pure
;; geometry descriptors: integer weights preserve the measured ratio, every
;; visible sibling in one parent is updated together, unchanged sizes produce
;; no write, and fixed pixel siblings keep their share model.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-session-pane-mutation)

(defun herdr-m4-s4-size--block (id address &optional size)
  "Return a Terminal Pane ID referencing ADDRESS with SIZE."
  (append
   (list (cons "id" id)
         (cons "type" "block")
         (cons "content" (list (cons "terminal" address))))
   (when size
     (list (cons "size" size)))))

(defun herdr-m4-s4-size--container (id type children &optional size)
  "Return a container ID of TYPE with CHILDREN and SIZE."
  (append
   (list (cons "id" id)
         (cons "type" type)
         (cons "children" (vconcat children)))
   (when size
     (list (cons "size" size)))))

(defun herdr-m4-s4-size--tab (id root)
  "Return a Tab ID with ROOT."
  (list (cons "id" id)
        (cons "name" "main")
        (cons "root" root)))

(defun herdr-m4-s4-size--document (root)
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
                  (herdr-m4-s4-size--tab "tab-a" root))))))))

(defun herdr-m4-s4-size--leaf (pane-id width height)
  "Return a leaf geometry for PANE-ID with WIDTH and HEIGHT."
  (list :pane-id pane-id :width width :height height))

(defun herdr-m4-s4-size--split (type width height children)
  "Return a TYPE geometry with WIDTH, HEIGHT and CHILDREN."
  (list :type type :width width :height height :children children))

(defun herdr-m4-s4-size--root (raw)
  "Return RAW's only Tab root."
  (let* ((space (car (append (cdr (assoc "spaces" raw)) nil)))
         (tab (car (append (cdr (assoc "tabs" space)) nil))))
    (cdr (assoc "root" tab))))

(defun herdr-m4-s4-size--node (raw id)
  "Return RAW's node ID."
  (herdr-session-pane-mutation--find-node
   (herdr-m4-s4-size--root raw) id))

(defun herdr-m4-s4-size--ids (node)
  "Return NODE's id and its descendants' ids in document order."
  (let (ids)
    (cl-labels ((walk (current)
                  (push (cdr (assoc "id" current)) ids)
                  (dolist (child
                           (append (cdr (assoc "children" current)) nil))
                    (walk child))))
      (walk node))
    (nreverse ids)))

(defun herdr-m4-s4-size--weight (raw id)
  "Return RAW's node ID weight, or nil."
  (let* ((node (herdr-m4-s4-size--node raw id))
         (size (cdr (assoc "size" node))))
    (cdr (assoc "weight" size))))

(defun herdr-m4-s4-size--sync (raw geometry)
  "Synchronize RAW sizes from GEOMETRY."
  (herdr-session-pane-mutation-sync-sizes
   raw "space-a" "tab-a" geometry))

(ert-deftest herdr-m4-s4-size-writes-integer-ratio-to-all-siblings ()
  "A 3:1 Window ratio becomes integer weights 3 and 1, not fractions."
  (let* ((raw
          (herdr-m4-s4-size--document
           (herdr-m4-s4-size--container
            "root" "row"
            (list (herdr-m4-s4-size--block
                   "pane-a" "terminal-a"
                   (list (cons "weight" 0.5)))
                  (herdr-m4-s4-size--block
                   "pane-b" "terminal-b"
                   (list (cons "weight" 0.5)))))))
         (geometry
          (herdr-m4-s4-size--split
           'row 160 40
           (list (herdr-m4-s4-size--leaf "pane-a" 120 40)
                 (herdr-m4-s4-size--leaf "pane-b" 40 40))))
         (result (herdr-m4-s4-size--sync raw geometry))
         (value (plist-get result :raw)))
    (should (plist-get result :changed-p))
    (should (= 3 (herdr-m4-s4-size--weight value "pane-a")))
    (should (= 1 (herdr-m4-s4-size--weight value "pane-b")))
    (should (integerp (herdr-m4-s4-size--weight value "pane-a")))
    ;; Every structural and content field is preserved.
    (should (equal "preserved"
                   (cdr (assoc "custom-document" value))))
    (should (equal '("root" "pane-a" "pane-b")
                   (herdr-m4-s4-size--ids
                    (herdr-m4-s4-size--root value))))
    (should (equal "terminal-b"
                   (cdr (assoc "terminal"
                               (cdr (assoc "content"
                                           (herdr-m4-s4-size--node
                                            value "pane-b")))))))
    ;; The source value is never mutated.
    (should (= 0.5
               (herdr-m4-s4-size--weight raw "pane-a")))))

(ert-deftest herdr-m4-s4-size-unchanged-ratio-produces-no-write ()
  "The same measured ratio twice produces no document change."
  (let* ((raw
          (herdr-m4-s4-size--document
           (herdr-m4-s4-size--container
            "root" "row"
            (list (herdr-m4-s4-size--block
                   "pane-a" "terminal-a"
                   (list (cons "weight" 3)))
                  (herdr-m4-s4-size--block
                   "pane-b" "terminal-b"
                   (list (cons "weight" 1)))))))
         (geometry
          (herdr-m4-s4-size--split
           'row 160 40
           (list (herdr-m4-s4-size--leaf "pane-a" 120 40)
                 (herdr-m4-s4-size--leaf "pane-b" 40 40))))
         (result (herdr-m4-s4-size--sync raw geometry)))
    (should-not (plist-get result :changed-p))
    (should (eq raw (plist-get result :raw)))))

(ert-deftest herdr-m4-s4-size-pixel-sibling-keeps-fixed-size ()
  "A parent with a fixed `px' child keeps its size model untouched."
  (let* ((raw
          (herdr-m4-s4-size--document
           (herdr-m4-s4-size--container
            "root" "row"
            (list (herdr-m4-s4-size--block
                   "pane-a" "terminal-a" (list (cons "px" 40)))
                  (herdr-m4-s4-size--block
                   "pane-b" "terminal-b"
                   (list (cons "weight" 1)))))))
         (geometry
          (herdr-m4-s4-size--split
           'row 160 40
           (list (herdr-m4-s4-size--leaf "pane-a" 40 40)
                 (herdr-m4-s4-size--leaf "pane-b" 120 40))))
         (result (herdr-m4-s4-size--sync raw geometry)))
    (should-not (plist-get result :changed-p))
    ;; The px size survives exactly as written.
    (should (= 40
               (cdr (assoc "px"
                           (cdr (assoc "size"
                                       (herdr-m4-s4-size--node
                                        (plist-get result :raw)
                                        "pane-a")))))))))

(ert-deftest herdr-m4-s4-size-structure-mismatch-makes-no-write ()
  "A Window orientation that disagrees with the document writes nothing."
  (let* ((raw
          (herdr-m4-s4-size--document
           (herdr-m4-s4-size--container
            "root" "row"
            (list (herdr-m4-s4-size--block
                   "pane-a" "terminal-a"
                   (list (cons "weight" 1)))
                  (herdr-m4-s4-size--block
                   "pane-b" "terminal-b"
                   (list (cons "weight" 1)))))))
         (geometry
          (herdr-m4-s4-size--split
           'column 160 40
           (list (herdr-m4-s4-size--leaf "pane-a" 160 20)
                 (herdr-m4-s4-size--leaf "pane-b" 160 20))))
         (result (herdr-m4-s4-size--sync raw geometry)))
    (should-not (plist-get result :changed-p))
    (should (eq raw (plist-get result :raw)))))

(ert-deftest herdr-m4-s4-size-nested-parents-use-their-own-axis ()
  "A row measures widths and a nested column measures heights."
  (let* ((raw
          (herdr-m4-s4-size--document
           (herdr-m4-s4-size--container
            "root" "row"
            (list
             (herdr-m4-s4-size--container
              "column-1" "column"
              (list (herdr-m4-s4-size--block
                     "pane-a" "terminal-a"
                     (list (cons "weight" 1)))
                    (herdr-m4-s4-size--block
                     "pane-b" "terminal-b"
                     (list (cons "weight" 1)))))
             (herdr-m4-s4-size--block
              "pane-c" "terminal-c"
              (list (cons "weight" 1)))))))
         (geometry
          (herdr-m4-s4-size--split
           'row 200 40
           (list
            (herdr-m4-s4-size--split
             'column 150 40
             (list (herdr-m4-s4-size--leaf "pane-a" 150 30)
                   (herdr-m4-s4-size--leaf "pane-b" 150 10)))
            (herdr-m4-s4-size--leaf "pane-c" 50 40))))
         (value (plist-get (herdr-m4-s4-size--sync raw geometry) :raw)))
    ;; Root row: widths 150 and 50.
    (should (= 3 (herdr-m4-s4-size--weight value "column-1")))
    (should (= 1 (herdr-m4-s4-size--weight value "pane-c")))
    ;; Nested column: heights 30 and 10.
    (should (= 3 (herdr-m4-s4-size--weight value "pane-a")))
    (should (= 1 (herdr-m4-s4-size--weight value "pane-b")))))

(ert-deftest herdr-m4-s4-size-stack-keeps-active-child-and-hidden-nodes ()
  "A Stack is measured as one sibling and its active child never changes."
  (let* ((stack
          (list (cons "id" "stack-1")
                (cons "type" "stack")
                (cons "active" "pane-a")
                (cons "children"
                      (vector
                       (herdr-m4-s4-size--block
                        "pane-a" "terminal-a"
                        (list (cons "weight" 1)))
                       (herdr-m4-s4-size--block
                        "pane-b" "terminal-b"
                        (list (cons "weight" 1)))))))
         (raw
          (herdr-m4-s4-size--document
           (herdr-m4-s4-size--container
            "root" "row"
            (list stack
                  (herdr-m4-s4-size--block
                   "pane-c" "terminal-c"
                   (list (cons "weight" 1)))))))
         (geometry
          (herdr-m4-s4-size--split
           'row 160 40
           (list (herdr-m4-s4-size--leaf "pane-a" 120 40)
                 (herdr-m4-s4-size--leaf "pane-c" 40 40))))
         (value (plist-get (herdr-m4-s4-size--sync raw geometry) :raw))
         (stack-node (herdr-m4-s4-size--node value "stack-1")))
    (should (= 3 (herdr-m4-s4-size--weight value "stack-1")))
    (should (= 1 (herdr-m4-s4-size--weight value "pane-c")))
    ;; The Stack's own children, order and active selection are untouched.
    (should (equal "pane-a" (cdr (assoc "active" stack-node))))
    (should (equal '("pane-a" "pane-b")
                   (mapcar (lambda (child) (cdr (assoc "id" child)))
                           (append
                            (cdr (assoc "children" stack-node))
                            nil))))
    ;; The hidden Stack child keeps its own size.
    (should (= 1
               (herdr-m4-s4-size--weight value "pane-b")))))

(ert-deftest herdr-m4-s4-size-hidden-sibling-is-not-a-share ()
  "A hidden child is not displayed, so it is not part of the parent's ratio."
  (let* ((raw
          (herdr-m4-s4-size--document
           (herdr-m4-s4-size--container
            "root" "row"
            (list (herdr-m4-s4-size--block
                   "pane-a" "terminal-a"
                   (list (cons "weight" 1)))
                  (append
                   (herdr-m4-s4-size--block
                    "pane-b" "terminal-b"
                    (list (cons "weight" 1)))
                   (list (cons "hidden" t)))
                  (herdr-m4-s4-size--block
                   "pane-c" "terminal-c"
                   (list (cons "weight" 1)))))))
         (geometry
          (herdr-m4-s4-size--split
           'row 160 40
           (list (herdr-m4-s4-size--leaf "pane-a" 120 40)
                 (herdr-m4-s4-size--leaf "pane-c" 40 40))))
         (value (plist-get (herdr-m4-s4-size--sync raw geometry) :raw)))
    (should (= 3 (herdr-m4-s4-size--weight value "pane-a")))
    (should (= 1 (herdr-m4-s4-size--weight value "pane-c")))
    ;; The hidden Pane is not rewritten and keeps its stored weight.
    (should (= 1 (herdr-m4-s4-size--weight value "pane-b")))))

(provide 'herdr-m4-s4-pane-size-tests)
;;; herdr-m4-s4-pane-size-tests.el ends here
