;;; herdr-session-pane-mutation-tests.el --- Pure Pane tree mutation tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Verify Herdr App compatible split/remove/cascade structure independently of
;; Session, Transport and Layout.  Every test works on the raw document value.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-session-pane-mutation)

(defun herdr-test-pane-mutation--block
    (id address &optional weight)
  "Return a Terminal Pane block ID referencing ADDRESS with WEIGHT."
  (append
   (list (cons "id" id)
         (cons "type" "block")
         (cons "content" (list (cons "terminal" address))))
   (when weight
     (list (cons "size" (list (cons "weight" weight)))))))

(defun herdr-test-pane-mutation--container (id type children)
  "Return a layout container ID of TYPE with CHILDREN."
  (list (cons "id" id)
        (cons "type" type)
        (cons "children" (vconcat children))))

(defun herdr-test-pane-mutation--tab (id root &optional name)
  "Return a Herdr Tab ID with ROOT and NAME."
  (list (cons "id" id)
        (cons "name" (or name "main"))
        (cons "root" root)))

(defun herdr-test-pane-mutation--space (id tabs &optional name)
  "Return a Space ID with TABS and NAME."
  (list (cons "id" id)
        (cons "name" (or name id))
        (cons "folder" "/tmp")
        (cons "custom-space" "preserved")
        (cons "tabs" (vconcat tabs))))

(defun herdr-test-pane-mutation--document (spaces)
  "Return a raw `herdr-app' document containing SPACES."
  (list (cons "spaces" (vconcat spaces))
        (cons "custom-document" "preserved")))

(defun herdr-test-pane-mutation--children (node)
  "Return NODE's children as a list."
  (append (cdr (assoc "children" node)) nil))

(defun herdr-test-pane-mutation--node (raw space-id tab-id id)
  "Return RAW's node ID under SPACE-ID/TAB-ID."
  (let* ((space
          (cl-find-if
           (lambda (candidate)
             (equal space-id (cdr (assoc "id" candidate))))
           (append (cdr (assoc "spaces" raw)) nil)))
         (tab
          (cl-find-if
           (lambda (candidate)
             (equal tab-id (cdr (assoc "id" candidate))))
           (append (cdr (assoc "tabs" space)) nil))))
    (herdr-session-pane-mutation--find-node
     (cdr (assoc "root" tab)) id)))

(ert-deftest herdr-test-pane-mutation-split-reuses-same-axis-parent ()
  "A right split adds a sibling when the parent already runs as a row."
  (let* ((original
          (herdr-test-pane-mutation--document
           (list
            (herdr-test-pane-mutation--space
             "space-a"
             (list
              (herdr-test-pane-mutation--tab
               "tab-a"
               (herdr-test-pane-mutation--container
                "root"
                "row"
                (list
                 (herdr-test-pane-mutation--block
                  "pane-a" "terminal-a" 1.0)))))))))
         (result
          (herdr-session-pane-mutation-split
           original "machine" "space-a" "tab-a"
           "pane-a" "pane-b" "container-ignored"
           "terminal-b" "row"))
         (raw (plist-get result :raw))
         (root (herdr-test-pane-mutation--node
                raw "space-a" "tab-a" "root"))
         (children (herdr-test-pane-mutation--children root)))
    (should result)
    (should (equal (cdr (assoc "id" root)) "root"))
    (should (equal (mapcar (lambda (node) (cdr (assoc "id" node)))
                           children)
                   '("pane-a" "pane-b")))
    (should (= 2 (length children)))
    (should (= 0.5
               (cdr (assoc "weight" (cdr (assoc "size" (nth 0 children)))))))
    (should (= 0.5
               (cdr (assoc "weight" (cdr (assoc "size" (nth 1 children)))))))
    (should (equal
             (cdr (assoc "terminal"
                         (cdr (assoc "content" (nth 1 children)))))
             "terminal-b"))
    (should (equal (cdr (assoc "custom-document" raw))
                   "preserved"))
    ;; The pure operation did not mutate the Session's source value.
    (should (equal
             (cdr (assoc "custom-document" original))
             "preserved"))
    (should (= 1
               (length
                (herdr-test-pane-mutation--children
                 (herdr-test-pane-mutation--node
                  original "space-a" "tab-a" "root")))))))

(ert-deftest herdr-test-pane-mutation-split-wraps-cross-axis ()
  "A down split wraps a row Pane in a column that inherits its slot size."
  (let* ((original
          (herdr-test-pane-mutation--document
           (list
            (herdr-test-pane-mutation--space
             "space-a"
             (list
              (herdr-test-pane-mutation--tab
               "tab-a"
               (herdr-test-pane-mutation--container
                "root"
                "row"
                (list
                 (herdr-test-pane-mutation--block
                  "pane-a" "terminal-a" 0.7)
                 (herdr-test-pane-mutation--block
                  "pane-z" "terminal-z" 0.3)))))))))
         (result
          (herdr-session-pane-mutation-split
           original "machine" "space-a" "tab-a"
           "pane-a" "pane-b" "column-wrapper"
           "terminal-b" "column"))
         (raw (plist-get result :raw))
         (root (herdr-test-pane-mutation--node
                raw "space-a" "tab-a" "root"))
         (wrapper (car (herdr-test-pane-mutation--children root)))
         (wrapped-children
          (herdr-test-pane-mutation--children wrapper)))
    (should (equal (cdr (assoc "id" wrapper)) "column-wrapper"))
    (should (equal (cdr (assoc "type" wrapper)) "column"))
    (should (= 0.7
               (cdr (assoc "weight"
                           (cdr (assoc "size" wrapper))))))
    (should (equal (cdr (assoc "id" (nth 0 wrapped-children)))
                   "pane-a"))
    (should (equal (cdr (assoc "id" (nth 1 wrapped-children)))
                   "pane-b"))
    (should-not (assoc "size" (nth 0 wrapped-children)))
    (should (= 2 (length (herdr-test-pane-mutation--children root))))))

(ert-deftest herdr-test-pane-mutation-split-block-root-wraps-root ()
  "Splitting a Tab whose root is the Pane itself replaces the root container."
  (let* ((original
          (herdr-test-pane-mutation--document
           (list
            (herdr-test-pane-mutation--space
             "space-a"
             (list
              (herdr-test-pane-mutation--tab
               "tab-a"
               (herdr-test-pane-mutation--block
                "pane-a" "terminal-a")))))))
         (result
          (herdr-session-pane-mutation-split
           original "machine" "space-a" "tab-a"
           "pane-a" "pane-b" "new-root"
           "terminal-b" "row"))
         (raw (plist-get result :raw))
         (root (herdr-test-pane-mutation--node
                raw "space-a" "tab-a" "new-root")))
    (should root)
    (should (equal (cdr (assoc "type" root)) "row"))
    (should (equal
             (mapcar
              (lambda (node) (cdr (assoc "id" node)))
              (herdr-test-pane-mutation--children root))
             '("pane-a" "pane-b")))))

(ert-deftest herdr-test-pane-mutation-split-missing-target-is-nil ()
  "No target Tab or Pane produces no candidate value."
  (let ((original
         (herdr-test-pane-mutation--document
          (list
           (herdr-test-pane-mutation--space
            "space-a"
            (list
             (herdr-test-pane-mutation--tab
              "tab-a"
              (herdr-test-pane-mutation--block
               "pane-a" "terminal-a"))))))))
    (should-not
     (herdr-session-pane-mutation-split
      original "machine" "space-a" "tab-a"
      "missing" "pane-b" "container" "terminal-b" "row"))
    (should-not
     (herdr-session-pane-mutation-split
      original "machine" "missing" "tab-a"
      "pane-a" "pane-b" "container" "terminal-b" "row"))
    (should-error
     (herdr-session-pane-mutation-split
      original "machine" "space-a" "tab-a"
      "pane-a" "pane-b" "container" "terminal-b" "diagonal")
     :type 'herdr-session-pane-mutation-error)))

(ert-deftest herdr-test-pane-mutation-remove-gives-share-back ()
  "Removing a split child returns its weight to the neighbor it split from."
  (let* ((original
          (herdr-test-pane-mutation--document
           (list
            (herdr-test-pane-mutation--space
             "space-a"
             (list
              (herdr-test-pane-mutation--tab
               "tab-a"
               (herdr-test-pane-mutation--container
                "root"
                "row"
                (list
                 (herdr-test-pane-mutation--block
                  "pane-a" "terminal-a" 0.7)
                 (herdr-test-pane-mutation--block
                  "pane-b" "terminal-b" 0.15)
                 (herdr-test-pane-mutation--block
                  "pane-c" "terminal-c" 0.15)))))))))
         (result
          (herdr-session-pane-mutation-remove
           original :pane-id "pane-c"))
         (raw (plist-get result :raw))
         (root (herdr-test-pane-mutation--node
                raw "space-a" "tab-a" "root"))
         (children (herdr-test-pane-mutation--children root)))
    (should (plist-get result :changed-p))
    (should-not
     (herdr-test-pane-mutation--node raw "space-a" "tab-a" "pane-c"))
    (should (= 2 (length children)))
    (should (= 0.7
               (cdr (assoc "weight"
                           (cdr (assoc "size" (nth 0 children)))))))
    (should (= 0.3
               (cdr (assoc "weight"
                           (cdr (assoc "size" (nth 1 children)))))))))

(ert-deftest herdr-test-pane-mutation-collapse-single-container ()
  "A row/column left with one child gives way to it and keeps the slot size."
  (let* ((original
          (herdr-test-pane-mutation--document
           (list
            (herdr-test-pane-mutation--space
             "space-a"
             (list
              (herdr-test-pane-mutation--tab
               "tab-a"
               (herdr-test-pane-mutation--container
                "root"
                "row"
                (list
                 (herdr-test-pane-mutation--block
                  "pane-a" "terminal-a" 0.6)
                 (let ((wrapper
                        (herdr-test-pane-mutation--container
                         "wrapper"
                         "column"
                         (list
                          (herdr-test-pane-mutation--block
                           "pane-b" "terminal-b")
                          (herdr-test-pane-mutation--block
                           "pane-c" "terminal-c")))))
                   (setcdr
                    wrapper
                    (cons (cons "size"
                                (list (cons "weight" 0.4)))
                          (cdr wrapper)))
                   wrapper)))))))))
         (result
          (herdr-session-pane-mutation-remove
           original :pane-id "pane-c"))
         (raw (plist-get result :raw))
         (root (herdr-test-pane-mutation--node
                raw "space-a" "tab-a" "root"))
         (children (herdr-test-pane-mutation--children root)))
    (should (= 2 (length children)))
    (should (equal (cdr (assoc "id" (nth 1 children))) "pane-b"))
    (should (= 0.4
               (cdr (assoc "weight"
                           (cdr (assoc "size" (nth 1 children)))))))
    ;; The Tab root itself is never replaced, even with one remaining child.
    (should (equal (cdr (assoc "id" root)) "root"))))

(ert-deftest herdr-test-pane-mutation-root-keeps-one-child ()
  "Removing one of two root children leaves the Tab root container in place."
  (let* ((original
          (herdr-test-pane-mutation--document
           (list
            (herdr-test-pane-mutation--space
             "space-a"
             (list
              (herdr-test-pane-mutation--tab
               "tab-a"
               (herdr-test-pane-mutation--container
                "root"
                "row"
                (list
                 (herdr-test-pane-mutation--block
                  "pane-a" "terminal-a")
                 (herdr-test-pane-mutation--block
                  "pane-b" "terminal-b")))))))))
         (result
          (herdr-session-pane-mutation-remove
           original :pane-id "pane-b"))
         (root (herdr-test-pane-mutation--node
                (plist-get result :raw)
                "space-a" "tab-a" "root")))
    (should root)
    (should (equal (cdr (assoc "id" root)) "root"))
    (should (= 1 (length (herdr-test-pane-mutation--children root))))))

(ert-deftest herdr-test-pane-mutation-cascades-empty-tab-and-space ()
  "Removing the last Pane deletes its Tab, then its empty Space."
  (let* ((original
          (herdr-test-pane-mutation--document
           (list
            (herdr-test-pane-mutation--space
             "space-a"
             (list
              (herdr-test-pane-mutation--tab
               "tab-a"
               (herdr-test-pane-mutation--block
                "pane-a" "terminal-a"))
              (herdr-test-pane-mutation--tab
               "tab-b"
               (herdr-test-pane-mutation--block
                "pane-b" "terminal-b"))))
            (herdr-test-pane-mutation--space
             "space-b"
             (list
              (herdr-test-pane-mutation--tab
               "tab-c"
               (herdr-test-pane-mutation--block
                "pane-c" "terminal-c")))))))
         (first
          (herdr-session-pane-mutation-remove
           original :pane-id "pane-a"))
         (first-raw (plist-get first :raw))
         (second
          (herdr-session-pane-mutation-remove
           first-raw :pane-id "pane-b"))
         (second-raw (plist-get second :raw)))
    (should (equal (plist-get first :removed-tab-ids) '("tab-a")))
    (should-not (plist-get first :removed-space-ids))
    (should
     (herdr-test-pane-mutation--node
      first-raw "space-a" "tab-b" "pane-b"))
    (should (equal (plist-get second :removed-space-ids) '("space-a")))
    (should (= 1
               (length (cdr (assoc "spaces" second-raw)))))
    (should (equal
             (cdr (assoc "custom-document" second-raw))
             "preserved"))))

(ert-deftest herdr-test-pane-mutation-remove-by-address-is-idempotent ()
  "Terminal-address removal is idempotent and leaves no empty Tab."
  (let* ((original
          (herdr-test-pane-mutation--document
           (list
            (herdr-test-pane-mutation--space
             "space-a"
             (list
              (herdr-test-pane-mutation--tab
               "tab-a"
               (herdr-test-pane-mutation--block
                "pane-a" "terminal-a")))))))
         (first
          (herdr-session-pane-mutation-remove
           original :terminal-address "terminal-a"))
         (second
          (herdr-session-pane-mutation-remove
           (plist-get first :raw)
           :terminal-address "terminal-a")))
    (should (plist-get first :changed-p))
    (should (equal (plist-get first :removed-space-ids) '("space-a")))
    (should-not (plist-get second :changed-p))
    (should-not (plist-get second :removed-panes))
    (should-not
     (herdr-session-pane-mutation-terminal-references
      (plist-get first :raw) "terminal-a"))))

(ert-deftest herdr-test-pane-mutation-remove-floating-reference ()
  "Floating Panes are addressable and do not keep main-tree structure alive."
  (let* ((root
          (herdr-test-pane-mutation--container
           "root"
           "row"
           (list
            (herdr-test-pane-mutation--block
             "pane-a" "terminal-a"))))
         (original
          (herdr-test-pane-mutation--document
           (list
            (herdr-test-pane-mutation--space
             "space-a"
             (list
              (herdr-test-pane-mutation--tab "tab-a" root)))))))
    (setcdr
     root
     (cons
      (cons "floating"
            (vector
             (list (cons "id" "float-a")
                   (cons "content"
                         (list (cons "terminal" "terminal-float"))))))
      (cdr root)))
    (let* ((result
            (herdr-session-pane-mutation-remove
             original :terminal-address "terminal-float"))
           (raw (plist-get result :raw))
           (root-after
            (herdr-test-pane-mutation--node
             raw "space-a" "tab-a" "root")))
      (should (plist-get result :changed-p))
      (should (equal
               (plist-get (car (plist-get result :removed-panes))
                          :pane-id)
               "float-a"))
      (should (plist-get (car (plist-get result :removed-panes))
                         :floating-p))
      (should (equal (cdr (assoc "floating" root-after)) []))
      (should
       (herdr-test-pane-mutation--node
        raw "space-a" "tab-a" "pane-a")))))

(ert-deftest herdr-test-pane-mutation-presence-check ()
  "Presence checks distinguish the exact Pane, Terminal and residual Tab."
  (let* ((original
          (herdr-test-pane-mutation--document
           (list
            (herdr-test-pane-mutation--space
             "space-a"
             (list
              (herdr-test-pane-mutation--tab
               "tab-a"
               (herdr-test-pane-mutation--container
                "root"
                "row"
                (list
                 (herdr-test-pane-mutation--block
                  "pane-a" "terminal-a")
                 (herdr-test-pane-mutation--block
                  "pane-b" "terminal-b"))))))))))
    (should
     (herdr-session-pane-mutation-pane-present-p
      original "space-a" "tab-a" "pane-a" "terminal-a"))
    (should-not
     (herdr-session-pane-mutation-pane-present-p
      original "space-a" "tab-a" "pane-a" "terminal-b"))
    (should-not
     (herdr-session-pane-mutation-pane-present-p
      original "space-a" "tab-a" "pane-missing"))
    (should-not
     (herdr-session-pane-mutation-pane-present-p
      original "missing" "tab-a" nil "terminal-a"))))

(provide 'herdr-session-pane-mutation-tests)

;;; herdr-session-pane-mutation-tests.el ends here
