;;; herdr-m5-s1-nested-same-direction-tests.el --- M5-S1 item 3 tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 3 coverage for more than two same-direction splits.  A projected
;; Row(A, Row(B, Row(C, D))) or a four-level same-direction nest must keep one
;; real Emacs combination per projected node instead of being flattened into
;; its ancestor.  Pane keys must map to the right Window, a passive reconcile
;; must not move focus, and measured widths must survive repeated refreshes.
;; This file only adds coverage; it does not change Pane Host behavior.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout-pane-host)

(defun herdr-m5-s1-nested--pane (id &optional weight)
  "Return a projected Terminal Pane ID carrying WEIGHT."
  (list :node-id id
        :type 'block
        :pane-p t
        :display-p t
        :hidden nil
        :children nil
        :floating nil
        :pane-id id
        :pane-key (list :machine-id "machine"
                        :space-id "space"
                        :tab-id "tab"
                        :pane-id id)
        :display-title id
        :content-type 'terminal
        :terminal-address id
        :terminal-key (list :machine-id "machine"
                            :address id)
        :binding-status 'missing
        :size (and weight
                   (list (cons "weight" weight)))))

(defun herdr-m5-s1-nested--row (children &optional id)
  "Return a projected row node with CHILDREN and stable ID."
  (list :node-id (or id (format "row-%s"
                                (length children)))
        :type 'row
        :pane-p nil
        :display-p t
        :hidden nil
        :children children
        :floating nil
        :size nil))

(defun herdr-m5-s1-nested--three-levels ()
  "Return Row(A, Row(B, Row(C, D)))."
  (herdr-m5-s1-nested--row
   (list (herdr-m5-s1-nested--pane "a")
         (herdr-m5-s1-nested--row
          (list (herdr-m5-s1-nested--pane "b")
                (herdr-m5-s1-nested--row
                 (list (herdr-m5-s1-nested--pane "c")
                       (herdr-m5-s1-nested--pane "d"))))))))

(defun herdr-m5-s1-nested--four-levels ()
  "Return Row(A, Row(B, Row(C, Row(D, E))))."
  (herdr-m5-s1-nested--row
   (list (herdr-m5-s1-nested--pane "a")
         (herdr-m5-s1-nested--row
          (list (herdr-m5-s1-nested--pane "b")
                (herdr-m5-s1-nested--row
                 (list (herdr-m5-s1-nested--pane "c")
                       (herdr-m5-s1-nested--row
                        (list (herdr-m5-s1-nested--pane "d")
                              (herdr-m5-s1-nested--pane "e"))))))))))

(defun herdr-m5-s1-nested--weighted ()
  "Return Row(A 2, Row(B, Row(C, D))) with flat inner weights."
  (herdr-m5-s1-nested--row
   (list (herdr-m5-s1-nested--pane "a" 2)
         (herdr-m5-s1-nested--row
          (list (herdr-m5-s1-nested--pane "b")
                (herdr-m5-s1-nested--row
                 (list (herdr-m5-s1-nested--pane "c")
                       (herdr-m5-s1-nested--pane "d"))))))))

(defun herdr-m5-s1-nested--frame-width (frame)
  "Return FRAME's real Pane Host width from its root Window."
  (window-total-width (frame-root-window frame)))

(defun herdr-m5-s1-nested--with-frame (width height function)
  "Call FUNCTION with a clean frame sized WIDTH by HEIGHT and restore it."
  (let* ((frame (selected-frame))
         (configuration (current-window-configuration))
         (original-width (herdr-m5-s1-nested--frame-width frame))
         (original-height (window-total-height (frame-root-window frame))))
    (unwind-protect
        (progn
          (delete-other-windows)
          (set-frame-size frame width height)
          (funcall function frame))
      (when (frame-live-p frame)
        (set-frame-size frame original-width original-height))
      (set-window-configuration configuration)
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (eq herdr-layout-pane-host-placeholder-role
                    'placeholder)
            (kill-buffer buffer)))))))

(defun herdr-m5-s1-nested--render (frame node &optional resolver)
  "Render NODE into FRAME, resolving Terminal buffers with RESOLVER."
  (herdr-layout-pane-host-render
   frame node
   :terminal-buffer-function (or resolver (lambda (_key) nil))))

(defun herdr-m5-s1-nested--leaves (frame)
  "Return FRAME's measured Pane Host geometry leaves in structural order."
  (let (leaves)
    (cl-labels ((walk (node)
                  (if (plist-get node :type)
                      (mapc #'walk (plist-get node :children))
                    (push node leaves))))
      (when-let* ((geometry
                   (herdr-layout-pane-host-frame-geometry frame)))
        (walk geometry)))
    (nreverse leaves)))

(defun herdr-m5-s1-nested--widths (frame)
  "Return the Pane Host leaf widths of FRAME in structural order."
  (mapcar (lambda (leaf) (plist-get leaf :width))
          (herdr-m5-s1-nested--leaves frame)))

(defun herdr-m5-s1-nested--pane-ids (frame)
  "Return the Pane Host leaf Pane ids of FRAME in structural order."
  (mapcar (lambda (leaf) (plist-get leaf :pane-id))
          (herdr-m5-s1-nested--leaves frame)))

(defun herdr-m5-s1-nested--geometry-shape (geometry)
  "Return GEOMETRY's split shape with Pane ids at the leaves."
  (if (plist-get geometry :type)
      (cons (plist-get geometry :type)
            (mapcar #'herdr-m5-s1-nested--geometry-shape
                    (plist-get geometry :children)))
    (plist-get geometry :pane-id)))

(defun herdr-m5-s1-nested--shape-equal-p (node frame)
  "Return non-nil when NODE's projected shape is FRAME's real shape.
The comparison uses the same shape functions Pane Host uses to decide
whether a passive render can refresh in place, so a flattened Window tree
cannot pass."
  (let* ((windows (herdr-layout-pane-host-windows frame))
         (root
          (and windows
               (herdr-layout-pane-host--subtree-root (car windows)))))
    (and (window-valid-p root)
         (equal (herdr-layout-pane-host--node-shape node)
                (herdr-layout-pane-host--window-shape root)))))

(ert-deftest herdr-m5-s1-nested-three-levels-keep-their-splits ()
  "Row(A, Row(B, Row(C, D))) is not flattened into one row."
  (herdr-m5-s1-nested--with-frame
    120 24
    (lambda (frame)
      (let ((tree (herdr-m5-s1-nested--three-levels)))
        (herdr-m5-s1-nested--render frame tree)
        (should (equal '("a" "b" "c" "d")
                       (herdr-m5-s1-nested--pane-ids frame)))
        (should (equal '(row "a" (row "b" (row "c" "d")))
                       (herdr-m5-s1-nested--geometry-shape
                        (herdr-layout-pane-host-frame-geometry frame))))
        (should (herdr-m5-s1-nested--shape-equal-p tree frame))
        (should (equal (list 60 30 15 15)
                       (herdr-m5-s1-nested--widths frame)))))))

(ert-deftest herdr-m5-s1-nested-four-levels-keep-their-splits ()
  "Row(A, Row(B, Row(C, Row(D, E)))) keeps four real combination levels."
  (herdr-m5-s1-nested--with-frame
    200 24
    (lambda (frame)
      (let ((tree (herdr-m5-s1-nested--four-levels)))
        (herdr-m5-s1-nested--render frame tree)
        (should (equal '("a" "b" "c" "d" "e")
                       (herdr-m5-s1-nested--pane-ids frame)))
        (should (equal '(row "a" (row "b" (row "c" (row "d" "e"))))
                       (herdr-m5-s1-nested--geometry-shape
                        (herdr-layout-pane-host-frame-geometry frame))))
        (should (herdr-m5-s1-nested--shape-equal-p tree frame))
        (should (equal (list 100 50 25 12 13)
                       (herdr-m5-s1-nested--widths frame)))))))

(ert-deftest herdr-m5-s1-nested-three-siblings-keep-their-splits ()
  "Row(A, Row(B, C, D)) keeps a nested row with three same-direction slots."
  (herdr-m5-s1-nested--with-frame
    120 24
    (lambda (frame)
      (let ((tree
             (herdr-m5-s1-nested--row
              (list (herdr-m5-s1-nested--pane "a")
                    (herdr-m5-s1-nested--row
                     (list (herdr-m5-s1-nested--pane "b")
                           (herdr-m5-s1-nested--pane "c")
                           (herdr-m5-s1-nested--pane "d")))))))
        (herdr-m5-s1-nested--render frame tree)
        (should (equal '("a" "b" "c" "d")
                       (herdr-m5-s1-nested--pane-ids frame)))
        (should (equal '(row "a" (row "b" "c" "d"))
                       (herdr-m5-s1-nested--geometry-shape
                        (herdr-layout-pane-host-frame-geometry frame))))
        (should (herdr-m5-s1-nested--shape-equal-p tree frame))
        (should (equal (list 60 20 20 20)
                       (herdr-m5-s1-nested--widths frame)))))))

(ert-deftest herdr-m5-s1-nested-four-siblings-keep-their-splits ()
  "Row(A, Row(B, C, D, E)) keeps a nested row with four same-direction slots."
  (herdr-m5-s1-nested--with-frame
    160 24
    (lambda (frame)
      (let ((tree
             (herdr-m5-s1-nested--row
              (list (herdr-m5-s1-nested--pane "a")
                    (herdr-m5-s1-nested--row
                     (list (herdr-m5-s1-nested--pane "b")
                           (herdr-m5-s1-nested--pane "c")
                           (herdr-m5-s1-nested--pane "d")
                           (herdr-m5-s1-nested--pane "e")))))))
        (herdr-m5-s1-nested--render frame tree)
        (should (equal '("a" "b" "c" "d" "e")
                       (herdr-m5-s1-nested--pane-ids frame)))
        (should (equal '(row "a" (row "b" "c" "d" "e"))
                       (herdr-m5-s1-nested--geometry-shape
                        (herdr-layout-pane-host-frame-geometry frame))))
        (should (herdr-m5-s1-nested--shape-equal-p tree frame))
        ;; The default weight model is one share per child, so the four
        ;; nested siblings split their 80 columns evenly.
        (should (equal (list 80 20 20 20 20)
                       (herdr-m5-s1-nested--widths frame)))))))

(ert-deftest herdr-m5-s1-nested-weights-apply-per-parent ()
  "A weight at each nested parent is applied group by group."
  (herdr-m5-s1-nested--with-frame
    120 24
    (lambda (frame)
      (herdr-m5-s1-nested--render frame (herdr-m5-s1-nested--weighted))
      (should (equal (list 80 20 10 10)
                     (herdr-m5-s1-nested--widths frame))))))

(ert-deftest herdr-m5-s1-nested-focus-does-not-drift ()
  "Repeated passive reconciles keep the selected Pane and its Window."
  (herdr-m5-s1-nested--with-frame
    120 24
    (lambda (frame)
      (herdr-m5-s1-nested--render frame (herdr-m5-s1-nested--three-levels))
      (herdr-layout-pane-host-focus-pane
       frame (list :machine-id "machine"
                   :space-id "space"
                   :tab-id "tab"
                   :pane-id "c"))
      (let ((selected (frame-selected-window frame))
            (focus (herdr-layout-pane-host-focused-pane-key frame))
            (widths (herdr-m5-s1-nested--widths frame)))
        (should (equal "c" (plist-get focus :pane-id)))
        (dotimes (_ 4)
          (herdr-m5-s1-nested--render
           frame (herdr-m5-s1-nested--three-levels))
          (should (eq selected (frame-selected-window frame)))
          (should (equal focus
                         (herdr-layout-pane-host-focused-pane-key frame)))
          (should (equal widths (herdr-m5-s1-nested--widths frame)))
          (should (equal '("a" "b" "c" "d")
                         (herdr-m5-s1-nested--pane-ids frame))))))))

(ert-deftest herdr-m5-s1-nested-widths-survive-structural-reconcile ()
  "Nested widths come back after another structure replaces the tree."
  (herdr-m5-s1-nested--with-frame
    200 24
    (lambda (frame)
      (herdr-m5-s1-nested--render frame (herdr-m5-s1-nested--weighted))
      (let ((widths (herdr-m5-s1-nested--widths frame)))
        ;; Grow the nested tree by one outer sibling, then pass the original
        ;; weight model again: the nested shape and widths are restored.
        (herdr-m5-s1-nested--render
         frame
         (herdr-m5-s1-nested--row
          (list (herdr-m5-s1-nested--pane "a" 2)
                (herdr-m5-s1-nested--row
                 (list (herdr-m5-s1-nested--pane "b")
                       (herdr-m5-s1-nested--row
                        (list (herdr-m5-s1-nested--pane "c")
                              (herdr-m5-s1-nested--pane "d")))))
                (herdr-m5-s1-nested--pane "e"))))
        (should (equal '("a" "b" "c" "d" "e")
                       (herdr-m5-s1-nested--pane-ids frame)))
        (herdr-m5-s1-nested--render frame (herdr-m5-s1-nested--weighted))
        (should (equal '("a" "b" "c" "d")
                       (herdr-m5-s1-nested--pane-ids frame)))
        (should (equal widths (herdr-m5-s1-nested--widths frame)))
        (should (herdr-m5-s1-nested--shape-equal-p
                 (herdr-m5-s1-nested--weighted) frame))))))

(ert-deftest herdr-m5-s1-nested-leaves-map-to-their-own-buffers ()
  "A, B, C and D each display the buffer of their own Terminal key."
  (herdr-m5-s1-nested--with-frame
    120 24
    (lambda (frame)
      (let (buffers
            (resolver nil))
        (dolist (id '("a" "b" "c" "d"))
          (push (cons id (generate-new-buffer (format " *pane-%s*" id)))
                buffers))
        (setq resolver
              (lambda (terminal-key)
                (cdr (assoc (plist-get terminal-key :address)
                            buffers))))
        (unwind-protect
            (progn
              (herdr-m5-s1-nested--render
               frame (herdr-m5-s1-nested--three-levels) resolver)
              ;; Both the build and the passive refresh keep each leaf on
              ;; the Pane it was configured for.
              (dolist (result
                       (list
                        (herdr-m5-s1-nested--render
                         frame (herdr-m5-s1-nested--three-levels) resolver)
                        (herdr-m5-s1-nested--render
                         frame (herdr-m5-s1-nested--three-levels) resolver)))
                (dolist (window (plist-get result :windows))
                  (let ((id (plist-get
                             (herdr-layout-pane-host-window-pane-key window)
                             :pane-id)))
                    (should (equal (cdr (assoc id buffers))
                                   (window-buffer window)))))))
          (dolist (cell buffers)
            (when (buffer-live-p (cdr cell))
              (kill-buffer (cdr cell)))))))))

(provide 'herdr-m5-s1-nested-same-direction-tests)
;;; herdr-m5-s1-nested-same-direction-tests.el ends here
