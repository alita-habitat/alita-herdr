;;; herdr-m5-s1-pane-size-weight-tests.el --- M5-S1 item 1 tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 1 coverage for the document → Emacs direction of Pane sizing: a
;; rebuilt Pane Host takes its sibling sizes from the document's
;; `size.weight' shares, a node with only `px' or no size counts as weight 1,
;; an unsatisfiable ratio falls back to an equal split without signalling or
;; creating an illegal Window, the application is guarded so document →
;; Window → document cannot loop, and an unchanged structure is never
;; re-arranged.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)
(require 'herdr-layout-pane-host)
(require 'herdr-layout-window-commands)

(defun herdr-m5-s1-weight--pane (id &optional size)
  "Return a projected Terminal Pane ID carrying SIZE."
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
        :binding-status 'missing
        :size size))

(defun herdr-m5-s1-weight--weight (weight)
  "Return a document `size' value carrying integer WEIGHT."
  (list (cons "weight" weight)))

(defun herdr-m5-s1-weight--container (type children &optional size)
  "Return a projected container TYPE with CHILDREN and SIZE."
  (list :node-id (format "%s-root" type)
        :type type
        :pane-p nil
        :display-p t
        :hidden nil
        :children children
        :floating nil
        :size size))

(defun herdr-m5-s1-weight--frame-width (frame)
  "Return FRAME's real Pane Host width from its root Window."
  (window-total-width (frame-root-window frame)))

(defun herdr-m5-s1-weight--with-frame (width height function)
  "Call FUNCTION with a clean frame sized WIDTH by HEIGHT and restore it."
  (let* ((frame (selected-frame))
         (configuration (current-window-configuration))
         (original-width (herdr-m5-s1-weight--frame-width frame))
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

(defun herdr-m5-s1-weight--render (frame node)
  "Render NODE into FRAME without Terminal buffers."
  (herdr-layout-pane-host-render
   frame node
   :terminal-buffer-function (lambda (_key) nil)))

(defun herdr-m5-s1-weight--leaves (frame)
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

(defun herdr-m5-s1-weight--widths (frame)
  "Return the Pane Host leaf widths of FRAME in structural order."
  (mapcar (lambda (leaf) (plist-get leaf :width))
          (herdr-m5-s1-weight--leaves frame)))

(defun herdr-m5-s1-weight--heights (frame)
  "Return the Pane Host leaf heights of FRAME in structural order."
  (mapcar (lambda (leaf) (plist-get leaf :height))
          (herdr-m5-s1-weight--leaves frame)))

(defun herdr-m5-s1-weight--row (left-weight right-weight)
  "Return a two-Pane row with LEFT-WEIGHT and RIGHT-WEIGHT."
  (herdr-m5-s1-weight--container
   'row
   (list (herdr-m5-s1-weight--pane
          "pane-a" (and left-weight
                        (herdr-m5-s1-weight--weight left-weight)))
         (herdr-m5-s1-weight--pane
          "pane-b" (and right-weight
                        (herdr-m5-s1-weight--weight right-weight))))))

(ert-deftest herdr-m5-s1-weight-rebuild-applies-document-ratio ()
  "A rebuilt two-Pane row takes the document's 3:1 weight share."
  (herdr-m5-s1-weight--with-frame
    120 24
    (lambda (frame)
      (herdr-m5-s1-weight--render frame (herdr-m5-s1-weight--row 3 1))
      (should (= 2 (length (herdr-layout-pane-host-windows frame))))
      (should (equal (list 90 30) (herdr-m5-s1-weight--widths frame))))))

(ert-deftest herdr-m5-s1-weight-column-ratio-applies-to-height ()
  "A column applies its weight share along the vertical axis."
  (herdr-m5-s1-weight--with-frame
    120 24
    (lambda (frame)
      (herdr-m5-s1-weight--render
       frame
       (herdr-m5-s1-weight--container
        'column
        (list (herdr-m5-s1-weight--pane
               "pane-a" (herdr-m5-s1-weight--weight 3))
              (herdr-m5-s1-weight--pane
               "pane-b" (herdr-m5-s1-weight--weight 1)))))
      (let ((heights (herdr-m5-s1-weight--heights frame)))
        (should (= 2 (length heights)))
        (should (> (nth 0 heights) (nth 1 heights)))
        ;; 3:1 up to the one line that integer rounding may take.
        (should (<= (abs (- (nth 0 heights) (* 3 (nth 1 heights)))) 1))))))

(ert-deftest herdr-m5-s1-weight-missing-or-pixel-size-counts-as-one ()
  "A node with no size or only `px' counts as weight 1."
  (herdr-m5-s1-weight--with-frame
    120 24
    (lambda (frame)
      (herdr-m5-s1-weight--render
       frame
       (herdr-m5-s1-weight--container
        'row
        (list (herdr-m5-s1-weight--pane
               "pane-a" (list (cons "px" 200)))
              (herdr-m5-s1-weight--pane "pane-b" nil))))
      (should (equal (list 60 60) (herdr-m5-s1-weight--widths frame))))))

(ert-deftest herdr-m5-s1-weight-falls-back-to-equal-split ()
  "A ratio that cannot honour the Window minimum falls back to weight 1."
  (herdr-m5-s1-weight--with-frame
    80 24
    (lambda (frame)
      (herdr-m5-s1-weight--render frame (herdr-m5-s1-weight--row 9 1))
      (should (equal (list 40 40) (herdr-m5-s1-weight--widths frame)))
      (dolist (window (herdr-layout-pane-host-windows frame))
        (should (window-live-p window))
        (should (>= (window-total-width window) window-min-width))))))

(ert-deftest herdr-m5-s1-weight-application-is-guarded ()
  "Applying sizes runs under the mutation guard and records its geometry."
  (herdr-m5-s1-weight--with-frame
    120 24
    (lambda (frame)
      (let* ((layout (herdr-layout-create 'm5-s1-weight-guard))
             (unguarded nil)
             (guard herdr-layout-pane-host--in-mutation)
             (calls nil)
             (herdr-layout-window-commands-layout-write-function
              (lambda (_frame) (push t calls))))
        (unwind-protect
            (progn
              (herdr-layout-activate-frame layout frame)
              (advice-add
               'window-resize-no-error
               :before
               (lambda (&rest _arguments)
                 (unless herdr-layout-pane-host--in-mutation
                   (setq unguarded t)))
               '((name . herdr-m5-s1-weight-guard-probe)))
              (unwind-protect
                  (herdr-m5-s1-weight--render
                   frame (herdr-m5-s1-weight--row 3 1))
                (advice-remove 'window-resize-no-error
                               'herdr-m5-s1-weight-guard-probe))
              (should (eq guard herdr-layout-pane-host--in-mutation))
              (should-not unguarded)
              (should (herdr-layout-pane-host-applied-geometry-p frame))
              ;; The applied geometry is exactly the document ratio, so the
              ;; write-back watcher must not schedule a measured write.
              (herdr-layout-window-commands--layout-watch frame)
              (should-not herdr-layout-window-commands--layout-timer)
              (herdr-layout-window-commands-flush-layout-write)
              (should-not calls)
              ;; A real user resize changes the geometry, so the watcher
              ;; must still report it.
              (window-resize
               (car (herdr-layout-pane-host-windows frame)) -5 t)
              (herdr-layout-window-commands--layout-watch frame)
              (should herdr-layout-window-commands--layout-timer)
              (herdr-layout-window-commands-flush-layout-write)
              (should (= 1 (length calls))))
          (herdr-layout-window-commands-uninstall-layout-watch)
          (herdr-layout-deactivate-frame frame))))))

(ert-deftest herdr-m5-s1-weight-unchanged-structure-is-not-reflowed ()
  "A passive render of an unchanged structure keeps sizes and focus."
  (herdr-m5-s1-weight--with-frame
    120 24
    (lambda (frame)
      (herdr-m5-s1-weight--render frame (herdr-m5-s1-weight--row 3 1))
      (let ((windows (herdr-layout-pane-host-windows frame))
            (widths (herdr-m5-s1-weight--widths frame))
            (selected (frame-selected-window frame)))
        (should (equal (list 90 30) widths))
        ;; A passive refresh whose weights did not change must not
        ;; re-arrange a Window tree whose structure did not change; a
        ;; changed weight signature is covered by the M5 weight-fix tests.
        (herdr-m5-s1-weight--render frame (herdr-m5-s1-weight--row 3 1))
        (should (equal windows (herdr-layout-pane-host-windows frame)))
        (should (equal widths (herdr-m5-s1-weight--widths frame)))
        (should (eq selected (frame-selected-window frame)))
        (should (equal "pane-a"
                       (plist-get
                        (herdr-layout-pane-host-focused-pane-key frame)
                        :pane-id)))))))

(ert-deftest herdr-m5-s1-weight-survives-structural-rebuild ()
  "Weights are re-applied after a different structure replaces the tree."
  (herdr-m5-s1-weight--with-frame
    120 24
    (lambda (frame)
      (herdr-m5-s1-weight--render frame (herdr-m5-s1-weight--row 3 1))
      (should (equal (list 90 30) (herdr-m5-s1-weight--widths frame)))
      (herdr-m5-s1-weight--render
       frame
       (herdr-m5-s1-weight--container
        'column
        (list (herdr-m5-s1-weight--pane "pane-a" nil)
              (herdr-m5-s1-weight--pane "pane-b" nil))))
      (herdr-m5-s1-weight--render frame (herdr-m5-s1-weight--row 3 1))
      (should (equal (list 90 30) (herdr-m5-s1-weight--widths frame))))))

(ert-deftest herdr-m5-s1-weight-nested-ratio-applies-per-parent ()
  "Sizes are applied per parent, not from one global ratio."
  (herdr-m5-s1-weight--with-frame
    120 24
    (lambda (frame)
      (herdr-m5-s1-weight--render
       frame
       (herdr-m5-s1-weight--container
        'row
        (list (herdr-m5-s1-weight--pane
               "pane-a" (herdr-m5-s1-weight--weight 2))
              (herdr-m5-s1-weight--container
               'column
               (list (herdr-m5-s1-weight--pane
                      "pane-b" (herdr-m5-s1-weight--weight 1))
                     (herdr-m5-s1-weight--pane
                      "pane-c" (herdr-m5-s1-weight--weight 1)))))))
      (should (equal (list 80 40 40) (herdr-m5-s1-weight--widths frame)))
      (let ((heights (herdr-m5-s1-weight--heights frame)))
        (should (<= (abs (- (nth 1 heights) (nth 2 heights))) 1))))))

(provide 'herdr-m5-s1-pane-size-weight-tests)
;;; herdr-m5-s1-pane-size-weight-tests.el ends here
