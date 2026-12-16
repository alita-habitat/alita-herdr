;;; herdr-m5-weight-fix-reapply-tests.el --- M5 document weight fix tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Coverage for the document weight re-application repair: the first build
;; applies weights, a weight signature change re-applies them even when the
;; Window structure did not change (including a document that arrives after
;; startup), an unchanged weight refresh never re-arranges a Window, nested
;; structures apply per parent, an unsatisfiable ratio still falls back to
;; the weight-1 equal split without signalling, the application never feeds
;; measured geometry back into the document, and a deleted frame drops its
;; sizing record.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)
(require 'herdr-layout-pane-host)
(require 'herdr-layout-window-commands)

(defun herdr-m5-weight-fix--weight (weight)
  "Return a document `size' value carrying integer WEIGHT."
  (list (cons "weight" weight)))

(defun herdr-m5-weight-fix--pane (id &optional weight)
  "Return a projected Terminal Pane ID with optional WEIGHT."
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
        :size (and weight (herdr-m5-weight-fix--weight weight))))

(defun herdr-m5-weight-fix--container (type children &optional weight)
  "Return a projected container TYPE with CHILDREN and optional WEIGHT."
  (list :node-id (format "%s-root" type)
        :type type
        :pane-p nil
        :display-p t
        :hidden nil
        :children children
        :floating nil
        :size (and weight (herdr-m5-weight-fix--weight weight))))

(defun herdr-m5-weight-fix--row (left-weight right-weight)
  "Return a two-Pane row with LEFT-WEIGHT and RIGHT-WEIGHT."
  (herdr-m5-weight-fix--container
   'row
   (list (herdr-m5-weight-fix--pane "pane-a" left-weight)
         (herdr-m5-weight-fix--pane "pane-b" right-weight))))

(defun herdr-m5-weight-fix--with-frame (width height function)
  "Call FUNCTION with a clean frame sized WIDTH by HEIGHT, then restore it.
FRAME's own character size is saved, not its root Window subtotal, so a
minibuffer or tab bar cannot shrink the frame on every cleanup."
  (let* ((frame (selected-frame))
         (configuration (current-window-configuration))
         (original-width (frame-width frame))
         (original-height (frame-height frame)))
    (unwind-protect
        (progn
          (delete-other-windows)
          (set-frame-size frame width height)
          (funcall function frame))
      (herdr-layout-pane-host-forget-applied-weights frame)
      (herdr-layout-pane-host-forget-applied-geometry frame)
      (when (frame-live-p frame)
        (set-frame-size frame original-width original-height))
      (set-window-configuration configuration)
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (eq herdr-layout-pane-host-placeholder-role 'placeholder)
            (kill-buffer buffer)))))))

(defun herdr-m5-weight-fix--render (frame node)
  "Render NODE into FRAME without Terminal buffers."
  (herdr-layout-pane-host-render
   frame node
   :terminal-buffer-function (lambda (_terminal-key) nil)))

(defun herdr-m5-weight-fix--leaves (frame)
  "Return FRAME's measured geometry leaves in structural order."
  (let (leaves)
    (cl-labels ((walk (node)
                  (if (plist-get node :type)
                      (mapc #'walk (plist-get node :children))
                    (push node leaves))))
      (when-let* ((geometry
                   (herdr-layout-pane-host-frame-geometry frame)))
        (walk geometry)))
    (nreverse leaves)))

(defun herdr-m5-weight-fix--widths (frame)
  "Return the Pane Host leaf widths of FRAME in structural order."
  (mapcar (lambda (leaf) (plist-get leaf :width))
          (herdr-m5-weight-fix--leaves frame)))

(defun herdr-m5-weight-fix--heights (frame)
  "Return the Pane Host leaf heights of FRAME in structural order."
  (mapcar (lambda (leaf) (plist-get leaf :height))
          (herdr-m5-weight-fix--leaves frame)))

;;;; First build

(ert-deftest herdr-m5-weight-fix-first-build-applies-151-28 ()
  "A first build already uses the document's 151:28 weight share."
  (herdr-m5-weight-fix--with-frame
    200 24
    (lambda (frame)
      (herdr-m5-weight-fix--render
       frame (herdr-m5-weight-fix--row 151 28))
      (should (= 2 (length (herdr-layout-pane-host-windows frame))))
      (should (equal (list 169 31)
                     (herdr-m5-weight-fix--widths frame))))))

;;;; Weight signature change on an unchanged structure

(ert-deftest herdr-m5-weight-fix-weight-change-reapplies ()
  "Changing 1:1 to 151:28 without a structural change re-applies sizes."
  (herdr-m5-weight-fix--with-frame
    200 24
    (lambda (frame)
      (herdr-m5-weight-fix--render
       frame (herdr-m5-weight-fix--row 1 1))
      (let ((windows (herdr-layout-pane-host-windows frame)))
        (should (equal (list 100 100)
                       (herdr-m5-weight-fix--widths frame)))
        ;; The document weight arrives after the first build.  The shape is
        ;; identical, so only the weight signature can trigger this.
        (herdr-m5-weight-fix--render
         frame (herdr-m5-weight-fix--row 151 28))
        (should (equal windows
                       (herdr-layout-pane-host-windows frame)))
        (should (equal (list 169 31)
                       (herdr-m5-weight-fix--widths frame)))))))

;;;; Unchanged weights

(ert-deftest herdr-m5-weight-fix-unchanged-weights-keep-window-state ()
  "An unchanged weight refresh keeps identity, point, window-start and focus."
  (herdr-m5-weight-fix--with-frame
    200 24
    (lambda (frame)
      (herdr-m5-weight-fix--render
       frame (herdr-m5-weight-fix--row 151 28))
      (let* ((windows (herdr-layout-pane-host-windows frame))
             (first (nth 0 windows))
             (second (nth 1 windows))
             (selected (frame-selected-window frame))
             (widths (herdr-m5-weight-fix--widths frame)))
        (set-window-point first 3)
        (set-window-start first 1)
        (set-window-point second 2)
        (set-window-start second 1)
        (herdr-m5-weight-fix--render
         frame (herdr-m5-weight-fix--row 151 28))
        (should (equal windows
                       (herdr-layout-pane-host-windows frame)))
        (should (equal widths
                       (herdr-m5-weight-fix--widths frame)))
        (should (eq selected (frame-selected-window frame)))
        (should (= 3 (window-point first)))
        (should (= 1 (window-start first)))
        (should (= 2 (window-point second)))
        (should (= 1 (window-start second)))))))

;;;; Nested structure

(ert-deftest herdr-m5-weight-fix-nested-row-column-applies ()
  "A row whose right child is a block column applies weights per parent."
  (herdr-m5-weight-fix--with-frame
    120 24
    (lambda (frame)
      (herdr-m5-weight-fix--render
       frame
       (herdr-m5-weight-fix--container
        'row
        (list (herdr-m5-weight-fix--pane "pane-a" 2)
              (herdr-m5-weight-fix--container
               'column
               (list (herdr-m5-weight-fix--pane "pane-b" 3)
                     (herdr-m5-weight-fix--pane "pane-c" 1))
               1))))
      (should (equal (list 80 40 40)
                     (herdr-m5-weight-fix--widths frame)))
      (let ((heights (herdr-m5-weight-fix--heights frame)))
        (should (= 3 (length heights)))
        (should (> (nth 1 heights) (nth 2 heights)))
        (should (<= (abs (- (nth 1 heights)
                            (* 3 (nth 2 heights))))
                    3))))))

;;;; Too narrow

(ert-deftest herdr-m5-weight-fix-narrow-falls-back-to-equal ()
  "An unsatisfiable ratio still falls back to weight 1 without error."
  (herdr-m5-weight-fix--with-frame
    80 24
    (lambda (frame)
      (herdr-m5-weight-fix--render
       frame (herdr-m5-weight-fix--row 9 1))
      (should (equal (list 40 40)
                     (herdr-m5-weight-fix--widths frame)))
      (dolist (window (herdr-layout-pane-host-windows frame))
        (should (window-live-p window))
        (should (>= (window-total-width window) window-min-width))))))

;;;; No write-back loop

(ert-deftest herdr-m5-weight-fix-application-does-not-write-back ()
  "A weight re-application is guarded and is not measured back."
  (herdr-m5-weight-fix--with-frame
    200 24
    (lambda (frame)
      (let* ((layout (herdr-layout-create 'm5-weight-fix-guard))
             (unguarded nil)
             (calls nil)
             (herdr-layout-window-commands-layout-write-function
              (lambda (_frame) (push t calls))))
        (unwind-protect
            (progn
              (herdr-layout-activate-frame layout frame)
              (herdr-m5-weight-fix--render
               frame (herdr-m5-weight-fix--row 1 1))
              (advice-add
               'window-resize-no-error
               :before
               (lambda (&rest _arguments)
                 (unless herdr-layout-pane-host--in-mutation
                   (setq unguarded t)))
               '((name . herdr-m5-weight-fix-guard-probe)))
              (unwind-protect
                  (herdr-m5-weight-fix--render
                   frame (herdr-m5-weight-fix--row 151 28))
                (advice-remove 'window-resize-no-error
                               'herdr-m5-weight-fix-guard-probe))
              (should-not unguarded)
              (should (equal (list 169 31)
                             (herdr-m5-weight-fix--widths frame)))
              (should (herdr-layout-pane-host-applied-geometry-p frame))
              (herdr-layout-window-commands--layout-watch frame)
              (should-not herdr-layout-window-commands--layout-timer)
              (herdr-layout-window-commands-flush-layout-write)
              (should-not calls)
              ;; A real user resize is still written back normally.
              (window-resize
               (car (herdr-layout-pane-host-windows frame)) -5 t)
              (herdr-layout-window-commands--layout-watch frame)
              (should herdr-layout-window-commands--layout-timer)
              (herdr-layout-window-commands-flush-layout-write)
              (should (= 1 (length calls))))
          (herdr-layout-window-commands-uninstall-layout-watch)
          (herdr-layout-deactivate-frame frame))))))

;;;; Frame deletion

(ert-deftest herdr-m5-weight-fix-frame-delete-prunes-record ()
  "The frame-deletion hook drops a frame's applied weight signature."
  (herdr-m5-weight-fix--with-frame
    120 24
    (lambda (frame)
      (herdr-m5-weight-fix--render
       frame (herdr-m5-weight-fix--row 3 1))
      (should (equal (list 90 30)
                     (herdr-m5-weight-fix--widths frame)))
      (should
       (herdr-layout-pane-host-frame-applied-weight-signature frame))
      (should
       (assq frame herdr-layout-pane-host--applied-weight-signatures))
      ;; A real frame cannot be created or deleted in batch, so run the
      ;; registered deletion hook directly as `delete-frame-functions'
      ;; would before FRAME disappears.
      (should (memq #'herdr-layout-pane-host--on-frame-deleted
                    delete-frame-functions))
      (herdr-layout-pane-host--on-frame-deleted frame)
      (should-not
       (assq frame herdr-layout-pane-host--applied-weight-signatures))
      (should-not
       (herdr-layout-pane-host-frame-applied-weight-signature frame)))))

(provide 'herdr-m5-weight-fix-reapply-tests)
;;; herdr-m5-weight-fix-reapply-tests.el ends here
