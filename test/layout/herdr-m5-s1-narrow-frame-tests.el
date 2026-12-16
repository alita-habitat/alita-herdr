;;; herdr-m5-s1-narrow-frame-tests.el --- M5-S1 item 2 tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 2 coverage for Pane Host builds and rebuilds at 120, 90 and 80
;; columns.  A narrow frame keeps the document ratio by compressing every
;; share, falls back to an equal split when a share would cross the Emacs
;; Window minimum, never signals, never produces an illegal Window, keeps
;; focus and never writes the measured geometry back to the document.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)
(require 'herdr-layout-pane-host)
(require 'herdr-layout-window-commands)

(defconst herdr-m5-s1-narrow-widths '(120 90 80)
  "Frame widths covered by the narrow screen item.")

(defun herdr-m5-s1-narrow--pane (id &optional weight)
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
        :binding-status 'missing
        :size (and weight
                   (list (cons "weight" weight)))))

(defun herdr-m5-s1-narrow--container (type children)
  "Return a projected container TYPE with CHILDREN."
  (list :node-id (format "%s-root" type)
        :type type
        :pane-p nil
        :display-p t
        :hidden nil
        :children children
        :floating nil
        :size nil))

(defun herdr-m5-s1-narrow--row-tree ()
  "Return a three-Pane row weighted 2:1:1."
  (herdr-m5-s1-narrow--container
   'row
   (list (herdr-m5-s1-narrow--pane "pane-a" 2)
         (herdr-m5-s1-narrow--pane "pane-b" 1)
         (herdr-m5-s1-narrow--pane "pane-c" 1))))

(defun herdr-m5-s1-narrow--nested-tree ()
  "Return Row(A, Column(B, Row(C, D))) with flat weights."
  (herdr-m5-s1-narrow--container
   'row
   (list (herdr-m5-s1-narrow--pane "pane-a")
         (herdr-m5-s1-narrow--container
          'column
          (list (herdr-m5-s1-narrow--pane "pane-b")
                (herdr-m5-s1-narrow--container
                 'row
                 (list (herdr-m5-s1-narrow--pane "pane-c")
                       (herdr-m5-s1-narrow--pane "pane-d"))))))))

(defun herdr-m5-s1-narrow--frame-width (frame)
  "Return FRAME's real Pane Host width from its root Window."
  (window-total-width (frame-root-window frame)))

(defun herdr-m5-s1-narrow--with-frame (width height function)
  "Call FUNCTION with a clean frame sized WIDTH by HEIGHT and restore it."
  (let* ((frame (selected-frame))
         (configuration (current-window-configuration))
         (original-width (herdr-m5-s1-narrow--frame-width frame))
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

(defun herdr-m5-s1-narrow--render (frame node)
  "Render NODE into FRAME without Terminal buffers."
  (herdr-layout-pane-host-render
   frame node
   :terminal-buffer-function (lambda (_key) nil)))

(defun herdr-m5-s1-narrow--leaves (frame)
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

(defun herdr-m5-s1-narrow--widths (frame)
  "Return the Pane Host leaf widths of FRAME in structural order."
  (mapcar (lambda (leaf) (plist-get leaf :width))
          (herdr-m5-s1-narrow--leaves frame)))

(defun herdr-m5-s1-narrow--pane-ids (frame)
  "Return the Pane Host leaf Pane ids of FRAME in structural order."
  (mapcar (lambda (leaf) (plist-get leaf :pane-id))
          (herdr-m5-s1-narrow--leaves frame)))

(ert-deftest herdr-m5-s1-narrow-widths-apply-proportional-share ()
  "A 2:1:1 row keeps its ratio and stays legal at 120, 90 and 80 columns."
  (dolist (width herdr-m5-s1-narrow-widths)
    (herdr-m5-s1-narrow--with-frame
      width 24
      (lambda (frame)
        (should (= width (herdr-m5-s1-narrow--frame-width frame)))
        (herdr-m5-s1-narrow--render
         frame (herdr-m5-s1-narrow--row-tree))
        (let ((widths (herdr-m5-s1-narrow--widths frame)))
          (should (= 3 (length widths)))
          (should (= width (apply #'+ widths)))
          ;; 2:1:1 up to the one column integer rounding may shift.
          (should (<= (abs (- (nth 0 widths)
                              (* 2 (nth 1 widths))))
                      2))
          (should (<= (abs (- (nth 1 widths) (nth 2 widths))) 1))
          (dolist (window (herdr-layout-pane-host-windows frame))
            (should (window-live-p window))
            (should (>= (window-total-width window)
                        window-min-width))))
        (should (equal '("pane-a" "pane-b" "pane-c")
                       (herdr-m5-s1-narrow--pane-ids frame)))))))

(ert-deftest herdr-m5-s1-narrow-widths-shrink-without-reallocating ()
  "Each Pane only shrinks as the frame narrows; no share is reallocated."
  (let (previous)
    (dolist (width (reverse herdr-m5-s1-narrow-widths))
      (herdr-m5-s1-narrow--with-frame
        width 24
        (lambda (frame)
          (herdr-m5-s1-narrow--render
           frame (herdr-m5-s1-narrow--row-tree))
          (let ((widths (herdr-m5-s1-narrow--widths frame)))
            (when previous
              (cl-loop for now in widths
                       for before in previous
                       do (should (>= now before))))
            (setq previous widths)))))))

(ert-deftest herdr-m5-s1-narrow-widths-fall-back-below-minimum ()
  "A 7:2:1 share at 80 columns falls back to an even split, without error."
  (herdr-m5-s1-narrow--with-frame
    80 24
    (lambda (frame)
      (herdr-m5-s1-narrow--render
       frame
       (herdr-m5-s1-narrow--container
        'row
        (list (herdr-m5-s1-narrow--pane "pane-a" 7)
              (herdr-m5-s1-narrow--pane "pane-b" 2)
              (herdr-m5-s1-narrow--pane "pane-c" 1))))
      (let ((widths (herdr-m5-s1-narrow--widths frame)))
        (should (= 80 (apply #'+ widths)))
        (should (<= (- (apply #'max widths) (apply #'min widths)) 1))
        (dolist (window (herdr-layout-pane-host-windows frame))
          (should (window-live-p window))
          (should (>= (window-total-width window) window-min-width)))))))

(ert-deftest herdr-m5-s1-narrow-rebuild-keeps-ratio-and-focus ()
  "A narrow rebuild re-applies the ratio and keeps the selected Pane."
  (dolist (width herdr-m5-s1-narrow-widths)
    (herdr-m5-s1-narrow--with-frame
      width 24
      (lambda (frame)
        (let ((expected
               (list (round (/ (* width 3.0) 4))
                     (- width (round (/ (* width 3.0) 4))))))
          (herdr-m5-s1-narrow--render
           frame
           (herdr-m5-s1-narrow--container
            'row
            (list (herdr-m5-s1-narrow--pane "pane-a" 3)
                  (herdr-m5-s1-narrow--pane "pane-b" 1))))
          (should (equal expected
                         (herdr-m5-s1-narrow--widths frame)))
          (herdr-layout-pane-host-focus-pane
           frame (list :machine-id "machine"
                       :space-id "space"
                       :tab-id "tab"
                       :pane-id "pane-b"))
          (should (equal "pane-b"
                         (plist-get
                          (herdr-layout-pane-host-focused-pane-key frame)
                          :pane-id)))
          ;; A different structure at the same narrow width, then the
          ;; weighted row again: the ratio comes back and the selection
          ;; follows its Pane.
          (herdr-m5-s1-narrow--render
           frame (herdr-m5-s1-narrow--nested-tree))
          (herdr-m5-s1-narrow--render
           frame
           (herdr-m5-s1-narrow--container
            'row
            (list (herdr-m5-s1-narrow--pane "pane-a" 3)
                  (herdr-m5-s1-narrow--pane "pane-b" 1))))
          (should (equal expected
                         (herdr-m5-s1-narrow--widths frame)))
          (should (equal "pane-b"
                         (plist-get
                          (herdr-layout-pane-host-focused-pane-key frame)
                          :pane-id))))))))

(ert-deftest herdr-m5-s1-narrow-nested-build-is-legal ()
  "A nested build at 80 columns produces four legal leaves."
  (herdr-m5-s1-narrow--with-frame
    80 24
    (lambda (frame)
      (herdr-m5-s1-narrow--render
       frame (herdr-m5-s1-narrow--nested-tree))
      (should (equal '("pane-a" "pane-b" "pane-c" "pane-d")
                     (herdr-m5-s1-narrow--pane-ids frame)))
      (should (= 80
                 (plist-get
                  (herdr-layout-pane-host-frame-geometry frame)
                  :width)))
      (dolist (window (herdr-layout-pane-host-windows frame))
        (should (window-live-p window))
        (should (>= (window-total-width window) window-min-width))
        (should (>= (window-total-height window) window-min-height))))))

(ert-deftest herdr-m5-s1-narrow-applied-geometry-is-not-written-back ()
  "A narrow applied layout is not measured back into the document."
  (herdr-m5-s1-narrow--with-frame
    80 24
    (lambda (frame)
      (let* ((layout (herdr-layout-create 'm5-s1-narrow))
             (scheduled nil)
             (herdr-layout-window-commands-layout-write-function
              (lambda (_frame) (setq scheduled t))))
        (unwind-protect
            (progn
              (herdr-layout-activate-frame layout frame)
              ;; 3:2:1 at 80 columns cannot come out of the split chain
              ;; itself, so the application really moves a divider.
              (herdr-m5-s1-narrow--render
               frame
               (herdr-m5-s1-narrow--container
                'row
                (list (herdr-m5-s1-narrow--pane "pane-a" 3)
                      (herdr-m5-s1-narrow--pane "pane-b" 2)
                      (herdr-m5-s1-narrow--pane "pane-c" 1))))
              (should (equal (list 40 27 13)
                             (herdr-m5-s1-narrow--widths frame)))
              (should (herdr-layout-pane-host-applied-geometry-p frame))
              (herdr-layout-window-commands--layout-watch frame)
              (should-not herdr-layout-window-commands--layout-timer)
              (herdr-layout-window-commands-flush-layout-write)
              (should-not scheduled))
          (herdr-layout-window-commands-uninstall-layout-watch)
          (herdr-layout-deactivate-frame frame))))))

(provide 'herdr-m5-s1-narrow-frame-tests)
;;; herdr-m5-s1-narrow-frame-tests.el ends here
