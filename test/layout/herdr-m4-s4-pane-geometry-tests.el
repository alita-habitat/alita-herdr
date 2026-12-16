;;; herdr-m4-s4-pane-geometry-tests.el --- M4-S4 Pane Host geometry tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 4 coverage for the Emacs side of the size write-back: the Pane Host
;; geometry tree must mirror the real Window split tree, carry the stable Pane
;; id at every leaf and report the real total width/height so the document
;; weights are measured from what the user actually sees.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout-pane-host)

(defun herdr-m4-s4-geometry--pane (id)
  "Return a projected Terminal Pane ID."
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
        :binding-status 'missing))

(defun herdr-m4-s4-geometry--container (type children)
  "Return a projected container TYPE with CHILDREN."
  (list :node-id (format "%s-root" type)
        :type type
        :pane-p nil
        :display-p t
        :hidden nil
        :children children
        :floating nil
        :size nil))

(defun herdr-m4-s4-geometry--with-frame (function)
  "Call FUNCTION on a clean central frame and restore its windows."
  (let ((configuration (current-window-configuration)))
    (unwind-protect
        (progn
          (delete-other-windows)
          (funcall function (selected-frame)))
      (set-window-configuration configuration)
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (eq herdr-layout-pane-host-placeholder-role
                    'placeholder)
            (kill-buffer buffer)))))))

(ert-deftest herdr-m4-s4-geometry-mirrors-real-window-tree ()
  "A row containing a column reports the same structure as the Windows."
  (herdr-m4-s4-geometry--with-frame
    (lambda (frame)
      (let* ((tree
              (herdr-m4-s4-geometry--container
               'row
               (list
                (herdr-m4-s4-geometry--container
                 'column
                 (list (herdr-m4-s4-geometry--pane "pane-a")
                       (herdr-m4-s4-geometry--pane "pane-b")))
                (herdr-m4-s4-geometry--pane "pane-c"))))
             (result
              (herdr-layout-pane-host-render
               frame tree
               :terminal-buffer-function (lambda (_key) nil)))
             (windows (plist-get result :windows))
             (geometry
              (herdr-layout-pane-host-frame-geometry frame)))
        (should (= 3 (length windows)))
        (should (eq 'row (plist-get geometry :type)))
        (should (= 2 (length (plist-get geometry :children))))
        (let ((left (nth 0 (plist-get geometry :children)))
              (right (nth 1 (plist-get geometry :children))))
          (should (eq 'column (plist-get left :type)))
          (should (equal "pane-a"
                         (plist-get (nth 0 (plist-get left :children))
                                    :pane-id)))
          (should (equal "pane-b"
                         (plist-get (nth 1 (plist-get left :children))
                                    :pane-id)))
          (should (equal "pane-c" (plist-get right :pane-id)))
          ;; Every leaf carries the size of its real Window.
          (should (= (window-total-width (nth 0 windows))
                     (plist-get
                      (nth 0 (plist-get left :children)) :width)))
          (should (= (window-total-height (nth 1 windows))
                     (plist-get
                      (nth 1 (plist-get left :children)) :height)))
          (should (= (window-total-width (nth 2 windows))
                     (plist-get right :width))))
        (should (equal "pane-a"
                       (plist-get
                        (herdr-layout-pane-host-frame-pane-key frame)
                        :pane-id)))))))

(ert-deftest herdr-m4-s4-geometry-tracks-window-resize ()
  "Resizing one Pane Host leaf changes the measured geometry."
  (herdr-m4-s4-geometry--with-frame
    (lambda (frame)
      (let* ((tree
              (herdr-m4-s4-geometry--container
               'row
               (list (herdr-m4-s4-geometry--pane "pane-a")
                     (herdr-m4-s4-geometry--pane "pane-b"))))
             (result
              (herdr-layout-pane-host-render
               frame tree
               :terminal-buffer-function (lambda (_key) nil)))
             (windows (plist-get result :windows))
             (before
              (herdr-layout-pane-host-frame-geometry frame)))
        (should (= 2 (length windows)))
        (window-resize (nth 0 windows) 5 t)
        (let* ((after
                (herdr-layout-pane-host-frame-geometry frame))
               (before-left (plist-get (nth 0 (plist-get before :children))
                                       :width))
               (after-left (plist-get (nth 0 (plist-get after :children))
                                      :width)))
          (should (> after-left before-left))
          (should (= after-left
                     (window-total-width (nth 0 windows))))
          (should (= (+ after-left
                        (plist-get (nth 1 (plist-get after :children))
                                   :width))
                     (plist-get after :width))))))))

(ert-deftest herdr-m4-s4-geometry-without-pane-host-is-nil ()
  "A frame without Pane Host windows has no geometry and no Pane key."
  (herdr-m4-s4-geometry--with-frame
    (lambda (frame)
      (should-not (herdr-layout-pane-host-frame-geometry frame))
      (should-not (herdr-layout-pane-host-frame-pane-key frame)))))

(provide 'herdr-m4-s4-pane-geometry-tests)
;;; herdr-m4-s4-pane-geometry-tests.el ends here
