;;; herdr-m4-s4-window-structure-tests.el --- M4-S4 native Window structure tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 9 coverage for the Emacs side of structure write-back: a native
;; Window state swap moves Pane keys between Window positions, the measured
;; geometry follows, and the watcher coalesces several Window changes into one
;; write-back call without touching ordinary frames.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)
(require 'herdr-layout-pane-host)
(require 'herdr-layout-window-commands)

(defun herdr-m4-s4-window--pane (id)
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

(defun herdr-m4-s4-window--container (type children)
  "Return a projected container TYPE with CHILDREN."
  (list :node-id (format "%s-root" type)
        :type type
        :pane-p nil
        :display-p t
        :hidden nil
        :children children
        :floating nil
        :size nil))

(defun herdr-m4-s4-window--row-tree ()
  "Return a projected row with Pane A and Pane B."
  (herdr-m4-s4-window--container
   'row
   (list (herdr-m4-s4-window--pane "pane-a")
         (herdr-m4-s4-window--pane "pane-b"))))

(defun herdr-m4-s4-window--leaf-ids (geometry)
  "Return GEOMETRY's leaf Pane ids in structural order."
  (if (plist-get geometry :type)
      (apply #'append
             (mapcar #'herdr-m4-s4-window--leaf-ids
                     (plist-get geometry :children)))
    (list (plist-get geometry :pane-id))))

(defmacro herdr-m4-s4-window--with-frame (&rest body)
  "Run BODY on a clean active Layout frame with a two-Pane host."
  (declare (indent 0) (debug t))
  `(let* ((frame (selected-frame))
          (configuration (current-window-configuration))
          (layout (herdr-layout-create 'm4-s4-window-structure)))
     (unwind-protect
         (progn
           (delete-other-windows)
           (herdr-layout-activate-frame layout frame)
           (herdr-layout-pane-host-render
            frame (herdr-m4-s4-window--row-tree)
            :terminal-buffer-function (lambda (_key) nil))
           ,@body)
       (when (frame-live-p frame)
         (ignore-errors (herdr-layout-deactivate-frame frame)))
       (set-window-configuration configuration)
       (dolist (buffer (buffer-list))
         (with-current-buffer buffer
           (when (eq herdr-layout-pane-host-placeholder-role
                     'placeholder)
             (kill-buffer buffer)))))))

(ert-deftest herdr-m4-s4-window-swap-moves-pane-keys-and-geometry ()
  "`window-swap-states' moves Pane keys; measured geometry follows them."
  (herdr-m4-s4-window--with-frame
    (let* ((windows (herdr-layout-pane-host-windows frame))
           (before (plist-get
                    (herdr-layout-pane-host-frame-geometry frame)
                    :children)))
      (should (= 2 (length windows)))
      (should (equal '("pane-a" "pane-b")
                     (herdr-m4-s4-window--leaf-ids
                      (herdr-layout-pane-host-frame-geometry frame))))
      (window-swap-states (nth 0 windows) (nth 1 windows))
      (should (equal '("pane-b" "pane-a")
                     (mapcar
                      (lambda (window)
                        (plist-get
                         (herdr-layout-pane-host-window-pane-key window)
                         :pane-id))
                      windows)))
      (should (equal '("pane-b" "pane-a")
                     (herdr-m4-s4-window--leaf-ids
                      (herdr-layout-pane-host-frame-geometry frame))))
      ;; The measured size stayed with each Window position.
      (should (equal (mapcar (lambda (child) (plist-get child :width))
                             before)
                     (mapcar (lambda (child) (plist-get child :width))
                             (plist-get
                              (herdr-layout-pane-host-frame-geometry frame)
                              :children)))))))

(ert-deftest herdr-m4-s4-window-swap-advice-is-installed ()
  "Native swap interception installs and uninstalls with the rest."
  (unwind-protect
      (progn
        (herdr-layout-window-commands-uninstall)
        (herdr-layout-window-commands-install)
        (should (advice-member-p
                 #'herdr-layout-window-commands--note-window-swap
                 'window-swap-states))
        (herdr-layout-window-commands-uninstall)
        (should-not (advice-member-p
                     #'herdr-layout-window-commands--note-window-swap
                     'window-swap-states)))
    (herdr-layout-window-commands-uninstall)))

(ert-deftest herdr-m4-s4-window-watcher-coalesces-one-write ()
  "Several Window changes inside the delay share one write-back call."
  (herdr-m4-s4-window--with-frame
    (let* ((calls nil)
           (herdr-layout-window-commands-layout-write-function
            (lambda (current-frame) (push current-frame calls))))
      (herdr-layout-window-commands-install-layout-watch)
      (unwind-protect
          (progn
            (herdr-layout-window-commands--layout-watch frame)
            (herdr-layout-window-commands--layout-watch frame)
            (herdr-layout-window-commands--layout-watch frame)
            (should herdr-layout-window-commands--layout-timer)
            (herdr-layout-window-commands-flush-layout-write)
            (should-not herdr-layout-window-commands--layout-timer)
            (should (equal (list frame) calls)))
        (herdr-layout-window-commands-uninstall-layout-watch)))))

(ert-deftest herdr-m4-s4-window-watcher-ignores-non-pane-host-frames ()
  "An ordinary Window change schedules no Pane layout write."
  (let* ((configuration (current-window-configuration))
         (scheduled nil)
         (herdr-layout-window-commands-layout-write-function
          (lambda (_frame) (setq scheduled t))))
    (unwind-protect
        (progn
          (delete-other-windows)
          (split-window-below)
          (herdr-layout-window-commands-install-layout-watch)
          (herdr-layout-window-commands--layout-watch (selected-frame))
          (should-not herdr-layout-window-commands--layout-timer)
          (herdr-layout-window-commands-flush-layout-write)
          (should-not scheduled))
      (herdr-layout-window-commands-uninstall-layout-watch)
      (set-window-configuration configuration))))

(provide 'herdr-m4-s4-window-structure-tests)
;;; herdr-m4-s4-window-structure-tests.el ends here
