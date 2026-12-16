;;; herdr-layout-pane-host-tests.el --- Pane Host ERT -*- lexical-binding: t; -*-

;;; Commentary:

;; Verify default row/column mapping, Terminal buffer substitution and
;; placeholder fallback without involving Session or Transport.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout-pane-host)

(defun herdr-layout-pane-host-tests--pane
    (id terminal &optional type)
  "Return projected Pane ID with TERMINAL reference and TYPE."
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
        :space-key '(:machine-id "machine" :space-id "space")
        :tab-key '(:machine-id "machine" :space-id "space"
                   :tab-id "tab")
        :display-title id
        :content-type (or type 'terminal)
        :terminal-address terminal
        :terminal-key (and terminal
                           (list :core-id "machine"
                                 :address terminal))
        :binding-status (if terminal 'bound 'missing)))

(defun herdr-layout-pane-host-tests--container (type children)
  "Return projected container TYPE with CHILDREN."
  (list :node-id (format "%s-root" type)
        :type type
        :pane-p nil
        :display-p t
        :hidden nil
        :children children
        :floating nil
        :size nil))

(defun herdr-layout-pane-host-tests--with-central-frame (function)
  "Call FUNCTION on a clean central frame and restore its windows."
  (let ((frame (selected-frame))
        (configuration (current-window-configuration)))
    (unwind-protect
        (progn
          (delete-other-windows)
          (funcall function frame))
      (set-window-configuration configuration)
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (eq herdr-layout-pane-host-placeholder-role
                    'placeholder)
            (kill-buffer buffer)))))))

(ert-deftest herdr-layout-pane-host-row-column-terminal-buffers ()
  "A nested row/column tree maps to three Pane Host leaves."
  (herdr-layout-pane-host-tests--with-central-frame
    (lambda (frame)
      (let* ((t1 (generate-new-buffer " *pane-host-t1*"))
             (t2 (generate-new-buffer " *pane-host-t2*"))
             (mod-pane
              (herdr-layout-pane-host-tests--pane
               "mod" nil 'mod))
             (tree
              (herdr-layout-pane-host-tests--container
               'row
               (list
                (herdr-layout-pane-host-tests--pane "p1" "t1")
                (herdr-layout-pane-host-tests--container
                 'column
                 (list
                  (herdr-layout-pane-host-tests--pane "p2" "t2")
                  mod-pane)))))
             (selected-before (frame-selected-window frame))
             result)
        (unwind-protect
            (progn
              (setq result
                    (herdr-layout-pane-host-render
                     frame tree
                     :terminal-buffer-function
                     (lambda (terminal-key)
                       (pcase (plist-get terminal-key :address)
                         ("t1" t1)
                         ("t2" t2)))))
              (should (= 3 (length (window-list frame 'no-minibuf))))
              (should (= 3
                         (length
                          (herdr-layout-pane-host-windows frame))))
              (let* ((windows (plist-get result :windows))
                     (buffers
                      (mapcar
                       (lambda (window)
                         (buffer-name (window-buffer window)))
                       windows)))
                (should (member (buffer-name t1) buffers))
                (should (member (buffer-name t2) buffers))
                (should
                 (cl-some
                  (lambda (window)
                    (with-current-buffer (window-buffer window)
                      (eq herdr-layout-pane-host-placeholder-role
                          'placeholder)))
                  windows)))
              ;; Passive render is focus-neutral.
              (should (eq selected-before
                          (frame-selected-window frame)))
              ;; Only the explicit focus helper selects a Pane.
              (should
               (herdr-layout-pane-host-focus-pane
                frame (plist-get mod-pane :pane-key)))
              (should
               (equal
                (plist-get mod-pane :pane-key)
                (herdr-layout-pane-host-window-pane-key
                 (frame-selected-window frame)))))
          (when (buffer-live-p t1) (kill-buffer t1))
          (when (buffer-live-p t2) (kill-buffer t2)))))))

(ert-deftest herdr-layout-pane-host-deep-tree-resolves-shared-root ()
  "A, B and C in a three-level Window tree share one highest root."
  (herdr-layout-pane-host-tests--with-central-frame
    (lambda (frame)
      (let* ((p1 (herdr-layout-pane-host-tests--pane "p1" "t1"))
             (p2 (herdr-layout-pane-host-tests--pane "p2" "t2"))
             (p3 (herdr-layout-pane-host-tests--pane "p3" "t3"))
             (tree
              (herdr-layout-pane-host-tests--container
               'row
               (list
                (herdr-layout-pane-host-tests--container
                 'column (list p1 p2))
                p3)))
             result windows root)
        (setq result
              (herdr-layout-pane-host-render
               frame tree
               :terminal-buffer-function (lambda (_key) nil)))
        (setq windows (plist-get result :windows)
              root (plist-get result :root))
        (should (= 3 (length windows)))
        (should root)
        (should-not (herdr-layout-pane-host-window-p root))
        ;; A and B are two levels below the shared root, C one level below.
        (should (eq root (window-parent (window-parent (nth 0 windows)))))
        (should (eq root (window-parent (window-parent (nth 1 windows)))))
        (should (eq root (window-parent (nth 2 windows))))
        (dolist (window windows)
          (should (eq root
                      (herdr-layout-pane-host-subtree-root window))))))))

(ert-deftest herdr-layout-pane-host-first-leaf-descends-internal-row ()
  "The first leaf walk descends through a valid, non-live internal Row.
Internal combination Windows are `window-valid-p' but not `window-live-p';
the walk must still reach the leftmost Pane Host leaf."
  (herdr-layout-pane-host-tests--with-central-frame
    (lambda (frame)
      (let* ((p1 (herdr-layout-pane-host-tests--pane "p1" "t1"))
             (p2 (herdr-layout-pane-host-tests--pane "p2" "t2"))
             (p3 (herdr-layout-pane-host-tests--pane "p3" "t3"))
             (tree
              (herdr-layout-pane-host-tests--container
               'row
               (list
                (herdr-layout-pane-host-tests--container
                 'column (list p1 p2))
                p3)))
             result root windows)
        (setq result
              (herdr-layout-pane-host-render
               frame tree
               :terminal-buffer-function (lambda (_key) nil)))
        (setq root (plist-get result :root)
              windows (plist-get result :windows))
        (should (= 3 (length windows)))
        (should (window-valid-p root))
        (should-not (window-live-p root))
        ;; A is the first leaf below the internal Row.
        (should (eq (nth 0 windows)
                    (herdr-layout-pane-host--first-leaf root)))
        ;; Selecting C keeps C and every Window across a passive render.
        (select-window (nth 2 windows))
        (let ((again
               (herdr-layout-pane-host-render
                frame tree
                :terminal-buffer-function (lambda (_key) nil))))
          (should (eq (nth 2 windows) (frame-selected-window frame)))
          (should (equal windows (plist-get again :windows))))))))

(ert-deftest herdr-layout-pane-host-missing-terminal-is-stable-placeholder ()
  "An unresolved Terminal keeps its Pane Window and returns attach data."
  (herdr-layout-pane-host-tests--with-central-frame
    (lambda (frame)
      (let* ((pane
              (herdr-layout-pane-host-tests--pane "p1" "missing"))
             (tree
              (herdr-layout-pane-host-tests--container
               'row (list pane)))
             (selected-before (frame-selected-window frame))
             result)
        (setq result
              (herdr-layout-pane-host-render
               frame tree
               :terminal-buffer-function (lambda (_key) nil)))
        (should (= 1 (length (plist-get result :windows))))
        (should (= 1 (length (plist-get result :requests))))
        (should
         (equal (plist-get pane :terminal-key)
                (plist-get (car (plist-get result :requests))
                           :terminal-key)))
        (should (eq selected-before (frame-selected-window frame)))
        (let ((resize
               (car (herdr-layout-pane-host-resize-requests frame))))
          (should (equal (plist-get pane :terminal-key)
                         (plist-get resize :terminal-key)))
          (should (> (plist-get resize :columns) 0))
          (should (> (plist-get resize :rows) 0)))
        (with-current-buffer
            (window-buffer (car (plist-get result :windows)))
          (should (eq herdr-layout-pane-host-placeholder-role
                      'placeholder))
          (should (string-match-p "missing" (buffer-string))))))))

(ert-deftest herdr-layout-pane-host-bind-buffer-preserves-window ()
  "A ready Terminal buffer replaces the placeholder in the same Window."
  (herdr-layout-pane-host-tests--with-central-frame
    (lambda (frame)
      (let* ((pane
              (herdr-layout-pane-host-tests--pane "p1" "t1"))
             (tree
              (herdr-layout-pane-host-tests--container
               'row (list pane)))
             (terminal (generate-new-buffer " *pane-host-ready*"))
             (result
              (herdr-layout-pane-host-render
               frame tree :terminal-buffer-function (lambda (_key) nil)))
             (window (car (plist-get result :windows))))
        (unwind-protect
            (progn
              (herdr-layout-pane-host-bind-buffer
               frame (plist-get pane :pane-key) terminal)
              (should (eq window
                          (cl-find-if
                           (lambda (candidate)
                             (eq terminal (window-buffer candidate)))
                           (window-list frame 'no-minibuf))))
              (should (herdr-layout-pane-host-window-p window)))
          (when (buffer-live-p terminal)
            (kill-buffer terminal)))))))

(ert-deftest herdr-layout-pane-host-preserves-selected-user-file ()
  "Introducing Pane Host beside a selected file does not hide that file."
  (herdr-layout-pane-host-tests--with-central-frame
    (lambda (frame)
      (let* ((user (generate-new-buffer " *pane-host-user-file*"))
             (pane
              (herdr-layout-pane-host-tests--pane "p1" "t1"))
             (tree
              (herdr-layout-pane-host-tests--container
               'row (list pane))))
        (unwind-protect
            (progn
              (with-current-buffer user
                (setq buffer-file-name
                      (expand-file-name "user.txt" temporary-file-directory)))
              (set-window-buffer (selected-window) user)
              (herdr-layout-pane-host-render
               frame tree :terminal-buffer-function (lambda (_key) nil))
              (should
               (cl-find-if
                (lambda (window)
                  (eq user (window-buffer window)))
                (window-list frame 'no-minibuf)))
              (should (= 1
                         (length
                          (herdr-layout-pane-host-windows frame)))))
          (when (buffer-live-p user)
            (kill-buffer user)))))))

(ert-deftest herdr-layout-pane-host-render-is-focus-neutral-and-stable ()
  "Repeated passive renders reuse Windows and keep visible keys/requests apart."
  (herdr-layout-pane-host-tests--with-central-frame
    (lambda (frame)
      (let* ((t1 (generate-new-buffer " *pane-host-stable-t1*"))
             (t2 (generate-new-buffer " *pane-host-stable-t2*"))
             (p1 (herdr-layout-pane-host-tests--pane "p1" "t1"))
             (p2 (herdr-layout-pane-host-tests--pane "p2" "t2"))
             (tree
              (herdr-layout-pane-host-tests--container
               'row (list p1 p2)))
             (selected-before (frame-selected-window frame))
             first second)
        (unwind-protect
            (progn
              ;; First render resolves both Panes to placeholders.
              (setq first
                    (herdr-layout-pane-host-render
                     frame tree
                     :terminal-buffer-function (lambda (_key) nil)))
              (should (= 2 (length (plist-get first :requests))))
              (should
               (equal
                (list (plist-get p1 :terminal-key)
                      (plist-get p2 :terminal-key))
                (plist-get first :visible-terminal-keys)))
              (should (eq selected-before
                          (frame-selected-window frame)))
              ;; The second render has live buffers and therefore no
              ;; attach requests, but both Terminals remain visible.
              (setq second
                    (herdr-layout-pane-host-render
                     frame tree
                     :terminal-buffer-function
                     (lambda (terminal-key)
                       (pcase (plist-get terminal-key :address)
                         ("t1" t1)
                         ("t2" t2)))))
              (should-not (plist-get second :requests))
              (should
               (equal
                (plist-get first :visible-terminal-keys)
                (plist-get second :visible-terminal-keys)))
              (should
               (equal (plist-get first :windows)
                      (plist-get second :windows)))
              (should (eq selected-before
                          (frame-selected-window frame))))
          (when (buffer-live-p t1) (kill-buffer t1))
          (when (buffer-live-p t2) (kill-buffer t2)))))))

(ert-deftest herdr-layout-pane-host-mutations-are-guarded ()
  "Pane buffer resolution and rendering run under the feedback guard."
  (herdr-layout-pane-host-tests--with-central-frame
    (lambda (frame)
      (let ((pane (herdr-layout-pane-host-tests--pane "p1" "t1"))
            (tree nil)
            (saw-resolve nil)
            (unguarded nil))
        (setq tree
              (herdr-layout-pane-host-tests--container
               'row (list pane)))
        (herdr-layout-pane-host-render
         frame tree
         :terminal-buffer-function
         (lambda (_key)
           (setq saw-resolve t)
           (unless herdr-layout-pane-host--in-mutation
             (setq unguarded t))
           nil))
        (should saw-resolve)
        (should-not unguarded)))))

(ert-deftest herdr-layout-pane-host-minibuffer-is-never-an-anchor ()
  "Rendering while the minibuffer is selected leaves it untouched."
  (herdr-layout-pane-host-tests--with-central-frame
    (lambda (frame)
      (let* ((mini (minibuffer-window frame))
             (pane (herdr-layout-pane-host-tests--pane "p1" "t1"))
             (tree
              (herdr-layout-pane-host-tests--container
               'row (list pane))))
        (unwind-protect
            (progn
              (select-window mini)
              (herdr-layout-pane-host-render
               frame tree :terminal-buffer-function (lambda (_key) nil))
              (should (eq mini (frame-selected-window frame)))
              (should-not (herdr-layout-pane-host-window-p mini))
              (should (= 1
                         (length
                          (herdr-layout-pane-host-windows frame)))))
          (select-window (frame-first-window frame)))))))

(defun herdr-layout-pane-host-tests--flat-row (count)
  "Return a flat row with COUNT Terminal Panes."
  (herdr-layout-pane-host-tests--container
   'row
   (cl-loop for index from 1 to count
            collect
            (herdr-layout-pane-host-tests--pane
             (format "p%d" index)
             (format "t%d" index)))))

(defmacro herdr-layout-pane-host-tests--with-sized-frame
    (width height &rest body)
  "Run BODY on a clean frame sized WIDTH by HEIGHT and restore it."
  (declare (indent 2) (debug t))
  `(let* ((frame (selected-frame))
          (configuration (current-window-configuration))
          (original-width (frame-width frame))
          (original-height (frame-height frame)))
     (unwind-protect
         (progn
           (delete-other-windows)
           (set-frame-size frame ,width ,height)
           (herdr-layout-pane-host-reset-frame frame)
           ,@body)
       (when (frame-live-p frame)
         (condition-case nil
             (herdr-layout-pane-host-reset-frame frame)
           (error nil))
         (ignore-errors
           (set-frame-size frame original-width original-height)))
       (set-window-configuration configuration)
       (dolist (buffer (buffer-list))
         (when (with-current-buffer buffer
                 (eq herdr-layout-pane-host-placeholder-role
                     'placeholder))
           (kill-buffer buffer))))))

(defun herdr-layout-pane-host-tests--same-window-set-p (left right)
  "Return non-nil when LEFT and RIGHT contain the same live windows."
  (and (= (length left) (length right))
       (cl-every (lambda (window) (memq window right)) left)))

(defun herdr-layout-pane-host-tests--unique-buffers (windows)
  "Return non-nil when every WINDOW displays a distinct buffer."
  (let ((buffers (mapcar #'window-buffer windows)))
    (and (= (length buffers) (length (delete-dups (copy-sequence buffers))))
         ;; No Terminal/Pane Host buffer is shown twice.
         (= (length buffers)
            (length (delete-dups (copy-sequence buffers)))))))

(defun herdr-layout-pane-host-tests--unique-pane-keys (windows)
  "Return non-nil when every WINDOW has a distinct Pane key."
  (let ((keys
         (delq nil
               (mapcar #'herdr-layout-pane-host-window-pane-key
                       windows))))
    (and (= (length windows) (length keys))
         (= (length keys) (length (delete-dups (copy-tree keys t)))))))

(ert-deftest herdr-layout-pane-host-seven-panes-have-no-extra-windows ()
  "Seven document Panes create exactly seven windows and remain stable.
This reproduces the repeated-new-Terminal shape without a real Core: a flat
row of seven Panes.  Repeated renders must not split additional windows or
display the same Terminal buffer twice."
  (herdr-layout-pane-host-tests--with-sized-frame
    80 24
    (let* ((tree (herdr-layout-pane-host-tests--flat-row 7))
           (tree-before (copy-tree tree))
           (result
            (herdr-layout-pane-host-render
             frame tree
             :terminal-buffer-function (lambda (_key) nil)))
           (windows (herdr-layout-pane-host-windows frame))
           (live (window-list frame 'no-minibuf)))
      (should-not (plist-get result :fallback))
      (should (= 7 (length windows)))
      (should (= 7 (length live)))
      (should (herdr-layout-pane-host-tests--same-window-set-p
               live windows))
      (should (herdr-layout-pane-host-tests--unique-pane-keys windows))
      (should (herdr-layout-pane-host-tests--unique-buffers windows))
      (should (equal tree tree-before))
      (let ((identity (copy-sequence windows)))
        (dotimes (_ 3)
          (herdr-layout-pane-host-render
           frame tree
           :terminal-buffer-function (lambda (_key) nil))
          (should (= 7
                     (length
                      (herdr-layout-pane-host-windows frame))))
          (should (herdr-layout-pane-host-tests--same-window-set-p
                   identity
                   (herdr-layout-pane-host-windows frame))))
        (should (= 7 (length (window-list frame 'no-minibuf))))))))

(ert-deftest herdr-layout-pane-host-incremental-pane-growth-has-no-leak ()
  "Rendering after each new Terminal keeps exactly the projected Pane count.
This is the repeated New Terminal sequence with a frame narrow enough that
the old nested split chain failed and leaked unowned windows."
  (herdr-layout-pane-host-tests--with-sized-frame
    88 24
    (cl-loop
     for count from 1 to 7
     do
     (herdr-layout-pane-host-render
      frame (herdr-layout-pane-host-tests--flat-row count)
      :terminal-buffer-function (lambda (_key) nil))
     (let ((windows (herdr-layout-pane-host-windows frame))
           (live (window-list frame 'no-minibuf)))
       (should (= count (length windows)))
       (should (= count (length live)))
       (should (herdr-layout-pane-host-tests--same-window-set-p
                live windows))
       (should (herdr-layout-pane-host-tests--unique-pane-keys windows))
       (should (herdr-layout-pane-host-tests--unique-buffers windows))
       (should (= count
                  (length
                   (delete-dups
                    (mapcar (lambda (window)
                              (window-buffer window))
                            windows)))))))))

(ert-deftest herdr-layout-pane-host-fallback-has-no-unowned-windows ()
  "A too-narrow seven-Pane layout falls back to one owned window.
Any split failure must roll back every created window; the fallback keeps
a single Pane Host window and never leaves scratch duplicates behind."
  (herdr-layout-pane-host-tests--with-sized-frame
    14 24
    (let* ((tree (herdr-layout-pane-host-tests--flat-row 7))
           (result
            (herdr-layout-pane-host-render
             frame tree
             :terminal-buffer-function (lambda (_key) nil)))
           (windows (herdr-layout-pane-host-windows frame))
           (live (window-list frame 'no-minibuf)))
      (should (plist-get result :fallback))
      (should (= 1 (length windows)))
      (should (= 1 (length live)))
      (should (eq (car windows) (car live)))
      ;; A second render must not accumulate another fallback window.
      (herdr-layout-pane-host-render
       frame tree :terminal-buffer-function (lambda (_key) nil))
      (should (= 1
                 (length (herdr-layout-pane-host-windows frame))))
      (should (= 1 (length (window-list frame 'no-minibuf)))))))

(ert-deftest herdr-layout-pane-host-stop-deletes-owned-windows-only ()
  "Pane Host cleanup deletes all Pane Host windows and keeps user windows."
  (herdr-layout-pane-host-tests--with-sized-frame
    200 30
    (let ((user-buffer (generate-new-buffer " *pane-host-user*"))
          (user-window (selected-window)))
      (unwind-protect
          (progn
            (set-window-buffer user-window user-buffer)
            (with-current-buffer user-buffer
              (insert "user content\n")
              (goto-char 4))
            (herdr-layout-pane-host-render
             frame (herdr-layout-pane-host-tests--flat-row 7)
             :terminal-buffer-function (lambda (_key) nil))
            (should (= 8 (length (window-list frame 'no-minibuf))))
            (should (window-live-p user-window))
            (should (eq user-buffer (window-buffer user-window)))
            (herdr-layout-pane-host-reset-frame frame)
            (should (= 1 (length (window-list frame 'no-minibuf))))
            (should (window-live-p user-window))
            (should (eq user-buffer (window-buffer user-window)))
            (with-current-buffer user-buffer
              (should (equal "user content\n" (buffer-string)))
              (should (= 4 (point))))
            (should-not (herdr-layout-pane-host-windows frame)))
        (when (buffer-live-p user-buffer)
          (kill-buffer user-buffer))))))

(ert-deftest herdr-layout-pane-host-stop-after-fallback-keeps-user-window ()
  "Stop after a failed many-Pane build removes the fallback and keeps user."
  (herdr-layout-pane-host-tests--with-sized-frame
    14 24
    (let ((user-buffer (generate-new-buffer " *pane-host-fallback-user*"))
          (user-window (selected-window)))
      (unwind-protect
          (progn
            (set-window-buffer user-window user-buffer)
            (with-current-buffer user-buffer
              (insert "keep me\n"))
            (let ((result
                   (herdr-layout-pane-host-render
                    frame (herdr-layout-pane-host-tests--flat-row 7)
                    :terminal-buffer-function (lambda (_key) nil))))
              (should (plist-get result :fallback))
              (should (= 2 (length (window-list frame 'no-minibuf)))))
            (herdr-layout-pane-host-reset-frame frame)
            (should (= 1 (length (window-list frame 'no-minibuf))))
            (should (window-live-p user-window))
            (should (eq user-buffer (window-buffer user-window)))
            (should (equal "keep me\n"
                           (with-current-buffer user-buffer
                             (buffer-string)))))
        (when (buffer-live-p user-buffer)
          (kill-buffer user-buffer))))))

(provide 'herdr-layout-pane-host-tests)
;;; herdr-layout-pane-host-tests.el ends here
