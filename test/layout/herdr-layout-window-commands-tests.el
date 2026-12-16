;;; herdr-layout-window-commands-tests.el --- M3-C1 window command ERT -*- lexical-binding: t; -*-

;;; Commentary:

;; M3-C1 regression coverage: native command fallback, Pane Host split
;; dispatch, `C-x 1' Pane Host subtree preservation, File Tree editor
;; creation and reuse, width units, and Side Window live-width persistence.

;;; Code:

(require 'ert)
(require 'herdr-test-helper)
(require 'cl-lib)
(require 'herdr-layout)
(require 'herdr-layout-window-commands)
(require 'herdr-layout-file-tree)

(declare-function file-tree-activate-line "file-tree" ())

(defvar file-tree-editor-window-function)
(defvar file-tree-follow-timer)
(defvar file-tree-side)

(defvar herdr-layout-window-commands-tests--actions nil
  "Actions recorded by the test dispatch seam.")

;;;; Fixtures

(defun herdr-layout-window-commands-tests--pane
    (machine space tab pane)
  "Return a projected Terminal Pane for the stable IDs."
  (let ((terminal-key (list :core-id machine :address pane)))
    (list :node-id pane
          :type 'block
          :pane-p t
          :display-p t
          :hidden nil
          :children nil
          :floating nil
          :space-key (list :machine-id machine :space-id space)
          :tab-key (list :machine-id machine :space-id space
                         :tab-id tab)
          :pane-key (list :machine-id machine :space-id space
                          :tab-id tab :pane-id pane)
          :pane-id pane
          :display-title pane
          :content-type 'terminal
          :terminal-address pane
          :terminal-key terminal-key
          :binding-status 'missing)))

(defun herdr-layout-window-commands-tests--container (id type children)
  "Return a projected container ID with TYPE and CHILDREN."
  (list :node-id id
        :type type
        :pane-p nil
        :display-p t
        :hidden nil
        :children children
        :floating nil
        :size nil))

(defun herdr-layout-window-commands-tests--tab
    (machine space tab panes &optional root)
  "Return a projected Tab containing PANES under ROOT."
  (let* ((root
          (or root
              (if (= 1 (length panes))
                  (car panes)
                (herdr-layout-window-commands-tests--container
                 tab 'row panes)))))
    (list :tab-key (list :machine-id machine :space-id space
                         :tab-id tab)
          :tab-id tab
          :name tab
          :panes panes
          :display-panes panes
          :pane-count (length panes)
          :terminal-count (length panes)
          :agent-count 0
          :root root)))

(defun herdr-layout-window-commands-tests--space
    (machine space name tabs)
  "Return a projected Space with NAME and TABS."
  (list :space-key (list :machine-id machine :space-id space)
        :name name
        :folder (format "/tmp/%s" space)
        :tab-count (length tabs)
        :agent-count 0
        :tabs tabs))

(defun herdr-layout-window-commands-tests--projection (spaces)
  "Return a joint Layout projection containing SPACES."
  (list
   :projection-version 1
   :routing (list :connection-generation 1
                  :subscription-epoch 1
                  :seq 10
                  :state 'ready)
   :documents nil
   :terminals nil
   :agents nil
   :pane-projection
   (list :spaces spaces :agents nil :agent-paths nil)))

(defun herdr-layout-window-commands-tests--single-pane-projection ()
  "Return a one-Space, one-Tab, one-Pane projection."
  (let* ((machine "core-test")
         (pane
          (herdr-layout-window-commands-tests--pane
           machine "space-a" "tab-a" "a1")))
    (herdr-layout-window-commands-tests--projection
     (list
      (herdr-layout-window-commands-tests--space
       machine "space-a" "Alpha"
       (list
        (herdr-layout-window-commands-tests--tab
         machine "space-a" "tab-a" (list pane))))))))

(defun herdr-layout-window-commands-tests--nested-projection ()
  "Return a projection whose root is a row of a Pane and a column of two."
  (let* ((machine "core-test")
         (p1 (herdr-layout-window-commands-tests--pane
              machine "space-a" "tab-a" "a1"))
         (p2 (herdr-layout-window-commands-tests--pane
              machine "space-a" "tab-a" "a2"))
         (p3 (herdr-layout-window-commands-tests--pane
              machine "space-a" "tab-a" "a3"))
         (root
          (herdr-layout-window-commands-tests--container
           "root" 'row
           (list
            p1
            (herdr-layout-window-commands-tests--container
             "column" 'column (list p2 p3))))))
    (herdr-layout-window-commands-tests--projection
     (list
      (herdr-layout-window-commands-tests--space
       machine "space-a" "Alpha"
       (list
        (herdr-layout-window-commands-tests--tab
         machine "space-a" "tab-a" (list p1 p2 p3) root)))))))

(defun herdr-layout-window-commands-tests--deep-nested-projection ()
  "Return a projection whose root is a row of a column of two and a Pane.
A is the first leaf of the nested Column, B its sibling, and C the direct
Row child.  A and B are therefore two Window levels below the Pane Host
root while C is one level below it."
  (let* ((machine "core-test")
         (a (herdr-layout-window-commands-tests--pane
             machine "space-a" "tab-a" "a1"))
         (b (herdr-layout-window-commands-tests--pane
             machine "space-a" "tab-a" "a2"))
         (c (herdr-layout-window-commands-tests--pane
             machine "space-a" "tab-a" "a3"))
         (root
          (herdr-layout-window-commands-tests--container
           "root" 'row
           (list
            (herdr-layout-window-commands-tests--container
             "column" 'column (list a b))
            c))))
    (herdr-layout-window-commands-tests--projection
     (list
      (herdr-layout-window-commands-tests--space
       machine "space-a" "Alpha"
       (list
        (herdr-layout-window-commands-tests--tab
         machine "space-a" "tab-a" (list a b c) root)))))))

(defun herdr-layout-window-commands-tests--four-pane-projection ()
  "Return the deep projection with C split into a bottom sibling D.
The horizontal widths of the Editor, the A/B Column, C and the Side
Window stay valid because D only takes vertical space from C."
  (let* ((machine "core-test")
         (a (herdr-layout-window-commands-tests--pane
             machine "space-a" "tab-a" "a1"))
         (b (herdr-layout-window-commands-tests--pane
             machine "space-a" "tab-a" "a2"))
         (c (herdr-layout-window-commands-tests--pane
             machine "space-a" "tab-a" "a3"))
         (d (herdr-layout-window-commands-tests--pane
             machine "space-a" "tab-a" "a4"))
         (root
          (herdr-layout-window-commands-tests--container
           "root" 'row
           (list
            (herdr-layout-window-commands-tests--container
             "column" 'column (list a b))
            (herdr-layout-window-commands-tests--container
             "right-column" 'column (list c d))))))
    (herdr-layout-window-commands-tests--projection
     (list
      (herdr-layout-window-commands-tests--space
       machine "space-a" "Alpha"
       (list
        (herdr-layout-window-commands-tests--tab
         machine "space-a" "tab-a" (list a b c d) root)))))))

(defun herdr-layout-window-commands-tests--four-pane-row-projection ()
  "Return the deep projection with C and D nested under an inner Row."
  (let* ((machine "core-test")
         (a (herdr-layout-window-commands-tests--pane
             machine "space-a" "tab-a" "a1"))
         (b (herdr-layout-window-commands-tests--pane
             machine "space-a" "tab-a" "a2"))
         (c (herdr-layout-window-commands-tests--pane
             machine "space-a" "tab-a" "a3"))
         (d (herdr-layout-window-commands-tests--pane
             machine "space-a" "tab-a" "a4"))
         (root
          (herdr-layout-window-commands-tests--container
           "root" 'row
           (list
            (herdr-layout-window-commands-tests--container
             "column" 'column (list a b))
            (herdr-layout-window-commands-tests--container
             "right-row" 'row (list c d))))))
    (herdr-layout-window-commands-tests--projection
     (list
      (herdr-layout-window-commands-tests--space
       machine "space-a" "Alpha"
       (list
        (herdr-layout-window-commands-tests--tab
         machine "space-a" "tab-a" (list a b c d) root)))))))

(defun herdr-layout-window-commands-tests--two-space-projection ()
  "Return a projection with two Spaces and three Tabs."
  (let* ((machine "core-test")
         (a1 (herdr-layout-window-commands-tests--pane
              machine "space-a" "tab-a1" "a1"))
         (a2 (herdr-layout-window-commands-tests--pane
              machine "space-a" "tab-a2" "a2"))
         (b1 (herdr-layout-window-commands-tests--pane
              machine "space-b" "tab-b1" "b1")))
    (herdr-layout-window-commands-tests--projection
     (list
      (herdr-layout-window-commands-tests--space
       machine "space-a" "Alpha"
       (list
        (herdr-layout-window-commands-tests--tab
         machine "space-a" "tab-a1" (list a1))
        (herdr-layout-window-commands-tests--tab
         machine "space-a" "tab-a2" (list a2))))
      (herdr-layout-window-commands-tests--space
       machine "space-b" "Beta"
       (list
        (herdr-layout-window-commands-tests--tab
         machine "space-b" "tab-b1" (list b1))))))))

(defun herdr-layout-window-commands-tests--seven-pane-projection ()
  "Return a one-Tab projection with seven flat Terminal Panes."
  (let* ((machine "core-test")
         (panes
          (cl-loop for index from 1 to 7
                   collect
                   (herdr-layout-window-commands-tests--pane
                    machine "space-a" "tab-a"
                    (format "p%d" index))))
         (tab
          (herdr-layout-window-commands-tests--tab
           machine "space-a" "tab-a" panes)))
    (herdr-layout-window-commands-tests--projection
     (list
      (herdr-layout-window-commands-tests--space
       machine "space-a" "Alpha" (list tab))))))

(defmacro herdr-layout-window-commands-tests--with-layout
    (projection &rest body)
  "Run BODY with FRAME, LAYOUT and PROJECTION in an active Layout frame."
  (declare (indent 1) (debug t))
  `(let* ((frame (selected-frame))
          (configuration (current-window-configuration))
          (original-width (frame-width frame))
          (original-height (frame-height frame))
          (layout (herdr-layout-create 'window-commands-test))
          (projection ,projection))
     (unwind-protect
         (progn
           (herdr-layout-window-commands-uninstall)
           ;; Wide enough for both Layout-owned side windows and the
           ;; nested Pane Host column minimum widths.
           (set-frame-size frame 140 40)
           (delete-other-windows)
           (herdr-layout-activate-frame layout frame)
           (herdr-layout-sync-projection layout projection)
           (herdr-layout-sync-pane-host layout frame)
           ,@body)
       (ignore-errors (herdr-layout-deactivate-frame frame))
       (herdr-layout-window-commands-uninstall)
       (when (frame-live-p frame)
         (ignore-errors
           (set-frame-size frame original-width original-height)))
       (set-window-configuration configuration))))

(defun herdr-layout-window-commands-tests--pane-windows (frame)
  "Return FRAME's Pane Host leaf windows."
  (herdr-layout-pane-host-windows frame))

(defun herdr-layout-window-commands-tests--pane-root (frame)
  "Return FRAME's highest Pane Host subtree root."
  (let ((leaf (car (herdr-layout-window-commands-tests--pane-windows
                    frame))))
    (and leaf (herdr-layout-pane-host-subtree-root leaf))))

(defun herdr-layout-window-commands-tests--pane-window (frame pane-id)
  "Return FRAME's Pane Host leaf whose Pane id is PANE-ID, or nil."
  (cl-find-if
   (lambda (window)
     (equal pane-id
            (plist-get
             (herdr-layout-pane-host-window-pane-key window)
             :pane-id)))
   (herdr-layout-window-commands-tests--pane-windows frame)))

(defun herdr-layout-window-commands-tests--pane-keys (frame)
  "Return FRAME's Pane Host keys in structural order."
  (mapcar #'herdr-layout-pane-host-window-pane-key
          (herdr-layout-window-commands-tests--pane-windows frame)))

(defun herdr-layout-window-commands-tests--same-pane-key-set-p
    (left right)
  "Return non-nil when LEFT and RIGHT contain the same Pane keys."
  (and (= (length left) (length right))
       (null (cl-set-difference left right :test #'equal))
       (null (cl-set-difference right left :test #'equal))))

(defun herdr-layout-window-commands-tests--same-window-set-p (left right)
  "Return non-nil when LEFT and RIGHT contain the same Window objects.
`window-list' starts at the selected window, so compare membership rather
than position after an explicit Pane selection."
  (and (= (length left) (length right))
       (cl-every (lambda (window) (memq window right)) left)))

(defun herdr-layout-window-commands-tests--side-window (frame)
  "Return FRAME's Layout Side Window, or nil."
  (cl-find-if
   (lambda (window)
     (and (eq (window-parameter window 'window-side) 'right)
          (equal (buffer-name (window-buffer window))
                 herdr-layout-side-window-buffer-name)))
   (window-list frame 'no-minibuffer)))

(defun herdr-layout-window-commands-tests--cleanup-tree ()
  "Remove the Layout tree window, timer and buffer without user files."
  (let ((buffer (get-buffer herdr-layout-file-tree-buffer-name)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (timerp file-tree-follow-timer)
          (cancel-timer file-tree-follow-timer))
        (setq file-tree-follow-timer nil))
      (dolist (window (window-list (selected-frame) 'no-minibuffer))
        (when (and (eq (window-buffer window) buffer)
                   (window-parameter window 'window-side))
          (ignore-errors (delete-window window))))
      (kill-buffer buffer))))

(defun herdr-layout-window-commands-tests--activate-file
    (tree-buffer name)
  "Activate the file row NAME in TREE-BUFFER."
  (with-current-buffer tree-buffer
    (goto-char (point-min))
    (unless (search-forward name nil t)
      (error "File row %s not found" name))
    (goto-char (match-beginning 0))
    (file-tree-activate-line)))

;;;; Installation and native fallback

(ert-deftest herdr-layout-window-commands-install-is-idempotent ()
  "Interception installs and uninstalls idempotently without key bindings."
  (unwind-protect
      (progn
        (herdr-layout-window-commands-install)
        (herdr-layout-window-commands-install)
        (should (herdr-layout-window-commands-installed-p))
        (dolist (command herdr-layout-window-commands-commands)
          (should (advice-member-p
                   (alist-get
                    command
                    herdr-layout-window-commands--advice-table)
                   command)))
        ;; No Herdr key binding: the native commands stay bound.
        (should (eq 'split-window-below
                    (key-binding (kbd "C-x 2"))))
        (should (eq 'split-window-right
                    (key-binding (kbd "C-x 3"))))
        (should (eq 'delete-window
                    (key-binding (kbd "C-x 0"))))
        (should (eq 'delete-other-windows
                    (key-binding (kbd "C-x 1"))))
        (herdr-layout-window-commands-uninstall)
        (herdr-layout-window-commands-uninstall)
        (should-not (herdr-layout-window-commands-installed-p)))
    (herdr-layout-window-commands-uninstall)))

(ert-deftest herdr-layout-window-commands-native-fallback ()
  "Ordinary frames and ordinary windows still call the native commands."
  (let* ((frame (selected-frame))
         (configuration (current-window-configuration))
         (layout (herdr-layout-create 'window-commands-fallback)))
    (unwind-protect
        (progn
          (herdr-layout-window-commands-install)
          (delete-other-windows)
          ;; Inactive Layout frame: native split.
          (let ((before (length (window-list frame 'no-minibuffer))))
            (split-window-below)
            (should (= (1+ before)
                       (length (window-list frame 'no-minibuffer)))))
          ;; Active Layout frame, but the target is an ordinary window.
          (herdr-layout-activate-frame layout frame)
          (delete-other-windows)
          (let ((before (length (window-list frame 'no-minibuffer))))
            (split-window-right nil (selected-window))
            (should (= (1+ before)
                       (length (window-list frame 'no-minibuffer))))
            (let ((ordinary (selected-window)))
              (setq before (length (window-list frame 'no-minibuffer)))
              (split-window-below nil ordinary)
              (should (= (1+ before)
                         (length (window-list frame 'no-minibuffer))))
              ;; Native delete commands also fall through on an ordinary
              ;; window target.
              (let ((this-command 'delete-window))
                (delete-window (next-window ordinary)))
              (should (= before
                         (length (window-list frame 'no-minibuffer))))
              (let ((this-command 'delete-other-windows))
                (delete-other-windows))
              (should (= 1
                         (length (window-list frame 'no-minibuffer)))))))
      (ignore-errors (herdr-layout-deactivate-frame frame))
      (herdr-layout-window-commands-uninstall)
      (set-window-configuration configuration))))

;;;; Split/close dispatch seam

(ert-deftest herdr-layout-window-commands-pane-host-dispatch-seam ()
  "Pane Host split/delete intercept and call the injected seam."
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--nested-projection)
    (let* ((pane-window (car (herdr-layout-window-commands-tests--pane-windows
                              frame)))
           (pane-key (herdr-layout-pane-host-window-pane-key pane-window))
           (before (length (window-list frame 'no-minibuffer))))
      (setq herdr-layout-window-commands-tests--actions nil)
      (unwind-protect
          (progn
            (setq herdr-layout-window-commands-dispatch-function
                  (lambda (action)
                    (push action
                          herdr-layout-window-commands-tests--actions)
                    t))
            (select-window pane-window)
            (let ((this-command 'split-window-below))
              (split-window-below 5))
            (let ((this-command 'split-window-right))
              (split-window-right nil pane-window))
            (let ((this-command 'delete-window))
              (delete-window pane-window))
            (should (= before
                       (length (window-list frame 'no-minibuffer))))
            (should (window-live-p pane-window))
            (should (= 3 (length
                          herdr-layout-window-commands-tests--actions)))
            (let ((actions
                   (nreverse
                    herdr-layout-window-commands-tests--actions)))
              (should (equal '(split-down split-right delete-pane)
                             (mapcar (lambda (action)
                                       (plist-get action :action))
                                     actions)))
              (dolist (action actions)
                (should (eq frame (plist-get action :frame)))
                (should (eq layout (plist-get action :layout)))
                (should (equal pane-key
                               (plist-get action :pane-key))))
              (should (= 5 (plist-get (car actions) :size))))
            ;; A missing seam reports the unconnected state and leaves the
            ;; native window tree untouched.
            (setq herdr-layout-window-commands-dispatch-function nil)
            (let ((this-command 'delete-window))
              (should-error (delete-window pane-window) :type 'user-error))
            (should (window-live-p pane-window)))
        (setq herdr-layout-window-commands-dispatch-function nil)))))

;;;; C-x 1 subtree preservation

(ert-deftest herdr-layout-window-commands-delete-other-preserves-pane-subtree ()
  "C-x 1 keeps the complete nested Pane Host subtree and hides Views."
  :tags '(file-tree)
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--nested-projection)
    (let* ((tree-root nil)
           (root
            (herdr-layout-window-commands-tests--pane-root frame))
           (before-panes
            (mapcar #'herdr-layout-pane-host-window-pane-key
                    (herdr-layout-window-commands-tests--pane-windows
                     frame)))
           (selected-pane
            (car (herdr-layout-window-commands-tests--pane-windows
                  frame)))
           (user-buffer (generate-new-buffer " *window-command-file*"))
           (user-window (split-window root nil 'right))
           (projection-before
            (copy-tree
             (herdr-layout-ui-pane-projection
              (herdr-layout--state layout)) t))
           (terminal-buffers nil))
    (unwind-protect
        (progn
          (set-window-buffer user-window user-buffer)
          (set-window-dedicated-p user-window nil)
          ;; Layout-owned Side Window and File Tree are the View windows that
          ;; C-x 1 removes and records.
          (herdr-layout-side-window-refresh layout frame)
          (let ((root-directory
                 (make-temp-file "herdr-cx1-tree-" t)))
            (unwind-protect
                (progn
                  (write-region "" nil
                                (expand-file-name "note.txt" root-directory))
                  (herdr-test--require-file-tree)
                  (setq tree-root root-directory)
                  (setq file-tree-side 'left)
                  (herdr-layout-file-tree-open layout frame root-directory)
                  (should
                   (herdr-layout-file-tree-visible-p frame))
                  (should
                   (herdr-layout-window-commands-tests--side-window frame))
                  (dolist (pane-window
                           (herdr-layout-window-commands-tests--pane-windows
                            frame))
                    (push (window-buffer pane-window)
                          terminal-buffers))
                  ;; Explicit Pane Host target: the command preserves the
                  ;; whole subtree and deletes everything outside it.
                  (select-window selected-pane)
                  (let ((this-command 'delete-other-windows))
                    (delete-other-windows))
                  (should (= 3
                             (length
                              (herdr-layout-window-commands-tests--pane-windows
                               frame))))
                  (should
                   (equal before-panes
                          (mapcar
                           #'herdr-layout-pane-host-window-pane-key
                           (herdr-layout-window-commands-tests--pane-windows
                            frame))))
                  (should (= 3 (length (window-list frame 'no-minibuffer))))
                  (should-not (window-live-p user-window))
                  (should (buffer-live-p user-buffer))
                  (should-not
                   (herdr-layout-window-commands-tests--side-window frame))
                  (should-not
                   (herdr-layout-file-tree-visible-p frame))
                  (dolist (buffer terminal-buffers)
                    (should (buffer-live-p buffer)))
                  (should
                   (equal projection-before
                          (herdr-layout-ui-pane-projection
                           (herdr-layout--state layout))))
                  ;; View state records the explicit removal.
                  (should-not
                   (plist-get
                    (herdr-layout-ui-tree
                     (herdr-layout--state layout))
                    :visible))
                  (should
                   (plist-get
                    (herdr-layout-frame-view-side-window
                     (herdr-layout-frame-view layout frame))
                    :manual-hidden))
                  ;; Passive reconcile does not immediately restore them.
                  (herdr-layout-side-window-refresh layout frame)
                  (should-not
                   (herdr-layout-window-commands-tests--side-window frame))
                  (herdr-layout-render-tree layout)
                  (should-not
                   (herdr-layout-file-tree-visible-p frame))
                  (herdr-layout-sync-pane-host layout frame)
                  (should (= 3
                             (length
                              (herdr-layout-window-commands-tests--pane-windows
                               frame)))))
              (when (and tree-root (file-directory-p tree-root))
                (ignore-errors (delete-directory tree-root t))))))
      (when (window-live-p user-window)
        (delete-window user-window))
      (when (buffer-live-p user-buffer)
        (kill-buffer user-buffer))
      (herdr-layout-window-commands-tests--cleanup-tree)))))

;;;; Deep three-level Window tree

(ert-deftest herdr-layout-window-commands-deep-pane-root-is-shared ()
  "A, B and C resolve to the same highest Pane Host subtree root."
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--deep-nested-projection)
    (let* ((windows
            (herdr-layout-window-commands-tests--pane-windows frame))
           (root
            (herdr-layout-window-commands-tests--pane-root frame))
           (deep
            (herdr-layout-window-commands-tests--pane-window frame "a1")))
      (should (= 3 (length windows)))
      (should root)
      (should-not (herdr-layout-pane-host-window-p root))
      ;; The shared root is above the nested Column, not the Column itself.
      (should (eq root (window-parent (window-parent deep))))
      (dolist (window windows)
        (should (eq root
                    (herdr-layout-pane-host-subtree-root window)))))))

(ert-deftest herdr-layout-window-commands-deep-pane-selection-survives-sync ()
  "Selecting A, B, then C survives passive sync without content drift."
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--deep-nested-projection)
    (dolist (pane-id '("a1" "a2" "a3"))
      (let ((window
             (herdr-layout-window-commands-tests--pane-window
              frame pane-id)))
        (should window)
        (let ((buffer (window-buffer window))
              (pane-key
               (herdr-layout-pane-host-window-pane-key window)))
          (select-window window)
          (herdr-layout-sync-pane-host layout frame)
          ;; Passive sync keeps the selected Window and its buffer.
          (should (eq window (frame-selected-window frame)))
          (should (eq window (selected-window)))
          (should (eq buffer (window-buffer window)))
          (should (equal pane-key
                         (herdr-layout-pane-host-window-pane-key window)))
          ;; Selecting B must not expose A's Pane or move focus to A.
          (should
           (equal pane-id
                  (plist-get
                   (herdr-layout-pane-host-window-pane-key
                    (frame-selected-window frame))
                   :pane-id))))))))

(ert-deftest herdr-layout-window-commands-deep-pane-repeated-sync-is-stable ()
  "Repeated passive sync preserves Window identity and Pane keys."
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--deep-nested-projection)
    (let ((windows
           (herdr-layout-window-commands-tests--pane-windows frame))
          (keys (herdr-layout-window-commands-tests--pane-keys frame))
          (root (herdr-layout-window-commands-tests--pane-root frame))
          (selected (selected-window)))
      (dotimes (_ 3)
        (herdr-layout-sync-pane-host layout frame))
      (should (= (length windows)
                 (length
                  (herdr-layout-window-commands-tests--pane-windows
                   frame))))
      (should (herdr-layout-window-commands-tests--same-window-set-p
               windows
               (herdr-layout-window-commands-tests--pane-windows frame)))
      (should
       (herdr-layout-window-commands-tests--same-pane-key-set-p
        keys
        (herdr-layout-window-commands-tests--pane-keys frame)))
      (should (eq root
                  (herdr-layout-window-commands-tests--pane-root frame)))
      (should (eq selected (selected-window))))))

(ert-deftest herdr-layout-window-commands-delete-other-keeps-deep-pane-root ()
  "C-x 1 from a deep leaf keeps the complete Pane Host root subtree."
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--deep-nested-projection)
    (let* ((deep
            (herdr-layout-window-commands-tests--pane-window frame "a2"))
           (windows
            (herdr-layout-window-commands-tests--pane-windows frame))
           (keys (herdr-layout-window-commands-tests--pane-keys frame))
           (root (herdr-layout-window-commands-tests--pane-root frame))
           (user-buffer (generate-new-buffer " *deep-cx1-file*"))
           (user-window (split-window root nil 'right)))
      (unwind-protect
          (progn
            (set-window-buffer user-window user-buffer)
            (select-window deep)
            (let ((this-command 'delete-other-windows))
              (delete-other-windows))
            (should (= 3
                       (length
                        (herdr-layout-window-commands-tests--pane-windows
                         frame))))
            (should (herdr-layout-window-commands-tests--same-window-set-p
                     windows
                     (herdr-layout-window-commands-tests--pane-windows
                      frame)))
            (should
             (herdr-layout-window-commands-tests--same-pane-key-set-p
              keys
              (herdr-layout-window-commands-tests--pane-keys frame)))
            (should (eq deep (selected-window)))
            (should (eq deep (frame-selected-window frame)))
            (should (buffer-live-p user-buffer))
            (should-not (window-live-p user-window)))
        (when (window-live-p user-window)
          (delete-window user-window))
        (when (buffer-live-p user-buffer)
          (kill-buffer user-buffer))))))

(ert-deftest herdr-layout-window-commands-side-window-with-deep-pane-root ()
  "Side Window + deep Pane selection does not rebuild the Pane Host tree."
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--deep-nested-projection)
    (herdr-layout-side-window-refresh layout frame)
    (let* ((side
            (herdr-layout-window-commands-tests--side-window frame))
           (windows
            (herdr-layout-window-commands-tests--pane-windows frame))
           (keys (herdr-layout-window-commands-tests--pane-keys frame))
           (root (herdr-layout-window-commands-tests--pane-root frame))
           (deep
            (herdr-layout-window-commands-tests--pane-window frame "a2")))
      (should side)
      (should root)
      (should (eq root
                  (herdr-layout-pane-host-subtree-root (car windows))))
      (select-window deep)
      (herdr-layout-sync-pane-host layout frame)
      (should (window-live-p side))
      (should (eq side
                  (herdr-layout-window-commands-tests--side-window frame)))
      (should (= (length windows)
                 (length
                  (herdr-layout-window-commands-tests--pane-windows
                   frame))))
      (should (herdr-layout-window-commands-tests--same-window-set-p
               windows
               (herdr-layout-window-commands-tests--pane-windows frame)))
      (should
       (herdr-layout-window-commands-tests--same-pane-key-set-p
        keys
        (herdr-layout-window-commands-tests--pane-keys frame)))
      (should (eq deep (selected-window))))))

;;;; Internal Pane Host Row first-leaf anchor

(ert-deftest herdr-layout-window-commands-structural-anchor-uses-first-leaf ()
  "A structural reconcile of the internal Pane Host Row anchors on A.
The real layout is File Tree | Editor | Row(Column(A,B),C) | Side Window.
C is Layout's remembered Pane focus while the ordinary Editor owns Emacs
focus; the reconcile must start from A instead of stealing the Editor
Window or the selected Pane leaf, and horizontal widths must survive."
  :tags '(file-tree)
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--deep-nested-projection)
    (herdr-layout-side-window-refresh layout frame)
    (let* ((root-directory (make-temp-file "herdr-first-leaf-" t))
           (tree-buffer nil))
      (unwind-protect
          (progn
            (write-region "" nil
                          (expand-file-name "note.txt" root-directory))
            (herdr-test--require-file-tree)
            (setq file-tree-side 'left)
            (herdr-layout-file-tree-open layout frame root-directory)
            (setq tree-buffer
                  (get-buffer herdr-layout-file-tree-buffer-name))
            (herdr-layout-window-commands-tests--activate-file
             tree-buffer "note.txt")
            (let* ((root
                    (herdr-layout-window-commands-tests--pane-root frame))
                   (a (herdr-layout-window-commands-tests--pane-window
                       frame "a1"))
                   (b (herdr-layout-window-commands-tests--pane-window
                       frame "a2"))
                   (c (herdr-layout-window-commands-tests--pane-window
                       frame "a3"))
                   (c-pane-key
                    (herdr-layout-pane-host-window-pane-key c))
                   (editor (selected-window))
                   (editor-buffer (window-buffer editor))
                   (side
                    (herdr-layout-window-commands-tests--side-window frame))
                   (tree-window
                    (get-buffer-window tree-buffer frame))
                   (focused
                    (lambda ()
                      (herdr-layout-frame-view-focused-pane
                       (herdr-layout-frame-view layout frame)))))
              ;; The layout is exactly File Tree | Editor | Pane Host |
              ;; Side Window, and the Pane Host root is an internal Row.
              (should (window-valid-p root))
              (should-not (window-live-p root))
              (should (= 3
                         (length
                          (herdr-layout-window-commands-tests--pane-windows
                           frame))))
              (should (eq a (herdr-layout-window-commands-tests--pane-window
                             frame "a1")))
              (should tree-window)
              (should (eq 'left (window-parameter tree-window 'window-side)))
              (should side)
              (should (eq 'right (window-parameter side 'window-side)))
              (should-not (herdr-layout-pane-host-window-p editor))
              (should (= (nth 2 (window-edges editor))
                         (nth 0 (window-edges root))))
              ;; File Tree, Editor, A, B, C and Side Window can all be
              ;; selected in sequence without a rebuild.
              (dolist (pane (list a b c))
                (should
                 (herdr-layout-pane-host-focus-pane
                  frame
                  (herdr-layout-pane-host-window-pane-key pane)))
                (herdr-layout-sync-pane-host layout frame)
                (should (eq pane (frame-selected-window frame)))
                (should
                 (equal (herdr-layout-pane-host-window-pane-key pane)
                        (funcall focused)))
                (should (= 3
                           (length
                            (herdr-layout-window-commands-tests--pane-windows
                             frame)))))
              (dolist (window (list tree-window editor side))
                (select-window window)
                (herdr-layout-sync-pane-host layout frame)
                (should (eq window (frame-selected-window frame))))
              ;; Selecting C again records Layout's remembered Pane focus;
              ;; opening the Editor moves only Emacs focus.
              (should
               (herdr-layout-pane-host-focus-pane
                frame (herdr-layout-pane-host-window-pane-key c)))
              (herdr-layout-sync-pane-host layout frame)
              (should
               (equal (herdr-layout-pane-host-window-pane-key c)
                      (funcall focused)))
              (select-window editor)
              (should
               (equal (herdr-layout-pane-host-window-pane-key c)
                      (funcall focused)))
              (let ((pane-windows
                     (herdr-layout-window-commands-tests--pane-windows frame))
                    (pane-keys
                     (herdr-layout-window-commands-tests--pane-keys frame))
                    (pane-buffers
                     (mapcar #'window-buffer
                             (herdr-layout-window-commands-tests--pane-windows
                              frame)))
                    (editor-width (window-total-width editor))
                    (column-width
                     (window-total-width (window-parent a)))
                    (c-width (window-total-width c))
                    (side-width (window-total-width side))
                    (tree-width (window-total-width tree-window)))
                ;; A repeated passive refresh does not rebuild or move.
                (dotimes (_ 2)
                  (herdr-layout-sync-pane-host layout frame))
                (should (eq editor (frame-selected-window frame)))
                (should
                 (herdr-layout-window-commands-tests--same-window-set-p
                  pane-windows
                  (herdr-layout-window-commands-tests--pane-windows frame)))
                (should
                 (herdr-layout-window-commands-tests--same-pane-key-set-p
                  pane-keys
                  (herdr-layout-window-commands-tests--pane-keys frame)))
                (should
                 (equal
                  pane-buffers
                  (mapcar
                   #'window-buffer
                   (herdr-layout-window-commands-tests--pane-windows frame))))
                (should (= editor-width (window-total-width editor)))
                (should (= column-width
                           (window-total-width (window-parent a))))
                (should (= c-width (window-total-width c)))
                (should (= side-width (window-total-width side)))
                (should (= tree-width (window-total-width tree-window)))
                ;; The projected tree gains D below C.  Only C's height
                ;; changes, so every horizontal width above must survive.
                (let ((next
                       (herdr-layout-window-commands-tests--four-pane-projection)))
                  ;; Bump the projection seq so Layout accepts the update.
                  (plist-put (plist-get next :routing) :seq 11)
                  (herdr-layout-sync-projection layout next))
                (let ((result
                       (herdr-layout-sync-pane-host layout frame)))
                  ;; The ordinary Editor Window and buffer survive; the
                  ;; reconcile did not turn it into Pane A.
                  (should (window-live-p editor))
                  (should (eq editor (frame-selected-window frame)))
                  (should (equal "note.txt"
                                 (buffer-name (window-buffer editor))))
                  (should (eq editor-buffer (window-buffer editor)))
                  ;; The reconcile anchored on A, the first leaf of the
                  ;; internal Row root, not on C or the Editor.
                  (should (memq a (plist-get result :windows)))
                  (should (eq a
                              (herdr-layout-pane-host--first-leaf
                               (plist-get result :root))))
                  (should (= 4
                             (length
                              (herdr-layout-window-commands-tests--pane-windows
                               frame))))
                  (should
                   (equal
                    (list "a1" "a2" "a3" "a4")
                    (mapcar
                     (lambda (window)
                       (plist-get
                        (herdr-layout-pane-host-window-pane-key window)
                        :pane-id))
                     (herdr-layout-window-commands-tests--pane-windows
                      frame))))
                  ;; Layout still remembers C as the selected Pane.
                  (should (equal c-pane-key (funcall focused)))
                  ;; Editor, Column, right Terminal and Side Window keep
                  ;; their widths; the File Tree and Side Window survive.
                  (should (= editor-width (window-total-width editor)))
                  (should (= column-width
                             (window-total-width (window-parent a))))
                  (should
                   (= c-width
                      (window-total-width
                       (herdr-layout-window-commands-tests--pane-window
                        frame "a3"))))
                  (should (= side-width (window-total-width side)))
                  (should (= tree-width (window-total-width tree-window)))
                  (should (eq tree-window
                              (get-buffer-window tree-buffer frame)))
                  (should (eq side
                              (herdr-layout-window-commands-tests--side-window
                               frame)))
                  (should (eq editor (frame-selected-window frame)))))))
        (dolist (buffer (buffer-list))
          (when (and (buffer-file-name buffer)
                     (string-prefix-p
                      (file-name-as-directory
                       (expand-file-name root-directory))
                      (expand-file-name (buffer-file-name buffer))))
            (ignore-errors (kill-buffer buffer))))
        (herdr-layout-window-commands-tests--cleanup-tree)
        (when (file-directory-p root-directory)
          (ignore-errors (delete-directory root-directory t)))))))

(ert-deftest herdr-layout-window-commands-structural-anchor-keeps-selected-c ()
  "A structural reconcile while C is selected still anchors on A.
The projected tree gains D below C.  Selecting C before the reconcile must
not turn C into the anchor: the existing Pane Host root's first leaf A is
reused, the Editor keeps its buffer and horizontal widths, C stays the
selected Window and Layout's remembered Pane, and B is not remapped to A."
  :tags '(file-tree)
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--deep-nested-projection)
    (herdr-layout-side-window-refresh layout frame)
    (let* ((root-directory (make-temp-file "herdr-first-leaf-c-" t))
           (tree-buffer nil))
      (unwind-protect
          (progn
            (write-region "" nil
                          (expand-file-name "note.txt" root-directory))
            (herdr-test--require-file-tree)
            (setq file-tree-side 'left)
            (herdr-layout-file-tree-open layout frame root-directory)
            (setq tree-buffer
                  (get-buffer herdr-layout-file-tree-buffer-name))
            (herdr-layout-window-commands-tests--activate-file
             tree-buffer "note.txt")
            (let* ((root
                    (herdr-layout-window-commands-tests--pane-root frame))
                   (a (herdr-layout-window-commands-tests--pane-window
                       frame "a1"))
                   (b (herdr-layout-window-commands-tests--pane-window
                       frame "a2"))
                   (c (herdr-layout-window-commands-tests--pane-window
                       frame "a3"))
                   (c-pane-key
                    (herdr-layout-pane-host-window-pane-key c))
                   (editor (selected-window))
                   (editor-buffer (window-buffer editor))
                   (side
                    (herdr-layout-window-commands-tests--side-window frame))
                   (tree-window
                    (get-buffer-window tree-buffer frame))
                   (focused
                    (lambda ()
                      (herdr-layout-frame-view-focused-pane
                       (herdr-layout-frame-view layout frame)))))
              (should (window-valid-p root))
              (should-not (window-live-p root))
              (should (eq 'left (window-parameter tree-window 'window-side)))
              (should (eq 'right (window-parameter side 'window-side)))
              (should-not (herdr-layout-pane-host-window-p editor))
              ;; C, not the Editor or the File Tree, owns the selection
              ;; immediately before the structural change.
              (should
               (herdr-layout-pane-host-focus-pane frame c-pane-key))
              (herdr-layout-sync-pane-host layout frame)
              (should (eq c (frame-selected-window frame)))
              (should (equal c-pane-key (funcall focused)))
              (let ((a-buffer (window-buffer a))
                    (b-buffer (window-buffer b))
                    (editor-width (window-total-width editor))
                    (column-width
                     (window-total-width (window-parent a)))
                    (c-width (window-total-width c))
                    (side-width (window-total-width side))
                    (tree-width (window-total-width tree-window)))
                ;; The projected tree gains D below C while C is selected.
                (let ((next
                       (herdr-layout-window-commands-tests--four-pane-projection)))
                  (plist-put (plist-get next :routing) :seq 11)
                  (herdr-layout-sync-projection layout next))
                (should (eq c (frame-selected-window frame)))
                (let* ((result
                        (herdr-layout-sync-pane-host layout frame))
                       (new-root (plist-get result :root))
                       (new-a (herdr-layout-window-commands-tests--pane-window
                               frame "a1"))
                       (new-b (herdr-layout-window-commands-tests--pane-window
                               frame "a2"))
                       (new-c (herdr-layout-window-commands-tests--pane-window
                               frame "a3"))
                       (new-d (herdr-layout-window-commands-tests--pane-window
                               frame "a4")))
                  ;; The anchor is the reused first leaf A, not selected C.
                  (should (memq a (plist-get result :windows)))
                  (should (eq a new-a))
                  (should (eq a-buffer (window-buffer a)))
                  (should (eq a
                              (herdr-layout-pane-host--first-leaf
                               new-root)))
                  ;; The ordinary Editor Window and buffer survive; C, not
                  ;; the Editor, owns focus after the reconcile.
                  (should (window-live-p editor))
                  (should-not (eq editor (frame-selected-window frame)))
                  (should (eq editor-buffer (window-buffer editor)))
                  (should (equal "note.txt"
                                 (buffer-name (window-buffer editor))))
                  ;; One internal Pane Host root owns all four leaves.
                  (should (= 4
                             (length
                              (herdr-layout-window-commands-tests--pane-windows
                               frame))))
                  (should (window-valid-p new-root))
                  (should-not (window-live-p new-root))
                  (should (= 2
                             (length
                              (herdr-layout-pane-host--window-children
                               new-root))))
                  (should (eq new-root
                              (herdr-layout-window-commands-tests--pane-root
                               frame)))
                  (dolist (leaf
                           (herdr-layout-window-commands-tests--pane-windows
                            frame))
                    (should (eq new-root
                                (herdr-layout-pane-host-subtree-root
                                 leaf))))
                  ;; C remains the selected Window and Layout's Pane focus.
                  (should new-c)
                  (should (eq new-c (frame-selected-window frame)))
                  (should (equal c-pane-key (funcall focused)))
                  ;; Editor, Column, C and Side Window keep their widths.
                  (should (= editor-width (window-total-width editor)))
                  (should (= column-width
                             (window-total-width (window-parent new-a))))
                  (should (= c-width (window-total-width new-c)))
                  (should (= side-width (window-total-width side)))
                  (should (= tree-width (window-total-width tree-window)))
                  (should (eq tree-window
                              (get-buffer-window tree-buffer frame)))
                  (should (eq side
                              (herdr-layout-window-commands-tests--side-window
                               frame)))
                  ;; B keeps B's Pane key and buffer instead of becoming A.
                  (should new-b)
                  (should (equal "a2"
                                 (plist-get
                                  (herdr-layout-pane-host-window-pane-key
                                   new-b)
                                  :pane-id)))
                  (should (eq b-buffer (window-buffer new-b)))
                  (should (equal "a4"
                                 (plist-get
                                  (herdr-layout-pane-host-window-pane-key
                                   new-d)
                                  :pane-id)))
                  ;; One more passive sync changes no Window, Pane key or
                  ;; buffer and does not perform a second rebuild.
                  (let ((windows
                         (herdr-layout-window-commands-tests--pane-windows
                          frame))
                        (pane-keys
                         (herdr-layout-window-commands-tests--pane-keys frame))
                        (pane-buffers
                         (mapcar
                          #'window-buffer
                          (herdr-layout-window-commands-tests--pane-windows
                           frame))))
                    (herdr-layout-sync-pane-host layout frame)
                    (should (eq new-c (frame-selected-window frame)))
                    (should (equal c-pane-key (funcall focused)))
                    (should
                     (herdr-layout-window-commands-tests--same-window-set-p
                      windows
                      (herdr-layout-window-commands-tests--pane-windows
                       frame)))
                    (should
                     (herdr-layout-window-commands-tests--same-pane-key-set-p
                      pane-keys
                      (herdr-layout-window-commands-tests--pane-keys frame)))
                    (should
                     (equal
                      pane-buffers
                      (mapcar
                       #'window-buffer
                       (herdr-layout-window-commands-tests--pane-windows
                        frame))))
                    (should (eq new-root
                                (herdr-layout-window-commands-tests--pane-root
                                 frame))))))))
        (dolist (buffer (buffer-list))
          (when (and (buffer-file-name buffer)
                     (string-prefix-p
                      (file-name-as-directory
                       (expand-file-name root-directory))
                      (expand-file-name (buffer-file-name buffer))))
            (ignore-errors (kill-buffer buffer))))
        (herdr-layout-window-commands-tests--cleanup-tree)
        (when (file-directory-p root-directory)
          (ignore-errors (delete-directory root-directory t)))))))

(ert-deftest herdr-layout-window-commands-nested-split-keeps-selected-c-and-width ()
  "A nested Row rebuild must not flatten C and D into the outer Pane Row.
The complete File Tree | Editor | Pane Host | Side Window layout is exercised
through the redisplay selection hook.  C, B and the Editor each keep focus,
Pane keys, buffers, Window identity and live widths across passive renders.
Changing C from a leaf to a nested Row keeps the surrounding columns fixed
and does not make B display A."
  :tags '(file-tree)
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--deep-nested-projection)
    (herdr-layout-side-window-refresh layout frame)
    (let* ((root-directory (make-temp-file "herdr-nested-row-focus-" t))
           (tree-buffer nil))
      (unwind-protect
          (progn
            (write-region "" nil
                          (expand-file-name "note.txt" root-directory))
            (herdr-test--require-file-tree)
            (setq file-tree-side 'left)
            (herdr-layout-file-tree-open layout frame root-directory)
            (setq tree-buffer
                  (get-buffer herdr-layout-file-tree-buffer-name))
            (herdr-layout-window-commands-tests--activate-file
             tree-buffer "note.txt")
            (let* ((root
                    (herdr-layout-window-commands-tests--pane-root frame))
                   (a (herdr-layout-window-commands-tests--pane-window
                       frame "a1"))
                   (b (herdr-layout-window-commands-tests--pane-window
                       frame "a2"))
                   (c (herdr-layout-window-commands-tests--pane-window
                       frame "a3"))
                   (c-key
                    (herdr-layout-pane-host-window-pane-key c))
                   (editor (selected-window))
                   (editor-buffer (window-buffer editor))
                   (tree-window
                    (get-buffer-window tree-buffer frame))
                   (side
                    (herdr-layout-window-commands-tests--side-window frame))
                   (shape
                    (herdr-layout-pane-host--window-shape root))
                   (editor-width (window-total-width editor))
                   (column-width
                    (window-total-width (window-parent a)))
                   (right-width (window-total-width c))
                   (tree-width (window-total-width tree-window))
                   (side-width (window-total-width side))
                   (pane-state
                    (mapcar
                     (lambda (pane-id)
                       (let ((window
                              (herdr-layout-window-commands-tests--pane-window
                               frame pane-id)))
                         (list pane-id
                               window
                               (herdr-layout-pane-host-window-pane-key
                                window)
                               (window-buffer window)
                               (window-total-width window)
                               (window-total-height window))))
                     '("a1" "a2" "a3"))))
              (cl-labels
                  ((assert-stable (expected-root expected-shape
                                   expected-pane-state selected)
                     (should (eq expected-root
                                 (herdr-layout-window-commands-tests--pane-root
                                  frame)))
                     (should
                      (equal expected-shape
                             (herdr-layout-pane-host--window-shape
                              expected-root)))
                     (should
                      (equal
                       selected (frame-selected-window frame)))
                     (should (window-live-p editor))
                     (should (eq editor-buffer
                                 (window-buffer editor)))
                     (should (= editor-width
                                (window-total-width editor)))
                     (should (= tree-width
                                (window-total-width tree-window)))
                     (should (= side-width
                                (window-total-width side)))
                     (should
                      (equal
                       expected-pane-state
                       (mapcar
                        (lambda (pane-id)
                          (let ((window
                                 (herdr-layout-window-commands-tests--pane-window
                                  frame pane-id)))
                            (list
                             pane-id
                             window
                             (herdr-layout-pane-host-window-pane-key
                              window)
                             (window-buffer window)
                             (window-total-width window)
                             (window-total-height window))))
                        (mapcar #'car expected-pane-state))))))
                ;; C owns the selection before every passive render.
                (should
                 (herdr-layout-pane-host-focus-pane frame c-key))
                (run-hook-with-args
                 'window-selection-change-functions frame)
                (assert-stable root shape pane-state c)
                (dotimes (_ 3)
                  (herdr-layout-sync-pane-host layout frame)
                  (assert-stable root shape pane-state c))
                ;; B must remain B instead of displaying A.
                (let ((b-key
                       (herdr-layout-pane-host-window-pane-key b)))
                  (should
                   (herdr-layout-pane-host-focus-pane frame b-key))
                  (run-hook-with-args
                   'window-selection-change-functions frame)
                  (herdr-layout-sync-pane-host layout frame)
                  (assert-stable root shape pane-state b)
                  (should
                   (equal "a2"
                          (plist-get
                           (herdr-layout-pane-host-window-pane-key b)
                           :pane-id)))
                  (should-not
                   (equal (herdr-layout-pane-host-window-pane-key b)
                          (herdr-layout-pane-host-window-pane-key a))))
                ;; Ordinary Editor focus preserves the remembered B Pane.
                (select-window editor)
                (run-hook-with-args
                 'window-selection-change-functions frame)
                (herdr-layout-sync-pane-host layout frame)
                (should (eq editor (frame-selected-window frame)))
                (should
                 (equal
                  (herdr-layout-pane-host-window-pane-key b)
                  (herdr-layout-frame-view-focused-pane
                   (herdr-layout-frame-view layout frame))))
                (assert-stable root shape pane-state editor)
                ;; Repeated clicks on C do not arm a delayed second rebuild.
                (dotimes (_ 3)
                  (should
                   (herdr-layout-pane-host-focus-pane frame c-key))
                  (run-hook-with-args
                   'window-selection-change-functions frame)
                  (dotimes (_ 2)
                    (herdr-layout-sync-pane-host layout frame)
                    (assert-stable root shape pane-state c)))
                ;; C becomes Row(C,D).  The inner Row must remain a child of
                ;; the Pane Host root instead of flattening into its Row.
                (let ((next
                       (herdr-layout-window-commands-tests--four-pane-row-projection)))
                  (plist-put (plist-get next :routing) :seq 11)
                  (herdr-layout-sync-projection layout next))
                (let* ((result
                        (herdr-layout-sync-pane-host layout frame))
                       (new-root (plist-get result :root))
                       (new-a
                        (herdr-layout-window-commands-tests--pane-window
                         frame "a1"))
                       (new-b
                        (herdr-layout-window-commands-tests--pane-window
                         frame "a2"))
                       (new-c
                        (herdr-layout-window-commands-tests--pane-window
                         frame "a3"))
                       (new-d
                        (herdr-layout-window-commands-tests--pane-window
                         frame "a4"))
                       (right-row (window-parent new-c))
                       (new-shape
                        (herdr-layout-pane-host--window-shape new-root))
                       (new-pane-state
                        (mapcar
                         (lambda (pane-id)
                           (let ((window
                                  (herdr-layout-window-commands-tests--pane-window
                                   frame pane-id)))
                             (list pane-id
                                   window
                                   (herdr-layout-pane-host-window-pane-key
                                    window)
                                   (window-buffer window)
                                   (window-total-width window)
                                   (window-total-height window))))
                         '("a1" "a2" "a3" "a4"))))
                  (should (= 2
                             (length
                              (herdr-layout-pane-host--window-children
                               new-root))))
                  (should (window-valid-p right-row))
                  (should-not (window-live-p right-row))
                  (should-not (eq right-row new-root))
                  (should
                   (window-combined-p (window-child right-row) t))
                  (should (eq right-row (window-parent new-c)))
                  (should (eq right-row (window-parent new-d)))
                  (should
                   (equal
                    (list "a1" "a2" "a3" "a4")
                    (mapcar
                     (lambda (window)
                       (plist-get
                        (herdr-layout-pane-host-window-pane-key window)
                        :pane-id))
                     (list new-a new-b new-c new-d))))
                  ;; Focus and all outer horizontal geometry survive.
                  (should (eq new-c (frame-selected-window frame)))
                  (should
                   (equal c-key
                          (herdr-layout-frame-view-focused-pane
                           (herdr-layout-frame-view layout frame))))
                  (should (= editor-width
                             (window-total-width editor)))
                  (should (= column-width
                             (window-total-width
                              (window-parent new-a))))
                  (should (= right-width
                             (window-total-width right-row)))
                  (should (= tree-width
                             (window-total-width tree-window)))
                  (should (= side-width
                             (window-total-width side)))
                  (should (eq tree-window
                              (get-buffer-window tree-buffer frame)))
                  (should (eq side
                              (herdr-layout-window-commands-tests--side-window
                               frame)))
                  ;; B is still B's Window and buffer after the nested split.
                  (should
                   (equal "a2"
                          (plist-get
                           (herdr-layout-pane-host-window-pane-key new-b)
                           :pane-id)))
                  (should
                   (eq (window-buffer b) (window-buffer new-b)))
                  ;; Repeated passive reconciles are exact no-ops.
                  (dotimes (_ 3)
                    (herdr-layout-sync-pane-host layout frame)
                    (assert-stable
                     new-root new-shape new-pane-state new-c))
                  ;; Selecting B after the nested split stays on B.
                  (let ((b-key
                         (herdr-layout-pane-host-window-pane-key new-b)))
                    (should
                     (herdr-layout-pane-host-focus-pane frame b-key))
                    (run-hook-with-args
                     'window-selection-change-functions frame)
                    (dotimes (_ 2)
                      (herdr-layout-sync-pane-host layout frame)
                      (assert-stable
                       new-root new-shape new-pane-state new-b)))))))
        (dolist (buffer (buffer-list))
          (when (and (buffer-file-name buffer)
                     (string-prefix-p
                      (file-name-as-directory
                       (expand-file-name root-directory))
                      (expand-file-name (buffer-file-name buffer))))
            (ignore-errors (kill-buffer buffer))))
        (herdr-layout-window-commands-tests--cleanup-tree)
        (when (file-directory-p root-directory)
          (ignore-errors (delete-directory root-directory t)))))))

(ert-deftest herdr-layout-window-commands-full-layout-cx1-and-editor ()
  "C-x 1 from C keeps the same Pane Host root in the real layout.
After the subtree-preserving delete, the editor helper inserts an ordinary
editor left of the same internal Row root without splitting a Pane."
  :tags '(file-tree)
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--deep-nested-projection)
    (herdr-layout-side-window-refresh layout frame)
    (let* ((root-directory (make-temp-file "herdr-cx1-full-" t))
           (tree-buffer nil))
      (unwind-protect
          (progn
            (write-region "" nil
                          (expand-file-name "note.txt" root-directory))
            (herdr-test--require-file-tree)
            (setq file-tree-side 'left)
            (herdr-layout-file-tree-open layout frame root-directory)
            (setq tree-buffer
                  (get-buffer herdr-layout-file-tree-buffer-name))
            (herdr-layout-window-commands-tests--activate-file
             tree-buffer "note.txt")
            (let* ((root
                    (herdr-layout-window-commands-tests--pane-root frame))
                   (c (herdr-layout-window-commands-tests--pane-window
                       frame "a3"))
                   (editor (selected-window))
                   (editor-buffer (window-buffer editor))
                   (side
                    (herdr-layout-window-commands-tests--side-window frame))
                   (tree-window
                    (get-buffer-window tree-buffer frame))
                   (pane-windows
                    (herdr-layout-window-commands-tests--pane-windows frame))
                   (pane-keys
                    (herdr-layout-window-commands-tests--pane-keys frame)))
              (should (window-valid-p root))
              (should-not (window-live-p root))
              (should (herdr-layout-pane-host-focus-pane
                       frame (herdr-layout-pane-host-window-pane-key c)))
              (let ((this-command 'delete-other-windows))
                (delete-other-windows))
              ;; The complete internal Row subtree is preserved.
              (should (= 3
                         (length
                          (herdr-layout-window-commands-tests--pane-windows
                           frame))))
              (should
               (herdr-layout-window-commands-tests--same-window-set-p
                pane-windows
                (herdr-layout-window-commands-tests--pane-windows frame)))
              (should
               (herdr-layout-window-commands-tests--same-pane-key-set-p
                pane-keys
                (herdr-layout-window-commands-tests--pane-keys frame)))
              (should (eq root
                          (herdr-layout-window-commands-tests--pane-root
                           frame)))
              (should (eq c (selected-window)))
              ;; Only View windows were removed; buffers survive.
              (should-not (window-live-p editor))
              (should-not (window-live-p side))
              (should-not (window-live-p tree-window))
              (should (buffer-live-p editor-buffer))
              (should (buffer-live-p (window-buffer c)))
              ;; Adding the editor uses the same internal Row root.
              (let ((new-editor
                     (herdr-layout-window-commands-editor-window frame)))
                (should (window-live-p new-editor))
                (should-not (herdr-layout-pane-host-window-p new-editor))
                (should (= (nth 2 (window-edges new-editor))
                           (nth 0 (window-edges root))))
                (should (eq root
                            (herdr-layout-window-commands-tests--pane-root
                             frame)))
                (should
                 (herdr-layout-window-commands-tests--same-window-set-p
                  pane-windows
                  (herdr-layout-window-commands-tests--pane-windows frame)))
                (should
                 (herdr-layout-window-commands-tests--same-pane-key-set-p
                  pane-keys
                  (herdr-layout-window-commands-tests--pane-keys frame)))
                (select-window new-editor)
                (herdr-layout-sync-pane-host layout frame)
                (herdr-layout-sync-pane-host layout frame)
                (should (eq new-editor (selected-window)))
                (should
                 (herdr-layout-window-commands-tests--same-window-set-p
                  pane-windows
                  (herdr-layout-window-commands-tests--pane-windows frame)))
                (should (eq root
                            (herdr-layout-window-commands-tests--pane-root
                             frame))))))
        (dolist (buffer (buffer-list))
          (when (and (buffer-file-name buffer)
                     (string-prefix-p
                      (file-name-as-directory
                       (expand-file-name root-directory))
                      (expand-file-name (buffer-file-name buffer))))
            (ignore-errors (kill-buffer buffer))))
        (herdr-layout-window-commands-tests--cleanup-tree)
        (when (file-directory-p root-directory)
          (ignore-errors (delete-directory root-directory t)))))))

;;;; Width units and File Tree editor

(ert-deftest herdr-layout-window-commands-width-units ()
  "Blocks, columns, rows and stacks contribute the frozen width units."
  (let* ((block-a '( :node-id "a" :type block :display-p t))
         (block-b '( :node-id "b" :type block :display-p t))
         (column
          (herdr-layout-window-commands-tests--container
           "column" 'column (list block-a block-b)))
         (row
          (herdr-layout-window-commands-tests--container
           "row" 'row (list block-a block-b)))
         (stack
          (herdr-layout-window-commands-tests--container
           "stack" 'stack
           (list
            (herdr-layout-window-commands-tests--container
             "wide" 'row (list block-a block-b))
            (plist-put (copy-sequence block-b) :active t)))))
    (should (= 1 (herdr-layout-window-commands-width-units block-a)))
    (should (= 1 (herdr-layout-window-commands-width-units column)))
    (should (= 2 (herdr-layout-window-commands-width-units row)))
    ;; Stack contributes only the active child, not the widest child.
    (should (= 1 (herdr-layout-window-commands-width-units stack)))
    (should (= 2
               (herdr-layout-window-commands-width-units
                (herdr-layout-window-commands-tests--container
                 "root" 'row (list block-a stack)))))))

(ert-deftest herdr-layout-window-commands-editor-created-and-reused ()
  "File Tree creates one editor left of the Pane Host and reuses it."
  :tags '(file-tree)
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--single-pane-projection)
    (let* ((root-directory (make-temp-file "herdr-editor-tree-" t))
           (tree-buffer nil)
           (editor nil)
           (total-before nil))
      (unwind-protect
          (progn
            (write-region "" nil
                          (expand-file-name "one.txt" root-directory))
            (write-region "" nil
                          (expand-file-name "two.txt" root-directory))
            (herdr-test--require-file-tree)
            (setq file-tree-side 'left)
            (herdr-layout-file-tree-open layout frame root-directory)
            (setq tree-buffer
                  (get-buffer herdr-layout-file-tree-buffer-name)
                  total-before
                  (window-total-width
                   (herdr-layout-window-commands-tests--pane-root frame)))
            (let ((windows-before
                   (length (window-list frame 'no-minibuffer))))
              (herdr-layout-window-commands-tests--activate-file
               tree-buffer "one.txt")
              (setq editor (selected-window))
              (should (equal (expand-file-name "one.txt" root-directory)
                             (buffer-file-name (window-buffer editor))))
              (should-not (window-parameter editor 'window-side))
              (should-not
               (herdr-layout-pane-host-window-p editor))
              ;; Exactly one editor window was introduced.
              (should (= (1+ windows-before)
                         (length (window-list frame 'no-minibuffer))))
              ;; Editor is immediately left of the Pane Host root.
              (let* ((pane-root
                      (herdr-layout-window-commands-tests--pane-root frame))
                     (editor-edges (window-edges editor))
                     (pane-edges (window-edges pane-root)))
                (should (= (nth 2 editor-edges) (nth 0 pane-edges)))
                (should (< (nth 0 editor-edges) (nth 0 pane-edges)))
                ;; Editor : Pane Host = 1 : 1 for one Pane.
                (should
                 (<= (abs (- (window-total-width editor)
                             (round (/ total-before 2.0))))
                     1)))
              ;; Reopening from the tree reuses the same ordinary editor.
              (select-window
               (herdr-layout-file-tree-visible-p frame))
              (herdr-layout-window-commands-tests--activate-file
               tree-buffer "two.txt")
              (should (eq editor (selected-window)))
              (should (= (1+ windows-before)
                         (length (window-list frame 'no-minibuffer))))
              (should (equal (expand-file-name "two.txt" root-directory)
                             (buffer-file-name (window-buffer editor))))))
        (dolist (buffer (buffer-list))
          (when (and (buffer-file-name buffer)
                     (string-prefix-p
                      (file-name-as-directory
                       (expand-file-name root-directory))
                      (expand-file-name (buffer-file-name buffer))))
            (ignore-errors (kill-buffer buffer))))
        (herdr-layout-window-commands-tests--cleanup-tree)
        (when (file-directory-p root-directory)
          (ignore-errors (delete-directory root-directory t)))))))

(ert-deftest herdr-layout-window-commands-editor-width-uses-nested-units ()
  "A nested Pane Host of two units gives the editor one third."
  :tags '(file-tree)
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--nested-projection)
    (let* ((root-directory (make-temp-file "herdr-editor-width-" t))
           (tree-buffer nil)
           (total-before nil))
      (unwind-protect
          (progn
            (write-region "" nil
                          (expand-file-name "one.txt" root-directory))
            (herdr-test--require-file-tree)
            (setq file-tree-side 'left)
            (herdr-layout-file-tree-open layout frame root-directory)
            (setq tree-buffer
                  (get-buffer herdr-layout-file-tree-buffer-name)
                  total-before
                  (window-total-width
                   (herdr-layout-window-commands-tests--pane-root frame)))
            (let ((windows-before
                   (length (window-list frame 'no-minibuffer))))
              (herdr-layout-window-commands-tests--activate-file
               tree-buffer "one.txt")
              (let ((editor (selected-window)))
                (should (= (1+ windows-before)
                           (length (window-list frame 'no-minibuffer))))
                (should
                 (<= (abs (- (window-total-width editor)
                             (round (/ total-before 3.0))))
                     1))
                (should
                 (<= (abs (- (window-total-width
                              (herdr-layout-window-commands-tests--pane-root
                               frame))
                             (round (* total-before (/ 2.0 3.0)))))
                     2)))))
        (dolist (buffer (buffer-list))
          (when (and (buffer-file-name buffer)
                     (string-prefix-p
                      (file-name-as-directory
                       (expand-file-name root-directory))
                      (expand-file-name (buffer-file-name buffer))))
            (ignore-errors (kill-buffer buffer))))
        (herdr-layout-window-commands-tests--cleanup-tree)
        (when (file-directory-p root-directory)
          (ignore-errors (delete-directory root-directory t)))))))

(ert-deftest herdr-layout-window-commands-file-tree-refresh-keeps-deep-pane-root ()
  "Refreshing from the left File Tree keeps the deep Pane Host stable.
The Tree opens its editor beside the complete Pane Host root, then passive
root/refresh cycles preserve Pane Window identity, Pane keys and editor
focus instead of rebuilding the nested subtree."
  :tags '(file-tree)
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--deep-nested-projection)
    (let* ((root-directory (make-temp-file "herdr-deep-tree-" t))
           (tree-buffer nil)
           (editor nil))
      (unwind-protect
          (progn
            (write-region "" nil
                          (expand-file-name "note.txt" root-directory))
            (herdr-test--require-file-tree)
            (setq file-tree-side 'left)
            ;; Focus a deep leaf before the Tree drives the editor.
            (select-window
             (herdr-layout-window-commands-tests--pane-window frame "a2"))
            (herdr-layout-file-tree-open layout frame root-directory)
            (setq tree-buffer
                  (get-buffer herdr-layout-file-tree-buffer-name))
            (herdr-layout-window-commands-tests--activate-file
             tree-buffer "note.txt")
            (setq editor (selected-window))
            (should-not (herdr-layout-pane-host-window-p editor))
            (should
             (equal (expand-file-name "note.txt" root-directory)
                    (buffer-file-name (window-buffer editor))))
            (let ((root-before
                   (herdr-layout-window-commands-tests--pane-root frame))
                  (windows-before
                   (herdr-layout-window-commands-tests--pane-windows frame))
                  (keys-before
                   (herdr-layout-window-commands-tests--pane-keys frame)))
              (should root-before)
              (should (= 3 (length windows-before)))
              ;; The Tree-adjacent root still contains every Pane.
              (dolist (window windows-before)
                (should (eq root-before
                            (herdr-layout-pane-host-subtree-root window))))
              (herdr-layout-file-tree-refresh-root layout frame)
              (herdr-layout-sync-pane-host layout frame)
              (herdr-layout-sync-pane-host layout frame)
              (should (eq editor (selected-window)))
              (should (eq editor
                          (herdr-layout-window-commands--ordinary-editor-window
                           frame)))
              (should (= (length windows-before)
                         (length
                          (herdr-layout-window-commands-tests--pane-windows
                           frame))))
              (should (herdr-layout-window-commands-tests--same-window-set-p
                       windows-before
                       (herdr-layout-window-commands-tests--pane-windows
                        frame)))
              (should
               (herdr-layout-window-commands-tests--same-pane-key-set-p
                keys-before
                (herdr-layout-window-commands-tests--pane-keys frame)))
              (should (eq root-before
                          (herdr-layout-window-commands-tests--pane-root
                           frame)))))
        (dolist (buffer (buffer-list))
          (when (and (buffer-file-name buffer)
                     (string-prefix-p
                      (file-name-as-directory
                       (expand-file-name root-directory))
                      (expand-file-name (buffer-file-name buffer))))
            (ignore-errors (kill-buffer buffer))))
        (herdr-layout-window-commands-tests--cleanup-tree)
        (when (file-directory-p root-directory)
          (ignore-errors (delete-directory root-directory t)))))))

;;;; Side Window live width

(ert-deftest herdr-layout-window-commands-side-window-width-persists ()
  "Side Window zones start at the default width and keep a live resize."
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--two-space-projection)
    (let ((space-a (herdr-layout-space-key "core-test" "space-a"))
          (space-b (herdr-layout-space-key "core-test" "space-b"))
          (tab-a1 (herdr-layout-tab-key "core-test" "space-a" "tab-a1"))
          (tab-a2 (herdr-layout-tab-key "core-test" "space-a" "tab-a2"))
          (tab-b1 (herdr-layout-tab-key "core-test" "space-b" "tab-b1"))
          (foreign-buffer (generate-new-buffer " *foreign-side*"))
          (foreign-window nil))
      (cl-labels
          ((zones ()
             (cl-remove-if-not
              (lambda (window)
                (eq (buffer-local-value
                     'herdr-layout-buffer-role
                     (window-buffer window))
                    'side-window))
              (window-list frame 'no-minibuf)))
           (assert-width (width)
             (let ((windows (zones)))
               (should (= 3 (length windows)))
               (dolist (window windows)
                 (should (= width (window-total-width window)))))))
        (unwind-protect
            (progn
              (setq foreign-window
                    (display-buffer-in-side-window
                     foreign-buffer
                     '((side . right)
                       (slot . 0)
                       (window-width . 10)
                       (preserve-size . (t . t))
                       (inhibit-same-window . t))))
              (herdr-layout-side-window-refresh layout frame)
              (let ((side
                     (herdr-layout-window-commands-tests--side-window frame)))
                (should side)
                (assert-width herdr-layout-side-window-width)
                ;; A foreign right side window keeps its buffer and slot.
                (should (window-live-p foreign-window))
                (should (eq foreign-buffer
                            (window-buffer foreign-window)))
                (should (= 0 (window-parameter foreign-window 'window-slot)))
                (should-not (memq foreign-window (zones)))
                ;; The Side Window group is resizable.
                (window-resize side -4 t t)
                (assert-width (- herdr-layout-side-window-width 4))
                ;; Toggle hides and restores the live width, not the default.
                (herdr-layout-side-window-toggle layout frame)
                (should-not (zones))
                (should (window-live-p foreign-window))
                (herdr-layout-side-window-toggle layout frame)
                (assert-width (- herdr-layout-side-window-width 4))
                ;; Space switch preserves the live width.
                (herdr-layout-perform-b3b4-switch
                 layout frame space-b tab-b1)
                (herdr-layout-side-window-sync-frame layout frame)
                (assert-width (- herdr-layout-side-window-width 4))
                ;; Tab switch preserves the live width.
                (herdr-layout-perform-b3b4-switch
                 layout frame space-a tab-a2)
                (herdr-layout-side-window-sync-frame layout frame)
                (assert-width (- herdr-layout-side-window-width 4))
                (herdr-layout-perform-b3b4-switch
                 layout frame space-a tab-a1)
                (herdr-layout-side-window-sync-frame layout frame)
                (assert-width (- herdr-layout-side-window-width 4))
                ;; Foreign side windows survive every refresh.
                (should (window-live-p foreign-window))
                (should (eq foreign-buffer
                            (window-buffer foreign-window)))))
          (when (window-live-p foreign-window)
            (delete-window foreign-window))
          (when (buffer-live-p foreign-buffer)
            (kill-buffer foreign-buffer)))))))

(ert-deftest herdr-layout-window-commands-space-tab-switch-keeps-editor-window ()
  "Space and Tab switches replace only Pane Host windows.
The ordinary file Editor keeps its window identity, buffer, layout, size,
point and window-start across Space and Tab round trips."
  (herdr-layout-window-commands-tests--with-layout
      (let* ((machine "core-test")
             (a1 (herdr-layout-window-commands-tests--pane
                  machine "space-a" "tab-a1" "a1"))
             (a2 (herdr-layout-window-commands-tests--pane
                  machine "space-a" "tab-a2" "a2"))
             (b1 (herdr-layout-window-commands-tests--pane
                  machine "space-b" "tab-b1" "b1"))
             (b2 (herdr-layout-window-commands-tests--pane
                  machine "space-b" "tab-b1" "b2")))
        (herdr-layout-window-commands-tests--projection
         (list
          (herdr-layout-window-commands-tests--space
           machine "space-a" "Alpha"
           (list
            (herdr-layout-window-commands-tests--tab
             machine "space-a" "tab-a1" (list a1))
            (herdr-layout-window-commands-tests--tab
             machine "space-a" "tab-a2" (list a2))))
          (herdr-layout-window-commands-tests--space
           machine "space-b" "Beta"
           (list
            (herdr-layout-window-commands-tests--tab
             machine "space-b" "tab-b1" (list b1 b2)))))))
    (let* ((space-a (herdr-layout-space-key "core-test" "space-a"))
           (space-b (herdr-layout-space-key "core-test" "space-b"))
           (tab-a1 (herdr-layout-tab-key "core-test" "space-a" "tab-a1"))
           (tab-a2 (herdr-layout-tab-key "core-test" "space-a" "tab-a2"))
           (tab-b1 (herdr-layout-tab-key "core-test" "space-b" "tab-b1"))
           (file (make-temp-file "herdr-t04-editor-" nil ".txt"))
           (buffer nil)
           (editor nil)
           before)
      (unwind-protect
          (progn
            (with-temp-file file
              (dotimes (index 100)
                (insert (format "line %03d\n" (1+ index)))))
            (setq buffer (find-file-noselect file))
            ;; Create the Layout chrome before measuring so external frame
            ;; geometry stays constant across the switches.
            (herdr-layout-side-window-refresh layout frame)
            (setq editor
                  (herdr-layout-window-commands-editor-window frame))
            (should (window-live-p editor))
            (should-not (herdr-layout-pane-host-window-p editor))
            (set-window-dedicated-p editor nil)
            (set-window-buffer editor buffer)
            (with-selected-window editor
              (goto-char (point-min))
              (forward-line 19)
              (set-window-start editor (point) t)
              (goto-char (point-min))
              (forward-line 39)
              (set-window-point editor (point)))
            (setq before
                  (list :buffer (window-buffer editor)
                        :point (window-point editor)
                        :start (window-start editor)
                        :width (window-total-width editor)
                        :height (window-total-height editor)
                        :edges (window-edges editor)))
            (dolist (target
                     (list (list space-b tab-b1 2)
                           (list space-a tab-a2 1)
                           (list space-a tab-a1 1)
                           (list space-b tab-b1 2)
                           (list space-a tab-a1 1)))
              (herdr-layout-perform-b3b4-switch
               layout frame (nth 0 target) (nth 1 target))
              (should (window-live-p editor))
              (should (eq (plist-get before :buffer)
                          (window-buffer editor)))
              (should (equal (plist-get before :point)
                             (window-point editor)))
              (should (equal (plist-get before :start)
                             (window-start editor)))
              (should (= (plist-get before :width)
                         (window-total-width editor)))
              (should (= (plist-get before :height)
                         (window-total-height editor)))
              (should (equal (plist-get before :edges)
                             (window-edges editor)))
              (should-not (herdr-layout-pane-host-window-p editor))
              (should (= (nth 2 target)
                         (length
                          (herdr-layout-pane-host-windows frame))))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (set-buffer-modified-p nil))
          (ignore-errors (kill-buffer buffer)))
        (when (file-exists-p file)
          (ignore-errors (delete-file file)))))))

(ert-deftest herdr-layout-window-commands-deactivate-clears-many-panes ()
  "Deactivating Layout after many Panes leaves the user Window only.
This is the `alita-herdr-stop' cleanup path: every Layout-owned Pane Host
window disappears and the ordinary user Window keeps its buffer and point."
  (herdr-layout-window-commands-tests--with-layout
      (herdr-layout-window-commands-tests--seven-pane-projection)
    (let ((user-buffer (generate-new-buffer " *deactivate-user*"))
          (user-window nil))
      (unwind-protect
          (progn
            (herdr-layout-pane-host-reset-frame frame)
            (set-frame-size frame 240 40)
            (setq user-window (selected-window))
            (set-window-buffer user-window user-buffer)
            (with-current-buffer user-buffer
              (insert "ordinary editor\n")
              (goto-char 3))
            (select-window user-window)
            (herdr-layout-sync-pane-host layout frame)
            (should (= 7
                       (length
                        (herdr-layout-pane-host-windows frame))))
            (should (= 8 (length (window-list frame 'no-minibuf))))
            (herdr-layout-deactivate-frame frame)
            (should (= 1 (length (window-list frame 'no-minibuf))))
            (should (window-live-p user-window))
            (should (eq user-buffer (window-buffer user-window)))
            (with-current-buffer user-buffer
              (should (equal "ordinary editor\n" (buffer-string)))
              (should (= 3 (point))))
            (should-not (herdr-layout-pane-host-windows frame)))
        (when (buffer-live-p user-buffer)
          (kill-buffer user-buffer))))))

(provide 'herdr-layout-window-commands-tests)

;;; herdr-layout-window-commands-tests.el ends here
