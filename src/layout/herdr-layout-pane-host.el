;;; herdr-layout-pane-host.el --- Layout-owned Pane Host windows -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Pane Host is a tree of Layout-owned Emacs windows.  Terminal Pane windows
;; display Ghostel-owned buffers; non-terminal or unresolved Panes display
;; Layout-owned placeholder buffers.  This module never parses Terminal bytes,
;; owns a Terminal bridge, or treats a Pane Host buffer as a seventh layer.
;;
;; Rendering is passive and focus-neutral: it never invents a selection.  It
;; reuses existing Pane Host windows when the projected tree is structurally
;; unchanged, so ordinary files, the minibuffer and point keep their state.
;; A structural rebuild anchors on the existing Pane Host root's first leaf
;; and, when a Pane Host leaf was selected, restores the rebuilt window for
;; the same stable Pane key so user focus survives the rebuild.  New
;; selections use `herdr-layout-pane-host-focus-pane'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(define-error 'herdr-layout-pane-host-error
  "Herdr Pane Host error")

(eval-when-compile
  (defvar window-persistent-parameters))

(defconst herdr-layout-pane-host-window-role 'pane-host
  "Window role marking one Layout-owned Pane Host leaf.")

(defconst herdr-layout-pane-host-window-side-property
  'herdr-layout-pane-host-side
  "Window parameter recording a Pane Host split side.")

(defvar herdr-layout-pane-host--in-mutation nil
  "Non-nil while Pane Host mutates its own windows.
Layout's window hooks consult this flag so split/delete/buffer mutations do
not feed a synthetic focus event back into Layout.")

(defvar herdr-layout-pane-host--created-windows nil
  "Windows created by the current Pane Host structural render.
The structural renderer binds this to nil and tracks every split so a
failed build can delete exactly the windows it created.  Passive refreshes
do not split windows and leave it nil.")

(defvar herdr-layout-pane-host--track-created-windows nil
  "Non-nil while the structural renderer is tracking created windows.")

(defmacro herdr-layout-pane-host--without-focus-feedback (&rest body)
  "Evaluate BODY without Layout treating Pane Host mutations as focus.
The body must not invent a new Pane selection; the only selection a caller
may make is restoring a Pane key that was selected before a structural
rebuild.  New explicit selections use
`herdr-layout-pane-host-focus-pane'."
  (declare (indent 0) (debug t))
  `(let ((herdr-layout-pane-host--in-mutation t))
     ,@body))

(defvar-local herdr-layout-pane-host-placeholder-role nil
  "Buffer-local role for a Pane Host placeholder buffer.")

(defvar-local herdr-layout-pane-host-placeholder-pane-key nil
  "Pane key represented by a Pane Host placeholder buffer.")

(defvar-local herdr-layout-pane-host-placeholder-terminal-key nil
  "Terminal key requested by a Pane Host placeholder buffer.")

(defvar-local herdr-layout-pane-host-placeholder-title nil
  "Display title of a Pane Host placeholder buffer.")

(dolist (parameter
         '(herdr-layout-window-role
           herdr-layout-pane-key
           herdr-layout-terminal-key))
  (when (boundp 'window-persistent-parameters)
    (unless (assq parameter window-persistent-parameters)
      (push (cons parameter t) window-persistent-parameters))))

(defun herdr-layout-pane-host-window-p (window)
  "Return non-nil when WINDOW is a Layout-owned Pane Host leaf."
  (and (window-live-p window)
       (eq (window-parameter window 'herdr-layout-window-role)
           herdr-layout-pane-host-window-role)))

(defun herdr-layout-pane-host-window-pane-key (window)
  "Return WINDOW's stable Pane key, or nil."
  (and (herdr-layout-pane-host-window-p window)
       (window-parameter window 'herdr-layout-pane-key)))

(defun herdr-layout-pane-host-window-terminal-key (window)
  "Return WINDOW's stable Terminal key, or nil."
  (and (herdr-layout-pane-host-window-p window)
       (window-parameter window 'herdr-layout-terminal-key)))

(defun herdr-layout-pane-host-windows (&optional frame)
  "Return FRAME's Layout-owned Pane Host leaf windows in structural order."
  (let ((frame (or frame (selected-frame))))
    (cl-remove-if-not
     #'herdr-layout-pane-host-window-p
     (window-list frame 'no-minibuf))))

(defun herdr-layout-pane-host--window-children (window)
  "Return WINDOW's direct child windows in structural order."
  (let ((child (window-child window))
        children)
    (while child
      (push child children)
      (setq child (window-next-sibling child)))
    (nreverse children)))

(defun herdr-layout-pane-host--pane-host-subtree-p (window)
  "Return non-nil when WINDOW is a Pane Host leaf or only contains them."
  (or (herdr-layout-pane-host-window-p window)
      (let ((children (herdr-layout-pane-host--window-children window)))
        (and children
             (cl-every #'herdr-layout-pane-host--pane-host-subtree-p
                       children)))))

(defun herdr-layout-pane-host--subtree-root (window)
  "Return the highest ancestor of WINDOW containing only Pane Host windows.
The walk uses `window-valid-p' because the parent Window nodes it climbs are
internal combination windows, which are valid but not live."
  (let ((root window))
    (while (let ((parent (and (window-valid-p root)
                              (window-parent root))))
             (and parent
                  (herdr-layout-pane-host--pane-host-subtree-p parent)))
      (setq root (window-parent root)))
    root))

(defun herdr-layout-pane-host-subtree-root (window)
  "Return WINDOW's highest Pane Host-only ancestor, or nil.
Return nil when WINDOW is not a live Pane Host subtree member."
  (and (window-live-p window)
       (herdr-layout-pane-host--pane-host-subtree-p window)
       (herdr-layout-pane-host--subtree-root window)))

(defun herdr-layout-pane-host--first-leaf (window)
  "Return the first Pane Host leaf in WINDOW's subtree, or nil.
The descent uses `window-valid-p' because internal combination windows on
the way down are valid but not live."
  (cond
   ((herdr-layout-pane-host-window-p window) window)
   ((window-valid-p window)
    (let ((child (window-child window)))
      (and child
           (herdr-layout-pane-host--first-leaf child))))
   (t nil)))

(defun herdr-layout-pane-host--delete-window (window)
  "Delete Pane Host WINDOW while preserving its buffer."
  (when (herdr-layout-pane-host-window-p window)
    (set-window-parameter window 'herdr-layout-window-role nil)
    (set-window-parameter window 'herdr-layout-pane-key nil)
    (set-window-parameter window 'herdr-layout-terminal-key nil)
    (set-window-dedicated-p window nil)
    (condition-case nil
        (delete-window window)
      (error nil))))

(defun herdr-layout-pane-host--discard-created-window (window)
  "Delete a Pane Host-created WINDOW without touching other windows."
  (when (window-live-p window)
    (set-window-parameter window 'herdr-layout-window-role nil)
    (set-window-parameter window 'herdr-layout-pane-key nil)
    (set-window-parameter window 'herdr-layout-terminal-key nil)
    (set-window-dedicated-p window nil)
    (condition-case nil
        (delete-window window)
      (error nil))))

(defun herdr-layout-pane-host--rollback-created-windows ()
  "Delete every window created by the current structural render.
Windows are visited in reverse creation order so child leaves are removed
before the siblings that share their combination."
  (dolist (window (reverse herdr-layout-pane-host--created-windows))
    (herdr-layout-pane-host--discard-created-window window))
  (setq herdr-layout-pane-host--created-windows nil))

(defun herdr-layout-pane-host--window-axis-size (window side)
  "Return WINDOW's size along SIDE's split axis."
  (if (eq side 'right)
      (window-total-width window)
    (window-total-height window)))

(defun herdr-layout-pane-host--insert-slot-after (slots target new)
  "Return SLOTS with NEW inserted immediately after TARGET."
  (let ((index (cl-position target slots :test #'eq)))
    (if index
        (append (cl-subseq slots 0 (1+ index))
                (list new)
                (nthcdr (1+ index) slots))
      (append slots (list new)))))

(defun herdr-layout-pane-host--splittable-slot (slots side)
  "Return the largest SLOTS member that can split along SIDE.
Using the largest slot keeps a many-child split from repeatedly halving
the last slot until Emacs refuses the split."
  (let* ((horizontal (eq side 'right))
         (minimum (if horizontal
                      window-min-width
                    window-min-height))
         (sorted
          (sort (copy-sequence slots)
                (lambda (left right)
                  (> (herdr-layout-pane-host--window-axis-size
                      left side)
                     (herdr-layout-pane-host--window-axis-size
                      right side))))))
    (cl-find-if
     (lambda (window)
       (>= (herdr-layout-pane-host--window-axis-size window side)
           (* 2 minimum)))
     sorted)))

(defun herdr-layout-pane-host--create-slots (window count side)
  "Create COUNT sibling slots from WINDOW along SIDE.
The first split keeps the projected node boundary.  Later splits add
siblings to that same combination and always split the largest remaining
slot.  Pane Host windows are allowed down to Emacs' safe minimum while
splitting; document weights are applied afterwards."
  (let ((slots (list window))
        (first t)
        ;; Pane Host windows are Layout-owned.  Allow the real split chain
        ;; to reach Emacs' hard safety minimum so a many-Pane document does
        ;; not fail early; document weights are re-applied below.
        (window-min-width window-safe-min-width)
        (window-min-height window-safe-min-height))
    (while (< (length slots) count)
      (let* ((target
              (herdr-layout-pane-host--splittable-slot slots side))
             (new nil))
        (unless target
          (signal 'herdr-layout-pane-host-error
                  (list "Not enough room to create Pane Host windows"
                        side (length slots) count)))
        (let ((window-combination-limit (and first t)))
          (setq new (split-window target nil side)))
        (when new
          (when herdr-layout-pane-host--track-created-windows
            (push new herdr-layout-pane-host--created-windows))
          (setq slots
                (herdr-layout-pane-host--insert-slot-after
                 slots target new)))
        (setq first nil)))
    slots))

(defun herdr-layout-pane-host--first-resolvable-leaf (node resolver)
  "Return the first leaf under NODE with a resolvable Terminal buffer.
Fall back to the first leaf when no Terminal buffer is available."
  (let (first fallback)
    (cl-labels
        ((walk (item)
           (unless first
             (if (herdr-layout-pane-host--leaf item)
                 (progn
                   (unless fallback (setq fallback item))
                   (let ((display
                          (herdr-layout-pane-host--buffer
                           item resolver)))
                     (when (eq (cdr display) 'attached)
                       (setq first item))))
               (mapc #'walk
                     (herdr-layout-pane-host--visible-children item))))))
      (walk node))
    (or first fallback)))

(defun herdr-layout-pane-host-clear-frame (&optional frame anchor)
  "Delete Pane Host windows on FRAME except ANCHOR.
Only windows carrying the Pane Host ownership marker are touched."
  (let ((frame (or frame (selected-frame))))
    (herdr-layout-pane-host--without-focus-feedback
      (dolist (window (herdr-layout-pane-host-windows frame))
        (unless (eq window anchor)
          (herdr-layout-pane-host--delete-window window))))))

(defconst herdr-layout-pane-host-empty-buffer-name " *Herdr Empty Workspace*"
  "Name of the central buffer when a workspace has no Space or editor.")

(defvar herdr-layout-buffer-role)

(defvar herdr-layout-pane-host--empty-workspace-buffer nil
  "The blank buffer created and owned by Pane Host.")

(defun herdr-layout-pane-host--owned-empty-buffer ()
  "Return the live Pane Host blank buffer if it still has its Layout role."
  (let ((buffer herdr-layout-pane-host--empty-workspace-buffer))
    (when (and (buffer-live-p buffer)
               (eq (buffer-local-value 'herdr-layout-buffer-role buffer)
                   'empty-workspace))
      buffer)))

(defun herdr-layout-pane-host--empty-buffer ()
  "Return the read-only blank buffer owned by Pane Host."
  (or (herdr-layout-pane-host--owned-empty-buffer)
      (setq herdr-layout-pane-host--empty-workspace-buffer
            (with-current-buffer
                (generate-new-buffer herdr-layout-pane-host-empty-buffer-name)
              (setq-local herdr-layout-buffer-role 'empty-workspace
                          cursor-type nil
                          mode-line-format nil
                          header-line-format nil
                          tab-line-format nil
                          buffer-read-only t)
              (current-buffer)))))

(defun herdr-layout-pane-host-release-terminal-window ()
  "Replace the dying Terminal buffer in its Pane Host windows before kill."
  (herdr-layout-pane-host--without-focus-feedback
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (when (herdr-layout-pane-host-window-p window)
        (herdr-layout-pane-host--configure-window
         window nil (herdr-layout-pane-host--empty-buffer))))))

(defun herdr-layout-pane-host-reclaim-empty-workspace (frame)
  "Restore Pane Host ownership of FRAME's surviving blank windows."
  (when-let* ((blank (herdr-layout-pane-host--owned-empty-buffer)))
    (herdr-layout-pane-host--without-focus-feedback
      (dolist (window (get-buffer-window-list blank nil frame))
        (unless (window-parameter window 'window-side)
          (herdr-layout-pane-host--configure-window window nil blank))))))

(defun herdr-layout-pane-host-reset-frame
    (&optional frame empty-workspace preserve-blank)
  "Remove FRAME's Pane Host ownership without closing user or Terminal buffers.
When FRAME has an ordinary central user window, every Pane Host window is
deleted and the user Window is left untouched.  Only when Pane Host is the
frame's sole central content is one anchor retained.  For EMPTY-WORKSPACE,
keep the anchor owned and display the blank Herdr buffer.  Otherwise use
`*scratch*' unless PRESERVE-BLANK is set and the anchor already shows the
owned blank buffer.  In either case remove the window ownership markers.
This cleanup never selects a window."
  (let* ((frame (or frame (selected-frame)))
         (windows (herdr-layout-pane-host-windows frame))
         (user-windows
          (cl-remove-if
           (lambda (window)
             (or (herdr-layout-pane-host-window-p window)
                 (window-parameter window 'window-side)))
           (window-list frame 'no-minibuf)))
         (selected (frame-selected-window frame))
         (anchor (unless user-windows
                   (if (memq selected windows) selected (car windows))))
         (placeholder-buffers nil))
    (herdr-layout-pane-host--without-focus-feedback
      (dolist (window windows)
        (let ((buffer (window-buffer window)))
          (when (with-current-buffer buffer
                  (eq herdr-layout-pane-host-placeholder-role
                      'placeholder))
            (push buffer placeholder-buffers))))
      (when (window-live-p anchor)
        (if empty-workspace
            (herdr-layout-pane-host--configure-window
             anchor nil (herdr-layout-pane-host--empty-buffer))
          (set-window-dedicated-p anchor nil)
          (unless (and preserve-blank
                       (eq (window-buffer anchor)
                           (herdr-layout-pane-host--owned-empty-buffer)))
            (set-window-buffer anchor (get-buffer-create "*scratch*")))
          (set-window-parameter anchor 'herdr-layout-window-role nil)
          (set-window-parameter anchor 'herdr-layout-pane-key nil)
          (set-window-parameter anchor 'herdr-layout-terminal-key nil)))
      (dolist (window windows)
        (unless (eq window anchor)
          (herdr-layout-pane-host--delete-window window)))
      (dolist (buffer (delete-dups placeholder-buffers))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))
    (when-let* ((blank (herdr-layout-pane-host--owned-empty-buffer))
                ((not (get-buffer-window blank t))))
      (kill-buffer blank))
    (herdr-layout-pane-host-forget-applied-geometry frame)
    (herdr-layout-pane-host-forget-applied-weights frame)
    nil))

(defun herdr-layout-pane-host--central-anchor (frame)
  "Return a central leaf on FRAME suitable as a Pane Host anchor."
  (let* ((selected (frame-selected-window frame))
         (central
          (cl-remove-if
           (lambda (window)
             (window-parameter window 'window-side))
           (window-list frame 'no-minibuf))))
    (cond
     ((and (window-live-p selected)
           (not (window-parameter selected 'window-side))
           (not (window-minibuffer-p selected)))
      selected)
     ((car central) (car central))
     (t
      (signal 'herdr-layout-pane-host-error
              (list "Frame has no central Pane Host anchor" frame))))))

(defun herdr-layout-pane-host--display-string (value fallback)
  "Return VALUE as one display line, or FALLBACK."
  (let ((display
         (and (stringp value)
              (string-trim
               (replace-regexp-in-string "[\r\n\t]+" " " value)))))
    (if (and display (not (string-empty-p display)))
        display
      fallback)))

(defun herdr-layout-pane-host--placeholder-name (pane)
  "Return placeholder buffer name for PANE."
  (format " *Herdr Pane %s*"
          (herdr-layout-pane-host--display-string
           (plist-get pane :display-title)
           (or (plist-get pane :pane-id) "unresolved"))))

(defun herdr-layout-pane-host--refresh-placeholder
    (buffer pane state)
  "Refresh placeholder BUFFER for PANE and STATE."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert
       (format "%s\n\nState: %s\nPane: %s\nTerminal: %s\n"
               (herdr-layout-pane-host--display-string
                (plist-get pane :display-title)
                "Herdr Pane")
               state
               (or (plist-get pane :pane-id) "(none)")
               (or (plist-get pane :terminal-address)
                   (and (listp (plist-get pane :terminal-key))
                        (plist-get (plist-get pane :terminal-key)
                                   :address))
                   "(none)"))))
    (setq-local buffer-read-only t
                herdr-layout-pane-host-placeholder-role 'placeholder
                herdr-layout-pane-host-placeholder-pane-key
                (copy-tree (plist-get pane :pane-key) t)
                herdr-layout-pane-host-placeholder-terminal-key
                (copy-tree (plist-get pane :terminal-key) t)
                herdr-layout-pane-host-placeholder-title
                (plist-get pane :display-title))
    (goto-char (point-min)))
  buffer)

(defun herdr-layout-pane-host-placeholder-buffer (pane &optional state)
  "Return Pane Host placeholder buffer for PANE.
STATE defaults to `unresolved'."
  (unless (listp pane)
    (signal 'herdr-layout-pane-host-error
            (list "Pane descriptor must be a plist" pane)))
  (let* ((name (herdr-layout-pane-host--placeholder-name pane))
         (buffer (get-buffer name)))
    (unless (buffer-live-p buffer)
      (setq buffer (get-buffer-create name)))
    (herdr-layout-pane-host--refresh-placeholder
     buffer pane (or state 'unresolved))))

(defun herdr-layout-pane-host--pane-displayable-p (pane)
  "Return non-nil when PANE is a displayable projected leaf."
  (and (plist-get pane :pane-p)
       (plist-get pane :display-p)))

(defun herdr-layout-pane-host--visible-children (node)
  "Return NODE's displayable direct children."
  (cl-remove-if-not
   (lambda (child)
     (not (null (plist-get child :display-p))))
   (plist-get node :children)))

(defun herdr-layout-pane-host--leaf (node)
  "Return NODE as a Pane leaf when it is a block."
  (and (plist-get node :pane-p) node))

(defun herdr-layout-pane-host--split-side (node)
  "Return Emacs split side for NODE's type."
  (pcase (plist-get node :type)
    ('row 'right)
    ('column 'below)
    (_ nil)))

(defun herdr-layout-pane-host--empty-pane (node)
  "Return a placeholder Pane descriptor for empty NODE."
  (list :pane-p t
        :display-p t
        :pane-key nil
        :pane-id (plist-get node :node-id)
        :display-title "Empty Herdr Pane"
        :binding-status 'missing))

(defun herdr-layout-pane-host--configure-window
    (window pane buffer)
  "Configure WINDOW as PANE displaying BUFFER.
Never selects WINDOW; callers that need an explicit selection use
`herdr-layout-pane-host-focus-pane'."
  (set-window-parameter
   window 'herdr-layout-window-role
   herdr-layout-pane-host-window-role)
  (set-window-parameter
   window 'herdr-layout-pane-key
   (copy-tree (plist-get pane :pane-key) t))
  (set-window-parameter
   window 'herdr-layout-terminal-key
   (copy-tree (plist-get pane :terminal-key) t))
  (unless (eq (window-buffer window) buffer)
    ;; A Pane Host leaf is dedicated; release it just for the buffer swap.
    (set-window-dedicated-p window nil)
    (set-window-buffer window buffer))
  (set-window-dedicated-p window t)
  window)

(defun herdr-layout-pane-host--buffer
    (pane resolver)
  "Return (BUFFER . STATE) for PANE using BUFFER-RESOLVER RESOLVER."
  (let* ((terminal-key (plist-get pane :terminal-key))
         (buffer (and terminal-key
                      resolver
                      (funcall resolver terminal-key))))
    (if (buffer-live-p buffer)
        (cons buffer 'attached)
      (cons
       (herdr-layout-pane-host-placeholder-buffer
        pane
        (pcase (plist-get pane :binding-status)
          ('dangling 'dangling)
          ('missing 'missing)
          ('ended 'ended)
          ('unavailable 'unavailable)
          (_ 'unresolved)))
       'placeholder))))

(defun herdr-layout-pane-host--body-size (window)
  "Return a safe positive (COLUMNS . ROWS) for WINDOW."
  (cons
   (max 1 (floor (window-body-width window)))
   (max 1 (floor (window-body-height window)))))

(defun herdr-layout-pane-host--leaf-request
    (window pane)
  "Return Terminal attach request data for WINDOW and PANE."
  (let ((terminal-key (plist-get pane :terminal-key))
        (size (herdr-layout-pane-host--body-size window)))
    (and terminal-key
         (list :pane-key (copy-tree (plist-get pane :pane-key) t)
               :terminal-key (copy-tree terminal-key t)
               :terminal-address
               (or (plist-get pane :terminal-address)
                   (plist-get terminal-key :address))
               :columns (car size)
               :rows (cdr size)
               :binding-status (plist-get pane :binding-status)))))

(defun herdr-layout-pane-host--leaf-shape (node)
  "Return the structural shape of leaf NODE."
  (list 'leaf (copy-tree (plist-get node :pane-key) t)))

(defun herdr-layout-pane-host--node-shape (node)
  "Return NODE's projected split shape, collapsing single-child nodes."
  (if (herdr-layout-pane-host--leaf node)
      (herdr-layout-pane-host--leaf-shape node)
    (let ((children (herdr-layout-pane-host--visible-children node)))
      (cond
       ((null children) '(leaf nil))
       ((or (null (herdr-layout-pane-host--split-side node))
            (= (length children) 1))
        (herdr-layout-pane-host--node-shape (car children)))
       (t
        (cons
         (if (eq (plist-get node :type) 'row) 'row 'column)
         (mapcar #'herdr-layout-pane-host--node-shape children)))))))

(defun herdr-layout-pane-host--window-shape (window)
  "Return WINDOW's real split shape, collapsing single-child windows."
  (if (herdr-layout-pane-host-window-p window)
      (list 'leaf
            (copy-tree
             (window-parameter window 'herdr-layout-pane-key)
             t))
    (let ((children (herdr-layout-pane-host--window-children window)))
      (cond
       ((null children) '(leaf nil))
       ((null (cdr children))
        (herdr-layout-pane-host--window-shape (car children)))
       (t
        (cons
         (if (window-combined-p (car children) t) 'row 'column)
         (mapcar #'herdr-layout-pane-host--window-shape children)))))))

(defun herdr-layout-pane-host--build-node
    (node window resolver)
  "Build NODE in WINDOW.
Return a plist with :windows and :requests."
  (cond
   ((herdr-layout-pane-host--leaf node)
    (let* ((display (herdr-layout-pane-host--buffer node resolver))
           (buffer (car display))
           (state (cdr display)))
      (herdr-layout-pane-host--configure-window window node buffer)
      (list :windows (list window)
            :requests
            (and (eq state 'placeholder)
                 (list (herdr-layout-pane-host--leaf-request
                        window node))))))
   (t
    (let* ((side (herdr-layout-pane-host--split-side node))
           (children (herdr-layout-pane-host--visible-children node)))
      (cond
       ((null children)
        (herdr-layout-pane-host--configure-window
         window
         (herdr-layout-pane-host--empty-pane node)
         (herdr-layout-pane-host-placeholder-buffer
          (herdr-layout-pane-host--empty-pane node) 'empty))
        (list :windows (list window) :requests nil))
       ((or (null side) (= (length children) 1))
        (herdr-layout-pane-host--build-node
         (car children) window resolver))
       (t
        (let ((slots
               (herdr-layout-pane-host--create-slots
                window (length children) side))
              windows requests)
          (cl-mapc
           (lambda (child slot)
             (let ((result
                    (herdr-layout-pane-host--build-node
                     child slot resolver)))
               (setq windows
                     (append windows (plist-get result :windows))
                     requests
                     (append requests (plist-get result :requests)))))
           children slots)
          (list :windows windows :requests requests))))))))

(defun herdr-layout-pane-host--refresh-node
    (node window resolver)
  "Refresh NODE in the structurally matching WINDOW.
Return a plist with :windows and :requests.  This path never splits or
deletes a window, so repeated passive renders preserve Window identity."
  (cond
   ((herdr-layout-pane-host--leaf node)
    (let* ((display (herdr-layout-pane-host--buffer node resolver))
           (buffer (car display))
           (state (cdr display)))
      (herdr-layout-pane-host--configure-window window node buffer)
      (list :windows (list window)
            :requests
            (and (eq state 'placeholder)
                 (list (herdr-layout-pane-host--leaf-request
                        window node))))))
   (t
    (let* ((side (herdr-layout-pane-host--split-side node))
           (children (herdr-layout-pane-host--visible-children node)))
      (cond
       ((null children)
        (let ((pane (herdr-layout-pane-host--empty-pane node)))
          (herdr-layout-pane-host--configure-window
           window pane
           (herdr-layout-pane-host-placeholder-buffer pane 'empty))
          (list :windows (list window) :requests nil)))
       ((or (null side) (= (length children) 1))
        (herdr-layout-pane-host--refresh-node
         (car children) window resolver))
       (t
        (let ((slots (herdr-layout-pane-host--window-children window))
              windows requests)
          (cl-mapc
           (lambda (child slot)
             (let ((result
                    (herdr-layout-pane-host--refresh-node
                     child slot resolver)))
               (setq windows
                     (append windows (plist-get result :windows))
                     requests
                     (append requests (plist-get result :requests)))))
           children slots)
          (list :windows windows :requests requests))))))))

(defun herdr-layout-pane-host--reconcilable-p (node window)
  "Return non-nil when NODE can be reconciled in place into WINDOW.
A live Pane Host leaf can be reconfigured or grown into a split.  Two
combination subtrees can be reconciled when their orientation and direct
child counts agree, because each branch is then reconciled recursively."
  (let ((node-shape (herdr-layout-pane-host--node-shape node))
        (window-shape (herdr-layout-pane-host--window-shape window)))
    (cond
     ((equal node-shape window-shape) t)
     ((herdr-layout-pane-host-window-p window) t)
     ((and (consp node-shape)
           (memq (car node-shape) '(row column))
           (consp window-shape)
           (eq (car node-shape) (car window-shape))
           (= (length (cdr node-shape)) (length (cdr window-shape)))
           (= (length (herdr-layout-pane-host--visible-children node))
              (length (herdr-layout-pane-host--window-children window))))
      (cl-every
       #'herdr-layout-pane-host--reconcilable-p
       (herdr-layout-pane-host--visible-children node)
       (herdr-layout-pane-host--window-children window)))
     (t nil))))

(defun herdr-layout-pane-host--reconcile-node (node window resolver)
  "Reconcile NODE into the existing WINDOW tree in place.
The caller must have checked `herdr-layout-pane-host--reconcilable-p'.
Matching subtrees keep their Window objects; a projected split grows an
existing leaf without clearing unchanged siblings or the common root."
  (let ((node-shape (herdr-layout-pane-host--node-shape node))
        (window-shape (herdr-layout-pane-host--window-shape window)))
    (cond
     ((and (herdr-layout-pane-host--leaf node)
           (window-live-p window))
      (herdr-layout-pane-host--refresh-node node window resolver))
     ((equal node-shape window-shape)
      (herdr-layout-pane-host--refresh-node node window resolver))
     ((herdr-layout-pane-host-window-p window)
      (herdr-layout-pane-host--build-node node window resolver))
     (t
      (let (windows requests)
        (cl-mapc
         (lambda (child slot)
           (let ((result
                  (herdr-layout-pane-host--reconcile-node
                   child slot resolver)))
             (setq windows
                   (append windows (plist-get result :windows))
                   requests
                   (append requests (plist-get result :requests)))))
         (herdr-layout-pane-host--visible-children node)
         (herdr-layout-pane-host--window-children window))
        (list :windows windows :requests requests))))))

(defun herdr-layout-pane-host--visible-terminal-keys (windows)
  "Return stable Terminal keys displayed by WINDOWS in structural order."
  (let (keys)
    (dolist (window windows)
      (let ((terminal-key
             (herdr-layout-pane-host-window-terminal-key window)))
        (when terminal-key
          (push (copy-tree terminal-key t) keys))))
    (delete-dups (nreverse keys))))

(defun herdr-layout-pane-host-visible-terminal-keys (&optional frame)
  "Return stable Terminal keys visibly mounted in FRAME's Pane Host.
This is display state, separate from attach/reattach/resize requests."
  (herdr-layout-pane-host--visible-terminal-keys
   (herdr-layout-pane-host-windows (or frame (selected-frame)))))

;;;; Measured geometry

(defun herdr-layout-pane-host--geometry-node (window)
  "Return WINDOW's Pane Host geometry tree, or nil.
A Pane Host leaf carries its stable Pane id and its real size.  A
combination carries the split orientation of its children.  A combination
with a single child is transparent, matching the projected and document
view that collapses it."
  (cond
   ((herdr-layout-pane-host-window-p window)
    (let ((pane-key
           (herdr-layout-pane-host-window-pane-key window)))
      (list :pane-id (plist-get pane-key :pane-id)
            :width (max 1 (window-total-width window))
            :height (max 1 (window-total-height window)))))
   ((and (window-valid-p window)
         (window-child window))
    (let ((children
           (herdr-layout-pane-host--window-children window)))
      (cond
       ((null children) nil)
       ((null (cdr children))
        (herdr-layout-pane-host--geometry-node (car children)))
       (t
        (list :type (if (window-combined-p (car children) t)
                        'row
                      'column)
              :width (max 1 (window-total-width window))
              :height (max 1 (window-total-height window))
              :children
              (mapcar #'herdr-layout-pane-host--geometry-node
                      children))))))
   (t nil)))

(defun herdr-layout-pane-host-frame-geometry (&optional frame)
  "Return FRAME's Pane Host geometry tree, or nil.
The tree describes only the visible Pane Host subtree: leaves carry
`:pane-id', `:width' and `:height', `row' nodes split left/right and
`column' nodes split up/down.  Return nil when FRAME has no Pane Host."
  (let* ((frame (or frame (selected-frame)))
         (leaf (car (herdr-layout-pane-host-windows frame)))
         (root (and (window-live-p leaf)
                    (herdr-layout-pane-host--subtree-root leaf))))
    (and (window-valid-p root)
         (herdr-layout-pane-host--geometry-node root))))

(defun herdr-layout-pane-host-frame-pane-key (&optional frame)
  "Return the stable Pane key of FRAME's first identified Pane leaf.
An unresolved placeholder leaf has no Pane key and is skipped."
  (cl-find-if
   #'identity
   (mapcar #'herdr-layout-pane-host-window-pane-key
           (herdr-layout-pane-host-windows
            (or frame (selected-frame))))))

;;;; Document size weights

(defconst herdr-layout-pane-host-default-weight 1
  "Weight used for a node without an integer `size.weight' share.")

(defvar herdr-layout-pane-host--applied-geometry nil
  "Alist of frame to the geometry Pane Host last applied from weights.
The write-back watcher consults this so applying document sizes never feeds
measured geometry back into the document.")

(defvar herdr-layout-pane-host--applied-weight-signatures nil
  "Alist of frame to the `size.weight' signature Pane Host last applied.
A structural rebuild always applies sizes.  A passive refresh of an
unchanged structure applies them only when this signature differs, which
is how a document weight that arrives after the first build still reaches
the Window tree.  Records are pruned when their frame is deleted.")

(defvar herdr-layout-pane-host--sizes-applied nil
  "Non-nil while a size application really moved a Window divider.")

(defun herdr-layout-pane-host--node-weight (node)
  "Return NODE's positive numeric `size.weight', or the default share.
Only `weight' is honoured: a node with a `px' size or without any `size'
counts as weight 1."
  (let* ((size (plist-get node :size))
         (weight
          (and (listp size)
               (or (cdr (assoc-string "weight" size))
                   (plist-get size :weight)))))
    (if (and (numberp weight) (> weight 0))
        weight
      herdr-layout-pane-host-default-weight)))

(defun herdr-layout-pane-host--weight-signature (node)
  "Return NODE's structural `size.weight' signature.
The signature records the projected split shape together with every share
that matters to a sibling group, so comparing two signatures tells whether
a passive render has to re-apply document sizes even though the Window tree
shape did not change."
  (if (herdr-layout-pane-host--leaf node)
      (list 'leaf (herdr-layout-pane-host--node-weight node))
    (let ((children (herdr-layout-pane-host--visible-children node)))
      (cond
       ((null children)
        (list 'empty (herdr-layout-pane-host--node-weight node)))
       ((or (null (herdr-layout-pane-host--split-side node))
            (= (length children) 1))
        ;; A collapsed container hands its own share to the enclosing group
        ;; and its only visible child to the next level.
        (list 'collapsed
              (herdr-layout-pane-host--node-weight node)
              (herdr-layout-pane-host--weight-signature (car children))))
       (t
        (cons (list (plist-get node :type)
                    (herdr-layout-pane-host--node-weight node))
              (mapcar #'herdr-layout-pane-host--weight-signature
                      children)))))))

(defun herdr-layout-pane-host--prune-frame-records ()
  "Drop sizing records whose frame is no longer live."
  (let ((live (lambda (cell) (frame-live-p (car cell)))))
    (setq herdr-layout-pane-host--applied-geometry
          (cl-remove-if-not live herdr-layout-pane-host--applied-geometry)
          herdr-layout-pane-host--applied-weight-signatures
          (cl-remove-if-not
           live herdr-layout-pane-host--applied-weight-signatures))))

(defun herdr-layout-pane-host--record-applied-weights (frame signature)
  "Record SIGNATURE as the `size.weight' share last applied to FRAME.
Deleted frames are forgotten here so the record cannot grow without bound."
  (herdr-layout-pane-host--prune-frame-records)
  (setf (alist-get frame
                   herdr-layout-pane-host--applied-weight-signatures)
        signature)
  ;; A frame deleted outside Layout lifecycle must not keep its sizing
  ;; record alive either.
  (unless (memq #'herdr-layout-pane-host--on-frame-deleted
                delete-frame-functions)
    (add-hook 'delete-frame-functions
              #'herdr-layout-pane-host--on-frame-deleted)))

(defun herdr-layout-pane-host--on-frame-deleted (frame)
  "Forget FRAME's Pane Host sizing records before FRAME is deleted."
  (herdr-layout-pane-host-forget-applied-geometry frame)
  (herdr-layout-pane-host-forget-applied-weights frame))

(defun herdr-layout-pane-host-frame-applied-weight-signature
    (&optional frame)
  "Return the `size.weight' signature Pane Host last applied to FRAME.
Return nil when FRAME has no Pane Host sizing record."
  (cdr (assq (or frame (selected-frame))
             herdr-layout-pane-host--applied-weight-signatures)))

(defun herdr-layout-pane-host-forget-applied-weights (&optional frame)
  "Drop FRAME's recorded `size.weight' signature."
  (setq herdr-layout-pane-host--applied-weight-signatures
        (assq-delete-all (or frame (selected-frame))
                         herdr-layout-pane-host--applied-weight-signatures)))

(defun herdr-layout-pane-host--window-size (window horizontal)
  "Return WINDOW's total size along the HORIZONTAL axis."
  (if horizontal
      (window-total-width window)
    (window-total-height window)))

(defun herdr-layout-pane-host--sibling-targets (weights total)
  "Return integer target sizes for WEIGHTS adding up to TOTAL.
Cumulative rounding keeps the ratio exact and makes the targets sum to
TOTAL, so the last sibling never needs a separate remainder."
  (let* ((sum (apply #'+ weights))
         (position 0)
         (previous 0)
         targets)
    (dolist (weight weights)
      (setq position (+ position weight))
      (let ((boundary
             (if (= position sum)
                 total
               (round (/ (* (float total) position) (float sum))))))
        (push (- boundary previous) targets)
        (setq previous boundary)))
    (nreverse targets)))

(defun herdr-layout-pane-host--resize-siblings
    (children horizontal targets)
  "Resize CHILDREN to TARGETS along the HORIZONTAL axis.
Every resize is a no-error resize, so a Window minimum size never signals
and never creates an illegal Window.  Return non-nil when each child ended
at its target."
  (cl-loop
   for child in (butlast children)
   for target in (butlast targets)
   do
   (let ((delta
          (- target
             (herdr-layout-pane-host--window-size child horizontal))))
     (unless (zerop delta)
       (setq herdr-layout-pane-host--sizes-applied t)
       (window-resize-no-error child delta horizontal))))
  (cl-every
   (lambda (child target)
     (= target (herdr-layout-pane-host--window-size child horizontal)))
   children targets))

(defun herdr-layout-pane-host--apply-sibling-sizes
    (weights slots horizontal)
  "Set SLOTS to WEIGHTS' share along the HORIZONTAL axis.
When a Window minimum size prevents the proportional split, the whole
sibling group falls back to an equal split of weight 1 per child, which is
the defined fallback.  Neither path signals or creates an illegal Window."
  (let ((total
         (cl-loop
          for slot in slots
          sum (herdr-layout-pane-host--window-size slot horizontal))))
    (or (herdr-layout-pane-host--resize-siblings
         slots horizontal
         (herdr-layout-pane-host--sibling-targets weights total))
        (progn
          (herdr-layout-pane-host--resize-siblings
           slots horizontal
           (herdr-layout-pane-host--sibling-targets
            (make-list (length slots)
                       herdr-layout-pane-host-default-weight)
            total))
          nil))))

(defun herdr-layout-pane-host--apply-node-sizes (node window)
  "Apply projected NODE's `size.weight' shares to the real WINDOW tree.
Return non-nil when NODE's children could be matched to WINDOW's split
children.  Leaf nodes and collapsed containers carry no sibling group of
their own; their weights are applied by the enclosing group, which already
measured the forwarded child as one slot."
  (cond
   ((herdr-layout-pane-host--leaf node) t)
   (t
    (let* ((side (herdr-layout-pane-host--split-side node))
           (children (herdr-layout-pane-host--visible-children node))
           (horizontal (eq side 'right)))
      (cond
       ((null children) t)
       ((or (null side) (= (length children) 1))
        ;; A collapsed container projects the same Window as its only
        ;; visible child, so weights apply deeper down that one slot.
        (herdr-layout-pane-host--apply-node-sizes
         (car children) window))
       (t
        (let ((slots (herdr-layout-pane-host--window-children window))
              (weights
               (mapcar #'herdr-layout-pane-host--node-weight children)))
          (when (= (length slots) (length children))
            ;; Equal weights are still applied: a freshly built split
            ;; chain is not an even split, while weight 1 per child is.
            (herdr-layout-pane-host--apply-sibling-sizes
             weights slots horizontal)
            (cl-every
             (lambda (child slot)
               (herdr-layout-pane-host--apply-node-sizes child slot))
             children slots)))))))))

(defun herdr-layout-pane-host--apply-sizes (node root)
  "Apply NODE's `size.weight' shares to ROOT's real Window tree.
The applied geometry is recorded so the write-back watcher can tell an
applied layout from a user resize."
  (when (window-valid-p root)
    (let ((herdr-layout-pane-host--sizes-applied nil))
      (herdr-layout-pane-host--apply-node-sizes node root)
      ;; Only a real divider move has to be shielded from write-back; an
      ;; already matching layout leaves the watcher its ordinary behavior.
      (when herdr-layout-pane-host--sizes-applied
        (let ((frame (window-frame root)))
          ;; Deleted frames must not keep their geometry record alive.
          (herdr-layout-pane-host--prune-frame-records)
          (setf (alist-get frame herdr-layout-pane-host--applied-geometry)
                (herdr-layout-pane-host-frame-geometry frame)))))))

(defun herdr-layout-pane-host-applied-geometry-p (&optional frame)
  "Return non-nil when FRAME shows exactly the geometry Pane Host applied.
`herdr-layout-pane-host--apply-sizes' records the geometry it produced from
document `size.weight' shares.  While the real Window tree still matches
that record the change came from Pane Host, not from the user, so the
layout write-back must not measure and write it back."
  (let* ((frame (or frame (selected-frame)))
         (applied
          (cdr (assq frame herdr-layout-pane-host--applied-geometry))))
    (and applied
         (equal applied
                (herdr-layout-pane-host-frame-geometry frame)))))

(defun herdr-layout-pane-host-forget-applied-geometry (&optional frame)
  "Drop FRAME's recorded applied geometry."
  (let ((frame (or frame (selected-frame))))
    (setq herdr-layout-pane-host--applied-geometry
          (assq-delete-all frame
                           herdr-layout-pane-host--applied-geometry))))

(defun herdr-layout-pane-host--window-states (windows)
  "Return WINDOWS' point and window-start as restorable records."
  (mapcar (lambda (window)
            (list window
                  (window-point window)
                  (window-start window)))
          windows))

(defun herdr-layout-pane-host--restore-window-states (states)
  "Restore point and window-start recorded by
`herdr-layout-pane-host--window-states'.  This never selects a window."
  (dolist (state states)
    (let ((window (nth 0 state))
          (point (nth 1 state))
          (start (nth 2 state)))
      (when (window-live-p window)
        (ignore-errors (set-window-start window start))
        (ignore-errors (set-window-point window point))))))

(defun herdr-layout-pane-host--render-result (result)
  "Return RESULT extended with root, selection and visible Terminal keys."
  (let* ((windows (plist-get result :windows))
         (root
          (and (window-live-p (car windows))
               (herdr-layout-pane-host--subtree-root (car windows))))
         (selected (selected-window))
         (selected-pane-key
          (and (memq selected windows)
               (herdr-layout-pane-host-window-pane-key selected))))
    (append result
            (list :root root
                  :selected selected
                  :selected-pane-key selected-pane-key
                  :visible-terminal-keys
                  (herdr-layout-pane-host--visible-terminal-keys
                   windows)))))

(defun herdr-layout-pane-host--fallback-result
    (node anchor resolver)
  "Return a one-window result for NODE when its structure cannot fit.
ANCHOR is reused when it is already a Pane Host or scratch window.  A user
file window is split once so the fallback never overwrites user content."
  (unless (window-live-p anchor)
    (signal 'herdr-layout-pane-host-error
            (list "Pane Host fallback has no live anchor" anchor)))
  (let* ((leaf
          (or (herdr-layout-pane-host--first-resolvable-leaf
               node resolver)
              (herdr-layout-pane-host--empty-pane node)))
         (user-window
          (with-current-buffer (window-buffer anchor)
            (and (not (equal (buffer-name) "*scratch*"))
                 (not (eq (buffer-local-value
                           'herdr-layout-pane-host-placeholder-role
                           (current-buffer))
                          'placeholder))
                 (not (herdr-layout-pane-host-window-p anchor)))))
         (window
          (if user-window
              (let ((window-min-width window-safe-min-width)
                    (window-min-height window-safe-min-height))
                (split-window anchor nil 'right))
            anchor))
         (display (herdr-layout-pane-host--buffer leaf resolver)))
    (herdr-layout-pane-host--configure-window
     window leaf (car display))
    (list :windows (list window)
          :requests
          (and (eq (cdr display) 'placeholder)
               (list (herdr-layout-pane-host--leaf-request
                      window leaf)))
          :fallback t)))

(cl-defun herdr-layout-pane-host-render
    (frame node &key anchor terminal-buffer-function _selected-pane-key)
  "Render projected Pane NODE into FRAME without inventing focus.

TERMINAL-BUFFER-FUNCTION receives one stable Terminal key and returns a live
Terminal buffer or nil.  ANCHOR is an existing central or Pane Host window.
Repeated renders with the same projected shape reuse the same Window
objects.  A structural rebuild anchors on the existing Pane Host root's
first leaf, not on the selected Pane leaf.  If a Pane Host leaf was selected
before that rebuild, the rebuilt Window with the same stable Pane key is
selected again so the user's focus survives; no other selection is made.
The renderer returns :root, :windows, :requests, :visible-terminal-keys,
:selected and :selected-pane-key.  New Pane selections use
`herdr-layout-pane-host-focus-pane'.  The old `:selected-pane-key' keyword
is accepted for callers of the pre-repair API but has no selection effect.

A structural build is transactional: every window it creates is tracked.
If Emacs refuses a split or any part of the build signals, exactly those
windows are deleted and a one-Pane fallback is configured in the existing
anchor.  A failed build never leaves unowned split windows behind."
  (unless (frame-live-p frame)
    (signal 'herdr-layout-pane-host-error
            (list "Pane Host frame is not live" frame)))
  (herdr-layout-pane-host--without-focus-feedback
    (with-selected-frame frame
      (let* ((pane-windows (herdr-layout-pane-host-windows frame))
             (existing-root
              (and pane-windows
                   (herdr-layout-pane-host--subtree-root
                    (car pane-windows))))
             (unchanged
              (and existing-root
                   (equal (herdr-layout-pane-host--node-shape node)
                          (herdr-layout-pane-host--window-shape
                           existing-root))))
             (weight-signature
              (herdr-layout-pane-host--weight-signature node))
             (weight-changed
              (not (equal
                    weight-signature
                    (herdr-layout-pane-host-frame-applied-weight-signature
                     frame))))
             (selected (frame-selected-window frame))
             (selected-pane-key
              (herdr-layout-pane-host-window-pane-key selected))
             (original-anchor
              (cond
               ((and existing-root
                     (herdr-layout-pane-host--first-leaf
                      existing-root))
                (herdr-layout-pane-host--first-leaf existing-root))
               ((and (window-live-p selected)
                     (herdr-layout-pane-host-window-p selected))
                selected)
               ((and (window-live-p anchor)
                     (eq (window-frame anchor) frame))
                anchor)
               (t
                (herdr-layout-pane-host--central-anchor frame))))
             (herdr-layout-pane-host--created-windows nil)
             (herdr-layout-pane-host--track-created-windows t)
             result)
        (condition-case err
            (progn
              (cond
               (unchanged
                ;; A passive refresh may rewrite placeholder buffer text,
                ;; so keep every Pane Host Window's point and window-start
                ;; across it.  The refresh itself never selects a Window.
                (let ((states
                       (herdr-layout-pane-host--window-states
                        (herdr-layout-pane-host-windows frame))))
                  (setq result
                        (herdr-layout-pane-host--refresh-node
                         node existing-root terminal-buffer-function))
                  (herdr-layout-pane-host--restore-window-states states)))
               ;; A structural change that only grows or reshapes existing
               ;; branches is reconciled in place.  This preserves the
               ;; Pane Host root, unchanged siblings and any selected
               ;; Window instead of flattening the rebuilt tree.
               ((and existing-root
                     (herdr-layout-pane-host--reconcilable-p
                      node existing-root))
                (setq result
                      (herdr-layout-pane-host--reconcile-node
                       node existing-root terminal-buffer-function)))
               (t
                (let ((anchor original-anchor))
                  ;; Do not overwrite a selected user file when a Pane
                  ;; Host subtree has to be introduced into a frame that
                  ;; has none.
                  (when (and
                         (null pane-windows)
                         (window-live-p anchor)
                         (with-current-buffer (window-buffer anchor)
                           (and (not (equal (buffer-name) "*scratch*"))
                                (not (eq (buffer-local-value
                                          'herdr-layout-pane-host-placeholder-role
                                          (current-buffer))
                                         'placeholder)))))
                    (let ((window-min-width window-safe-min-width)
                          (window-min-height window-safe-min-height))
                      (setq anchor (split-window anchor nil 'right)))
                    (push anchor herdr-layout-pane-host--created-windows))
                  (herdr-layout-pane-host-clear-frame frame anchor)
                  (setq result
                        (herdr-layout-pane-host--build-node
                         node anchor terminal-buffer-function)))))
              ;; A structural change rebuilt or reconciled the Window tree
              ;; from the document, so a newly built Pane Host takes its
              ;; sibling sizes from the document's `size.weight' shares.
              ;; A passive refresh with unchanged weights never touches
              ;; sizes, Window identity, point, window-start or focus.
              (when (or (not unchanged) weight-changed)
                (let ((windows (plist-get result :windows)))
                  (when (window-live-p (car windows))
                    (herdr-layout-pane-host--apply-sizes
                     node
                     (herdr-layout-pane-host--subtree-root
                      (car windows)))
                    (herdr-layout-pane-host--record-applied-weights
                     frame weight-signature))))
              ;; Deleting a selected Pane leaf during the rebuild must not
              ;; lose the user's focus: select the rebuilt window for the
              ;; same stable Pane key.  The anchor remains structural.
              (when (and (not unchanged) selected-pane-key)
                (let ((replacement
                       (cl-find-if
                        (lambda (window)
                          (equal
                           selected-pane-key
                           (herdr-layout-pane-host-window-pane-key window)))
                        (plist-get result :windows))))
                  (when (and (window-live-p replacement)
                             (not (eq replacement
                                      (frame-selected-window frame))))
                    (select-window replacement t))))
              (herdr-layout-pane-host--render-result result))
          (error
           (if (or herdr-layout-pane-host--created-windows
                   (not unchanged))
               (progn
                 (herdr-layout-pane-host--rollback-created-windows)
                 ;; A reconcile failure can leave older Pane Host leaves
                 ;; that were not created by this render.  Remove them too;
                 ;; the fallback must be the only owned window left.
                 (herdr-layout-pane-host-clear-frame
                  frame original-anchor)
                 (setq result
                       (herdr-layout-pane-host--fallback-result
                        node original-anchor terminal-buffer-function))
                 (herdr-layout-pane-host--render-result result))
             (signal (car err) (cdr err)))))))))

(defun herdr-layout-pane-host-bind-buffer
    (frame pane-key buffer)
  "Display terminal BUFFER in FRAME's Pane Host windows for PANE-KEY."
  (unless (buffer-live-p buffer)
    (signal 'herdr-layout-pane-host-error
            (list "Terminal buffer is not live" buffer)))
  (herdr-layout-pane-host--without-focus-feedback
    (let (windows)
      (dolist (window
               (herdr-layout-pane-host-windows frame))
        (when (equal pane-key
                     (herdr-layout-pane-host-window-pane-key window))
          (set-window-dedicated-p window nil)
          (unless (eq (window-buffer window) buffer)
            (set-window-buffer window buffer))
          (set-window-dedicated-p window t)
          (push window windows)))
      (nreverse windows))))

(defun herdr-layout-pane-host-focus-pane (frame pane-key)
  "Select FRAME's Pane Host window for PANE-KEY, or return nil.
This is the only Pane Host operation that selects a Window; callers must
represent an explicit selection intent."
  (let ((window
         (cl-find-if
          (lambda (candidate)
            (equal pane-key
                   (herdr-layout-pane-host-window-pane-key candidate)))
          (herdr-layout-pane-host-windows frame))))
    (when (window-live-p window)
      (select-window window t)
      window)))

(defun herdr-layout-pane-host-resize-requests (&optional frame)
  "Return current Terminal resize requests for FRAME's Pane Host windows."
  (mapcar
   (lambda (window)
     (let ((terminal-key
            (herdr-layout-pane-host-window-terminal-key window))
           (size (herdr-layout-pane-host--body-size window)))
       (list :pane-key
             (copy-tree
              (herdr-layout-pane-host-window-pane-key window) t)
             :terminal-key (copy-tree terminal-key t)
             :columns (car size)
             :rows (cdr size))))
   (cl-remove-if-not
    #'herdr-layout-pane-host-window-terminal-key
    (herdr-layout-pane-host-windows frame))))

(defun herdr-layout-pane-host-focused-pane-key (&optional frame)
  "Return the Pane key for FRAME's selected Pane Host window, or nil."
  (let ((frame (or frame (selected-frame))))
    (and (window-live-p (frame-selected-window frame))
         (herdr-layout-pane-host-window-pane-key
          (frame-selected-window frame)))))

(provide 'herdr-layout-pane-host)

;;; herdr-layout-pane-host.el ends here
