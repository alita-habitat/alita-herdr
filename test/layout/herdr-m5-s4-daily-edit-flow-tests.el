;;; herdr-m5-s4-daily-edit-flow-tests.el --- M5-S4 item 6 tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Item 6 coverage for the daily editing flow: terminal focus, the existing
;; `*File Tree*' from `M-k M-b', opening a file that keeps its own major
;; mode, hiding the tree back to the pre-tree terminal, focused-terminal CWD
;; following, file focus not moving the tree root, and returning to the
;; terminal with focus, CWD, tree root and Pane layout intact.
;;
;; The real `alita-file-tree' plugin is loaded from the explicit test dependency so batch
;; compilation does not depend on the Vault layout.  The tests use real
;; windows on the selected (batch) frame and a real Pane Host built from a
;; projected Pane row, but no Core, socket watcher, timer or GUI event.
;; Markdown itself is not installed in this batch environment; a local
;; derived mode stands in for the Vault's Markdown major mode, proving that
;; the tree leaves the file's own `auto-mode-alist' major mode untouched.

;;; Code:

(require 'ert)
(require 'herdr-test-helper)
(require 'cl-lib)
(require 'seq)
(require 'herdr-layout)
(require 'herdr-layout-file-tree)
(require 'herdr-layout-pane-host)

(declare-function file-tree-activate-line "file-tree" ())
(declare-function file-tree-find-child "file-tree" (directory path))

(defvar file-tree-follow-timer)
(defvar file-tree-root-widget)

(define-derived-mode herdr-m5-s4-markdown-mode text-mode "HerdrMd"
  "Stand-in for the Vault's Markdown major mode in batch tests.")

(defvar herdr-m5-s4--markdown-mode-alist-entry
  '("\\.md\\'" . herdr-m5-s4-markdown-mode)
  "Local `auto-mode-alist' entry used for Markdown flow tests.")

(defun herdr-m5-s4--normalize (path)
  "Return PATH as an absolute directory name for comparisons."
  (file-name-as-directory (expand-file-name path)))

(defun herdr-m5-s4--pane (pane-id address)
  "Return a projected Terminal Pane PANE-ID for terminal ADDRESS."
  (list :node-id pane-id
        :type 'block
        :pane-p t
        :display-p t
        :hidden nil
        :children nil
        :floating nil
        :pane-key (list :machine-id "m5-s4"
                        :space-id "space"
                        :tab-id "tab"
                        :pane-id pane-id)
        :pane-id pane-id
        :display-title pane-id
        :content-type 'terminal
        :terminal-address address
        :terminal-key (list :machine-id "m5-s4" :address address)
        :binding-status 'missing
        :size nil))

(defun herdr-m5-s4--row ()
  "Return a projected Pane row with two terminal Panes."
  (list :node-id "m5-s4-root"
        :type 'row
        :pane-p nil
        :display-p t
        :hidden nil
        :children (list (herdr-m5-s4--pane "pane-a" "t1")
                        (herdr-m5-s4--pane "pane-b" "t2"))
        :floating nil
        :size nil))

(defun herdr-m5-s4--pane-window (frame pane-id)
  "Return FRAME's Pane Host Window for PANE-ID."
  (seq-find
   (lambda (window)
     (equal pane-id
            (plist-get
             (herdr-layout-pane-host-window-pane-key window)
             :pane-id)))
   (herdr-layout-pane-host-windows frame)))

(defun herdr-m5-s4--leaf-pane-ids (frame)
  "Return FRAME's Pane Host leaf Pane ids in structural order."
  (let (ids)
    (cl-labels ((walk (node)
                  (if (plist-get node :type)
                      (mapc #'walk (plist-get node :children))
                    (push (plist-get node :pane-id) ids))))
      (let ((geometry (herdr-layout-pane-host-frame-geometry frame)))
        (when geometry
          (walk geometry))))
    (nreverse ids)))

(defun herdr-m5-s4--terminal-buffers (layout)
  "Return a terminal-key resolver for LAYOUT's bound buffers."
  (lambda (terminal-key)
    (and (listp terminal-key)
         (let ((address (plist-get terminal-key :address)))
           (and address
                (plist-get
                 (gethash address
                          (herdr-layout-ui-terminals
                           (herdr-layout--state layout)))
                 :buffer))))))

(defun herdr-m5-s4--same-windows-p (expected actual)
  "Return non-nil when EXPECTED and ACTUAL hold the same live windows.
`window-list' cycles from the selected Window, so compare membership rather
than list order; structural order is asserted through the Pane geometry."
  (and (= (length expected) (length actual))
       (seq-every-p (lambda (window) (memq window actual)) expected)))

(defun herdr-m5-s4--open-tree-row (path)
  "Select PATH's row in the visible tree and activate it like RET."
  (let* ((window (herdr-layout-file-tree-visible-p (selected-frame)))
         (buffer (and window (window-buffer window))))
    (unless (window-live-p window)
      (error "File tree is not visible"))
    (select-window window)
    (with-current-buffer buffer
      (unless file-tree-root-widget
        (error "File tree has no root widget"))
      (let ((entry (file-tree-find-child file-tree-root-widget path)))
        (unless entry
          (error "File tree has no row for %s" path))
        (goto-char (widget-get entry :from))
        (file-tree-activate-line)))))

(defun herdr-m5-s4--kill-tree-buffer ()
  "Kill the adapter's tree buffer and cancel its follow timer."
  (let ((buffer (get-buffer herdr-layout-file-tree-buffer-name)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (boundp 'file-tree-follow-timer)
                   (timerp file-tree-follow-timer))
          (cancel-timer file-tree-follow-timer)
          (setq file-tree-follow-timer nil)))
      (kill-buffer buffer))))

(defun herdr-m5-s4--kill-root-buffers (root)
  "Kill file buffers visiting files under ROOT."
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (let ((file (buffer-local-value 'buffer-file-name buffer)))
        (when (and file (file-in-directory-p file root))
          (with-current-buffer buffer
            (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(defmacro herdr-m5-s4--with-flow (&rest body)
  "Run BODY with a Herdr frame, a two-Pane host and a temp BODY root.
Bindings: FRAME, ROOT, NESTED, OTHER, MARKDOWN-FILE, C-FILE, LINKED-FILE,
LAYOUT, T1-BUFFER, T2-BUFFER, T1-WINDOW and T2-WINDOW."
  (declare (indent 0) (debug t))
  `(let* ((frame (selected-frame))
          (configuration (current-window-configuration))
          (root (make-temp-file "herdr-m5-s4-flow-" t))
          (nested (file-name-as-directory
                   (expand-file-name "nested" root)))
          (other (file-name-as-directory
                  (expand-file-name "other" root)))
          (markdown-file (expand-file-name "notes.md" root))
          (c-file (expand-file-name "peer.c" root))
          (linked-file (expand-file-name "linked.md" root))
          (layout (herdr-layout-create 'herdr-m5-s4-daily-flow))
          (t1-buffer (get-buffer-create " *Herdr M5-S4 t1*"))
          (t2-buffer (get-buffer-create " *Herdr M5-S4 t2*"))
          t1-window)
     (herdr-test--require-file-tree)
     (make-directory nested t)
     (make-directory other t)
     (write-region "[[linked]]\n" nil markdown-file nil 'silent)
     (write-region "int main(void) { return 0; }\n"
                   nil c-file nil 'silent)
     (write-region "# linked\n" nil linked-file nil 'silent)
     (dolist (buffer (list t1-buffer t2-buffer))
       (with-current-buffer buffer
         (fundamental-mode)))
     (unwind-protect
         (progn
           (delete-other-windows)
           (herdr-layout-bind-terminal-buffer layout "t1" t1-buffer)
           (herdr-layout-bind-terminal-buffer layout "t2" t2-buffer)
           (herdr-layout-sync-terminals
            layout
            (list (list :address "t1" :state 'live :cwd root)
                  (list :address "t2" :state 'live :cwd other))
            :seq 1 :connection-generation 1 :subscription-epoch 1)
           (herdr-layout-activate-frame layout frame)
           (herdr-layout-pane-host-render
            frame (herdr-m5-s4--row)
            :terminal-buffer-function
            (herdr-m5-s4--terminal-buffers layout))
           (setq t1-window (herdr-m5-s4--pane-window frame "pane-a"))
           (dolist (window (window-list frame 'no-minibuffer))
             (herdr-layout-register-window layout window frame))
           (herdr-layout-focus-window layout t1-window)
           ,@body)
       (herdr-m5-s4--kill-tree-buffer)
       (remhash frame herdr-layout-file-tree--return-focus)
       (when (frame-live-p frame)
         (ignore-errors (herdr-layout-pane-host-reset-frame frame))
         (ignore-errors (herdr-layout-deactivate-frame frame)))
       (herdr-m5-s4--kill-root-buffers root)
       (when (frame-live-p frame)
         (ignore-errors (set-window-configuration configuration)))
       (dolist (buffer (list t1-buffer t2-buffer))
         (when (buffer-live-p buffer)
           (kill-buffer buffer)))
       (dolist (buffer (buffer-list))
         (with-current-buffer buffer
           (when (eq herdr-layout-pane-host-placeholder-role
                     'placeholder)
             (kill-buffer buffer))))
       (delete-directory root t))))

(defun herdr-m5-s4--sync-focus (layout)
  "Record the selected Window as LAYOUT's focus.
In interactive use `window-selection-change-functions' does this on the next
redisplay; batch tests make the same step explicit."
  (herdr-layout-focus-window layout (selected-window)))

;;; Open a file from the tree

(ert-deftest herdr-m5-s4-tree-open-file-keeps-major-modes ()
  "RET on a tree row opens the file with its own Markdown/C major mode."
  :tags '(file-tree)
  (herdr-m5-s4--with-flow
    (let ((auto-mode-alist
           (cons herdr-m5-s4--markdown-mode-alist-entry
                 auto-mode-alist))
          editor-buffer)
      (herdr-layout-show-tree layout root)
      (should (eq (selected-window)
                  (herdr-layout-file-tree-visible-p frame)))
      (herdr-m5-s4--open-tree-row markdown-file)
      (herdr-m5-s4--sync-focus layout)
      (setq editor-buffer (window-buffer (selected-window)))
      (should (equal (buffer-file-name editor-buffer) markdown-file))
      (with-current-buffer editor-buffer
        (should (eq major-mode 'herdr-m5-s4-markdown-mode)))
      (should (eq 'file (herdr-layout-window-role
                         layout (selected-window))))
      (should (herdr-layout-file-tree-visible-p frame))
      (should (equal (herdr-m5-s4--normalize root)
                     (herdr-layout-tree-root layout)))

      ;; A second tree selection opens C with `c-mode' from the built-in
      ;; `auto-mode-alist' entry.
      (select-window (herdr-layout-file-tree-visible-p frame))
      (herdr-m5-s4--open-tree-row c-file)
      (herdr-m5-s4--sync-focus layout)
      (setq editor-buffer (window-buffer (selected-window)))
      (should (equal (buffer-file-name editor-buffer) c-file))
      (with-current-buffer editor-buffer
        (should (eq major-mode 'c-mode))))))

(ert-deftest herdr-m5-s4-hide-tree-restores-terminal-and-keeps-file ()
  "Hiding the tree restores the pre-tree terminal focus and keeps the file."
  :tags '(file-tree)
  (herdr-m5-s4--with-flow
    (let ((auto-mode-alist
           (cons herdr-m5-s4--markdown-mode-alist-entry
                 auto-mode-alist))
          editor-buffer
          editor-window)
      (herdr-layout-show-tree layout root)
      (herdr-m5-s4--open-tree-row markdown-file)
      (herdr-m5-s4--sync-focus layout)
      (setq editor-window (selected-window)
            editor-buffer (window-buffer editor-window))
      (should (eq (herdr-layout-window-role layout editor-window) 'file))
      (herdr-layout-hide-tree layout)
      (should (eq (selected-window) t1-window))
      (should-not (herdr-layout-file-tree-visible-p frame))
      (should (buffer-live-p editor-buffer))
      (should (file-exists-p markdown-file))
      (should (eq (herdr-layout-window-role layout t1-window) 'terminal))
      (should (equal (herdr-m5-s4--normalize root)
                     (herdr-layout-tree-root layout))))))

;;; Terminal CWD, file focus and tree root

(ert-deftest herdr-m5-s4-tree-follows-focused-terminal-cwd ()
  "A focused terminal `cd' moves the root; a file focus does not."
  :tags '(file-tree)
  (herdr-m5-s4--with-flow
    (let ((auto-mode-alist
           (cons herdr-m5-s4--markdown-mode-alist-entry
                 auto-mode-alist))
          (t2-window (herdr-m5-s4--pane-window frame "pane-b"))
          editor-window)
      (herdr-layout-show-tree layout root)
      (herdr-m5-s4--open-tree-row markdown-file)
      (herdr-m5-s4--sync-focus layout)
      (setq editor-window (selected-window))
      (should (eq 'file (herdr-layout-window-role layout editor-window)))

      ;; The focused terminal changes directory: follow mode moves the root
      ;; and the existing tree UI.
      (herdr-layout-focus-window layout t1-window)
      (herdr-layout-sync-terminals
       layout
       (list (list :address "t1" :state 'live :cwd nested)
             (list :address "t2" :state 'live :cwd other))
       :seq 2 :connection-generation 1 :subscription-epoch 1)
      (should (equal (herdr-m5-s4--normalize nested)
                     (herdr-layout-tree-root layout)))
      (should (eq (selected-window) t1-window))
      (with-current-buffer (herdr-layout-file-tree-buffer)
        (should (equal (herdr-m5-s4--normalize nested)
                       (herdr-m5-s4--normalize default-directory))))

      ;; A file focus keeps the last focused terminal root while background
      ;; terminals change directory.
      (select-window editor-window)
      (herdr-layout-focus-window layout editor-window)
      (herdr-layout-sync-terminals
       layout
       (list (list :address "t1" :state 'live :cwd nested)
             (list :address "t2" :state 'live :cwd root))
       :seq 3 :connection-generation 1 :subscription-epoch 1)
      (should (equal (herdr-m5-s4--normalize nested)
                     (herdr-layout-tree-root layout)))
      (herdr-layout-sync-terminals
       layout
       (list (list :address "t1" :state 'live :cwd other)
             (list :address "t2" :state 'live :cwd root))
       :seq 4 :connection-generation 1 :subscription-epoch 1)
      (should (equal (herdr-m5-s4--normalize nested)
                     (herdr-layout-tree-root layout)))
      (should (eq (selected-window) editor-window))

      ;; Selecting the background terminal makes it focused and follows it.
      (herdr-layout-focus-window layout t2-window)
      (herdr-layout-sync-terminals
       layout
       (list (list :address "t1" :state 'live :cwd other)
             (list :address "t2" :state 'live :cwd nested))
       :seq 5 :connection-generation 1 :subscription-epoch 1)
      (should (equal (herdr-m5-s4--normalize nested)
                     (herdr-layout-tree-root layout)))

      ;; Returning to the file window keeps the last focused terminal root.
      (select-window editor-window)
      (herdr-layout-focus-window layout editor-window)
      (herdr-layout-sync-terminals
       layout
       (list (list :address "t1" :state 'live :cwd root)
             (list :address "t2" :state 'live :cwd other))
       :seq 6 :connection-generation 1 :subscription-epoch 1)
      (should (equal (herdr-m5-s4--normalize nested)
                     (herdr-layout-tree-root layout))))))

;;; Returning to the terminal

(ert-deftest herdr-m5-s4-return-to-terminal-preserves-layout ()
  "File -> terminal keeps focus, CWD, tree root and the Pane layout."
  :tags '(file-tree)
  (herdr-m5-s4--with-flow
    (let ((auto-mode-alist
           (cons herdr-m5-s4--markdown-mode-alist-entry
                 auto-mode-alist))
          (t2-window (herdr-m5-s4--pane-window frame "pane-b"))
          pane-windows
          pane-ids
          editor-window)
      (setq pane-windows (herdr-layout-pane-host-windows frame)
            pane-ids (herdr-m5-s4--leaf-pane-ids frame))
      (should (equal '("pane-a" "pane-b") pane-ids))

      (herdr-layout-show-tree layout root)
      (herdr-m5-s4--open-tree-row markdown-file)
      (herdr-m5-s4--sync-focus layout)
      (setq editor-window (selected-window))
      (should (eq 'file (herdr-layout-window-role layout editor-window)))
      (herdr-layout-hide-tree layout)

      ;; Back on the terminal: same window, same CWD, same root, same Panes.
      (should (eq (selected-window) t1-window))
      (should (eq 'terminal (herdr-layout-window-role layout t1-window)))
      (should (equal (herdr-m5-s4--normalize root)
                     (herdr-layout-terminal-cwd layout "t1")))
      (should (equal (herdr-m5-s4--normalize root)
                     (herdr-layout-tree-root layout)))
      (should (herdr-m5-s4--same-windows-p
               pane-windows
               (herdr-layout-pane-host-windows frame)))
      (should (equal pane-ids (herdr-m5-s4--leaf-pane-ids frame)))
      (should (buffer-live-p (window-buffer editor-window)))

      ;; Selecting the second terminal keeps the Pane layout and follows its
      ;; CWD without moving or duplicating the file buffer.
      (herdr-layout-focus-window layout t2-window)
      (should (eq (selected-window) t2-window))
      (should (equal (herdr-m5-s4--normalize other)
                     (herdr-layout-tree-root layout)))
      (should (herdr-m5-s4--same-windows-p
               pane-windows
               (herdr-layout-pane-host-windows frame)))
      (should (equal pane-ids (herdr-m5-s4--leaf-pane-ids frame)))
      (switch-to-buffer (window-buffer editor-window))
      (should (get-file-buffer markdown-file)))))

;;; No second wikilink parser in the tree layer

(ert-deftest herdr-m5-s4-tree-adapter-delegates-file-navigation ()
  "The file-tree adapter adds no file opening or wikilink parser.
Opening a selected file stays owned by the existing `file-tree' action and
Markdown `[[links]]' stay owned by `alita-herdr-open-file-at-point'."
  (let* ((adapter
          (expand-file-name
           "src/layout/herdr-layout-file-tree.el"
           (herdr-test--project-root)))
         (source
          (with-temp-buffer
            (insert-file-contents adapter)
            (buffer-string))))
    (dolist (forbidden '("\\[\\[" "wikilink" "markdown-follow" "find-file"
                         "dired"))
      (should-not (string-match-p forbidden source)))
    ;; The existing package still owns the UI, the tree widgets and the
    ;; editor window; the adapter only supplies root and focus policy.
    (should (string-match-p "file-tree-show-directory" source))
    (should (string-match-p "file-tree-show-sidebar" source))
    (should (string-match-p "file-tree-sync-watches" source))))

(provide 'herdr-m5-s4-daily-edit-flow-tests)
;;; herdr-m5-s4-daily-edit-flow-tests.el ends here
