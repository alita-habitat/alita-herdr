;;; herdr-layout-file-tree-tests.el --- Existing file-tree adapter ERT -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure adapter/UI tests for Slice B.  They use the real local `alita-file-tree'
;; package and real Emacs windows, but no Core, socket watcher or polling.
;; Layout activation is simulated by installing the frame's Layout
;; parameter and stubbing `herdr-layout-frame-mode-active-p', so the tests
;; never touch the retired `*Herdr files*' renderer.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'herdr-layout)
(require 'herdr-layout-file-tree)

;; The local file-tree package lives beside the Herdr source tree in the
;; Vault, not on Herdr's own load-path.  Load it lazily at test runtime so
;; batch compilation does not depend on the Vault layout.
(declare-function alita-file-tree-schedule-follow "file-tree" (frame &optional force))
(declare-function alita-file-tree-follow-editor "file-tree" (sidebar force))
(declare-function alita-file-tree-reveal-path "file-tree" (path sidebar))

(defvar alita-file-tree-follow-timer)
(defvar alita-file-tree-followed-file)
(defvar alita-file-tree-root-widget)

(require 'herdr-test-helper)

(defun herdr-layout-file-tree-test--adapter-file ()
  "Return the adapter source path."
  (expand-file-name "src/layout/herdr-layout-file-tree.el"
                    (herdr-test--project-root)))

(defun herdr-layout-file-tree-test--ui-config-file ()
  "Return the explicit personal UI configuration source path."
  (expand-file-name "ui/alita-ui.el"
                    (herdr-test--external-path "HERDR_TEST_EMACS_CONFIG")))

(defun herdr-layout-file-tree-test--normalize (path)
  "Return PATH as an absolute directory name for comparisons."
  (file-name-as-directory (expand-file-name path)))

(defun herdr-layout-file-tree-test--tree-buffer ()
  "Return the adapter's live tree buffer, or nil."
  (let ((buffer (get-buffer herdr-layout-file-tree-buffer-name)))
    (and (buffer-live-p buffer) buffer)))

(defun herdr-layout-file-tree-test--cancel-follow-timer (buffer)
  "Cancel BUFFER's pending file-tree follow timer, if any."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (timerp alita-file-tree-follow-timer)
        (cancel-timer alita-file-tree-follow-timer))
      (setq alita-file-tree-follow-timer nil))))

(defun herdr-layout-file-tree-test--cleanup-tree ()
  "Remove the tree's window, timer and buffer without touching user files."
  (let ((buffer (herdr-layout-file-tree-test--tree-buffer)))
    (when buffer
      (herdr-layout-file-tree-test--cancel-follow-timer buffer)
      (dolist (window (window-list (selected-frame) 'no-minibuffer))
        (when (eq (window-buffer window) buffer)
          (when (window-parameter window 'window-side)
            (ignore-errors (delete-window window)))))
      (kill-buffer buffer))))

(defmacro herdr-layout-file-tree-test--with-tree (&rest body)
  "Run BODY with FRAME, ROOT, NESTED, FILE, FILE-BUFFER and LAYOUT bound."
  (declare (indent 0) (debug t))
  `(progn
     (herdr-test--require-file-tree)
     (let* ((frame (selected-frame))
          (configuration (current-window-configuration))
          (root (make-temp-file "herdr-layout-file-tree-test-" t))
          (nested (file-name-as-directory
                   (expand-file-name "nested" root)))
          (file (expand-file-name "note.txt" root))
          (layout (herdr-layout-create 'herdr-layout-file-tree-test))
          file-buffer)
     (make-directory nested t)
     (write-region "note\n" nil file nil 'silent)
     (setq file-buffer (find-file-noselect file))
     (unwind-protect
         (progn
           (delete-other-windows)
           (switch-to-buffer file-buffer)
           (let ((origin (selected-window)))
             (ignore origin layout)
             ,@body))
       (set-frame-parameter frame 'herdr-layout nil)
       (remhash frame herdr-layout-file-tree--return-focus)
       (when (frame-live-p frame)
         (ignore-errors (set-window-configuration configuration)))
       (herdr-layout-file-tree-test--cleanup-tree)
       (when (buffer-live-p file-buffer)
         (kill-buffer file-buffer))
       (delete-directory root t)))))

(defmacro herdr-layout-file-tree-test--with-herdr-frame (layout &rest body)
  "Run BODY with LAYOUT installed as the selected frame's Herdr frame.
`herdr-layout-frame-mode-active-p' is simulated for that frame only."
  (declare (indent 1) (debug t))
  `(let ((frame (selected-frame)))
     (set-frame-parameter frame 'herdr-layout ,layout)
     (unwind-protect
         (cl-letf (((symbol-function 'herdr-layout-frame-mode-active-p)
                    (lambda (&optional candidate)
                      (eq (or candidate (selected-frame)) frame))))
           ,@body)
       (set-frame-parameter frame 'herdr-layout nil))))

(defmacro herdr-layout-file-tree-test--with-layout-root (root &rest body)
  "Run BODY with Layout's tree root stubbed to ROOT."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'herdr-layout-tree-root)
              (lambda (_layout) ,root)))
     ,@body))

;;; Buffer reuse and open focus

(ert-deftest herdr-layout-file-tree-open-reuses-existing-tree ()
  "Opening displays the existing `*File Tree*' buffer and focuses it."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-test--with-herdr-frame layout
      (let ((legacy-before (get-buffer " *Herdr files*")))
        (herdr-layout-file-tree-test--with-layout-root root
          (herdr-layout-file-tree-open layout frame))
        (let ((tree-window (herdr-layout-file-tree-visible-p frame))
              (buffer (herdr-layout-file-tree-test--tree-buffer)))
          (should (window-live-p tree-window))
          (should (eq (selected-window) tree-window))
          (should (eq (window-buffer tree-window) buffer))
          (should (equal (buffer-name buffer) "*File Tree*"))
          (with-current-buffer buffer
            (should (eq major-mode 'alita-file-tree-mode))
            (should (equal (herdr-layout-file-tree-test--normalize
                            default-directory)
                           (herdr-layout-file-tree-test--normalize root)))
            (should alita-file-tree-root-widget))
          (should (eq legacy-before (get-buffer " *Herdr files*"))))))))

(ert-deftest herdr-layout-file-tree-open-uses-explicit-root ()
  "The adapter injects an explicit root instead of consulting the editor."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-test--with-herdr-frame layout
      (herdr-layout-file-tree-test--with-layout-root root
        (herdr-layout-file-tree-open layout frame nested))
      (with-current-buffer (herdr-layout-file-tree-test--tree-buffer)
        (should (equal (herdr-layout-file-tree-test--normalize
                        default-directory)
                       (herdr-layout-file-tree-test--normalize nested)))))))

;;; Hide and focus restoration

(ert-deftest herdr-layout-file-tree-hide-restores-live-focus ()
  "Hiding returns to the window that was selected before opening."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-test--with-herdr-frame layout
      (herdr-layout-file-tree-test--with-layout-root root
        (herdr-layout-file-tree-open layout frame))
      (should (eq (selected-window)
                  (herdr-layout-file-tree-visible-p frame)))
      (herdr-layout-file-tree-hide layout frame)
      (should (eq (selected-window) origin))
      (should-not (herdr-layout-file-tree-visible-p frame)))))

(ert-deftest herdr-layout-file-tree-reopen-refreshes-focus-snapshot ()
  "A manual close followed by reopen records the new live focus."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-test--with-herdr-frame layout
      (herdr-layout-file-tree-test--with-layout-root root
        (herdr-layout-file-tree-open layout frame))
      (delete-window (herdr-layout-file-tree-visible-p frame))
      (let ((new-origin (split-window origin nil 'right)))
        (select-window new-origin)
        (herdr-layout-file-tree-test--with-layout-root root
          (herdr-layout-file-tree-open layout frame))
        (herdr-layout-file-tree-hide layout frame)
        (should (eq (selected-window) new-origin))
        (should-not (herdr-layout-file-tree-visible-p frame))))))

(ert-deftest herdr-layout-file-tree-hide-falls-back-to-live-window ()
  "Hiding tolerates a deleted origin window and selects a live fallback."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-test--with-herdr-frame layout
      (let ((fallback (split-window origin nil 'right)))
        (select-window origin)
        (herdr-layout-file-tree-test--with-layout-root root
          (herdr-layout-file-tree-open layout frame))
        (should (eq (selected-window)
                    (herdr-layout-file-tree-visible-p frame)))
        (delete-window origin)
        (herdr-layout-file-tree-hide layout frame)
        (should (window-live-p (selected-window)))
        (should (eq (selected-window) fallback))
        (should-not (herdr-layout-file-tree-visible-p frame))))))

;;; Root injection and passive refresh

(ert-deftest herdr-layout-file-tree-root-update-preserves-focus ()
  "Updating the visible root never moves focus from an editor or the tree."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-test--with-herdr-frame layout
      (herdr-layout-file-tree-test--with-layout-root root
        (herdr-layout-file-tree-open layout frame))
      (let ((tree-window (herdr-layout-file-tree-visible-p frame)))
        (select-window origin)
        (herdr-layout-file-tree-set-root layout nested frame)
        (should (eq (selected-window) origin))
        (with-current-buffer (herdr-layout-file-tree-test--tree-buffer)
          (should (equal (herdr-layout-file-tree-test--normalize
                          default-directory)
                         (herdr-layout-file-tree-test--normalize nested))))
        (select-window tree-window)
        (herdr-layout-file-tree-set-root layout root frame)
        (should (eq (selected-window) tree-window))
        (with-current-buffer (herdr-layout-file-tree-test--tree-buffer)
          (should (equal (herdr-layout-file-tree-test--normalize
                          default-directory)
                         (herdr-layout-file-tree-test--normalize root))))))))

(ert-deftest herdr-layout-file-tree-refresh-root-reads-layout ()
  "Re-reading Layout's canonical root updates the UI without selecting it."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-test--with-herdr-frame layout
      (herdr-layout-file-tree-test--with-layout-root root
        (herdr-layout-file-tree-open layout frame))
      (select-window origin)
      (herdr-layout-file-tree-set-root layout nested frame)
      (herdr-layout-file-tree-test--with-layout-root root
        (herdr-layout-file-tree-refresh-root layout frame))
      (should (eq (selected-window) origin))
      (with-current-buffer (herdr-layout-file-tree-test--tree-buffer)
        (should (equal (herdr-layout-file-tree-test--normalize
                        default-directory)
                       (herdr-layout-file-tree-test--normalize root)))))))

(ert-deftest herdr-layout-file-tree-follows-focused-terminal-cwd ()
  "Layout follows focused Terminal focus/CWD and ignores background CWD."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-test--with-herdr-frame layout
      (let* ((state (herdr-layout--copy-state
                     (herdr-layout--state layout)))
             (terminals (herdr-layout--empty-hash))
             (tree (herdr-layout-ui-tree state)))
        (puthash "t1"
                 (list :address "t1" :state 'live
                       :display-cwd root)
                 terminals)
        (puthash "t2"
                 (list :address "t2" :state 'live
                       :display-cwd root)
                 terminals)
        (setf (herdr-layout-ui-terminals state) terminals
              tree (plist-put tree :mode 'follow)
              tree (plist-put tree :last-terminal-id "t1")
              (herdr-layout-ui-tree state) tree
              (herdr-layout-ui-focus state)
              (list :frame frame :role 'terminal :terminal-id "t1")
              (herdr-layout-state layout) state)
        (herdr-layout-show-tree layout root)
        (select-window origin)
        (with-current-buffer (herdr-layout-file-tree-test--tree-buffer)
          (should (equal (herdr-layout-file-tree-test--normalize
                          default-directory)
                         (herdr-layout-file-tree-test--normalize root))))
        (herdr-layout--set-tree-root
         (herdr-layout--state layout) nested "t1")
        (herdr-layout--sync-file-tree-ui layout frame)
        (should (eq (selected-window) origin))
        (with-current-buffer (herdr-layout-file-tree-test--tree-buffer)
          (should (equal (herdr-layout-file-tree-test--normalize
                          default-directory)
                         (herdr-layout-file-tree-test--normalize nested))))
        ;; Moving focus to t2 follows t2's CWD.
        (setf (herdr-layout-ui-focus
               (herdr-layout--state layout))
              (list :frame frame :role 'terminal :terminal-id "t2"))
        (herdr-layout--align-tree (herdr-layout--state layout))
        (herdr-layout--sync-file-tree-ui layout frame)
        (with-current-buffer (herdr-layout-file-tree-test--tree-buffer)
          (should (equal (herdr-layout-file-tree-test--normalize
                          default-directory)
                         (herdr-layout-file-tree-test--normalize root))))
        ;; A file focus and a background CWD cannot replace the last Terminal root.
        (setf (herdr-layout-ui-focus
               (herdr-layout--state layout))
              (list :frame frame :role 'file :terminal-id nil))
        (puthash "t2"
                 (list :address "t2" :state 'live
                       :display-cwd nested)
                 (herdr-layout-ui-terminals
                  (herdr-layout--state layout)))
        (herdr-layout--align-tree (herdr-layout--state layout))
        (herdr-layout--sync-file-tree-ui layout frame)
        (should (eq (selected-window) origin))
        (with-current-buffer (herdr-layout-file-tree-test--tree-buffer)
          (should (equal (herdr-layout-file-tree-test--normalize
                          default-directory)
                         (herdr-layout-file-tree-test--normalize root))))))))

(ert-deftest herdr-layout-file-tree-root-provider-precedence ()
  "The provider prefers Layout's root and accepts a fallback."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-test--with-layout-root nested
      (should (equal (herdr-layout-file-tree-test--normalize
                      (herdr-layout-file-tree-root layout))
                     (herdr-layout-file-tree-test--normalize nested))))
    (herdr-layout-file-tree-test--with-layout-root nil
      (should (equal (herdr-layout-file-tree-test--normalize
                      (herdr-layout-file-tree-root layout root))
                     (herdr-layout-file-tree-test--normalize root))))))

;;; Toggle wrapper

(ert-deftest herdr-layout-file-tree-toggle-focuses-then-restores ()
  "The M-k M-b adapter command focuses the tree and restores the prior focus."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-test--with-herdr-frame layout
      (herdr-layout-file-tree-test--with-layout-root root
        (herdr-layout-file-tree-toggle layout frame))
      (let ((tree-window (herdr-layout-file-tree-visible-p frame)))
        (should (window-live-p tree-window))
        (should (eq (selected-window) tree-window))
        (herdr-layout-file-tree-toggle layout frame)
        (should-not (herdr-layout-file-tree-visible-p frame))
        (should (eq (selected-window) origin))))))

;;; Follow-editor override

(ert-deftest herdr-layout-file-tree-herdr-frame-disables-follow ()
  "A Herdr Layout frame neither schedules nor performs editor following."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-test--with-herdr-frame layout
      (herdr-layout-file-tree-test--with-layout-root root
        (herdr-layout-file-tree-open layout frame))
      (select-window origin)
      (let* ((buffer (herdr-layout-file-tree-test--tree-buffer))
             (tree-window (herdr-layout-file-tree-visible-p frame))
             (revealed nil))
        (herdr-layout-file-tree-test--cancel-follow-timer buffer)
        (with-current-buffer buffer
          (setq alita-file-tree-followed-file nil))
        (cl-letf (((symbol-function 'alita-file-tree-reveal-path)
                   (lambda (&rest _) (setq revealed t))))
          (alita-file-tree-schedule-follow frame)
          (with-current-buffer buffer
            (should-not alita-file-tree-follow-timer))
          (alita-file-tree-follow-editor tree-window t)
          (should-not revealed))
        (should (eq (selected-window) origin))))))

(ert-deftest herdr-layout-file-tree-plain-frame-keeps-follow ()
  "An ordinary Emacs frame keeps the package's original follow behavior."
  :tags '(file-tree)
  (herdr-layout-file-tree-test--with-tree
    (herdr-layout-file-tree-open nil frame root)
    (select-window origin)
    (let* ((buffer (herdr-layout-file-tree-test--tree-buffer))
           (tree-window (herdr-layout-file-tree-visible-p frame))
           (revealed nil))
      (herdr-layout-file-tree-test--cancel-follow-timer buffer)
      (with-current-buffer buffer
        (setq alita-file-tree-followed-file nil))
      (cl-letf (((symbol-function 'alita-file-tree-reveal-path)
                 (lambda (&rest _) (setq revealed t))))
        (alita-file-tree-schedule-follow frame)
        (with-current-buffer buffer
          (should (timerp alita-file-tree-follow-timer)))
        (alita-file-tree-follow-editor tree-window t)
        (should revealed))
      (herdr-layout-file-tree-test--cancel-follow-timer buffer))))

;;; Contract guardrails

(ert-deftest herdr-layout-file-tree-adapter-has-no-legacy-watcher ()
  "The adapter does not render `*Herdr files*' or start a watcher/poller."
  (let ((source (with-temp-buffer
                  (insert-file-contents (herdr-layout-file-tree-test--adapter-file))
                  (buffer-string))))
    (dolist (forbidden '("(get-buffer-create \" *Herdr files*\")"
                         " *Herdr files*"
                         "make-network-process"
                         "accept-process-output"
                         "run-with-timer"
                         "run-at-time"
                         "sit-for"))
      (should-not (string-match-p (regexp-quote forbidden) source)))))

(ert-deftest herdr-layout-file-tree-ui-config-uses-herdr-wrapper ()
  "M-k dispatches through Layout; managed directory panes start their tree."
  (let ((config (with-temp-buffer
                  (insert-file-contents (herdr-layout-file-tree-test--ui-config-file))
                  (buffer-string))))
    (should (string-match-p "ui-toggle-file-tree" config))
    (should (string-match-p "alita-herdr-file-tree-toggle" config))
    (should (string-match-p "\"M-k M-b\"" config))
    (should (string-match-p "use-package alita-integrations-herdr-file-tree" config))
    (should (string-match-p
             "equal (getenv \"HERDR_EMACS_DIRECTORY\") \"1\""
             config))
    (should (string-match-p "herdr-file-tree-start" config))))

(provide 'herdr-layout-file-tree-tests)
;;; herdr-layout-file-tree-tests.el ends here
