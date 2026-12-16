;;; herdr-layout-space-state-tests.el --- M3-B3/B4 Space/Tab state tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Batch-safe coverage for the pure Space/Tab workspace-state engine:
;; ordinary/three-leaf/four-leaf fixtures, 200 Space switches, 200 Herdr Tab
;; switches, true central subtrees, foreign side-window invariants, paused
;; hooks, rollback, stale generations, Pane fallback data, lifecycle and
;; cleanup.  The engine must never create or read tab-bar tabs.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout-space-state)
(require 'herdr-test-helper)

(defconst herdr-layout-space-state-test--core "core-state"
  "Machine id used by the Space-state fixture.")

(defvar herdr-layout-space-state-test--hook-calls 0
  "Number of probe calls observed outside a switch transaction.")

(defun herdr-layout-space-state-test--hook-probe (&rest _arguments)
  "Count one hook invocation."
  (cl-incf herdr-layout-space-state-test--hook-calls))

;;; Fixture helpers

(defun herdr-layout-space-state-test--numbered-text (prefix count)
  "Return PREFIX lines numbered through COUNT."
  (concat
   (mapconcat
    (lambda (number)
      (format "%s %03d" prefix number))
    (number-sequence 1 count)
    "\n")
   "\n"))

(defun herdr-layout-space-state-test--buffer
    (name prefix count &optional mode)
  "Create a fixture buffer NAME containing PREFIX lines through COUNT."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (insert (herdr-layout-space-state-test--numbered-text prefix count))
      (funcall (or mode #'fundamental-mode)))
    buffer))

(defun herdr-layout-space-state-test--side-window
    (frame side slot width name)
  "Create a foreign side window on FRAME at SIDE, SLOT and WIDTH."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (insert name "\nkeep me\n"))
    (with-selected-frame frame
      (let ((window
             (display-buffer-in-side-window
              buffer
              `((side . ,side)
                (slot . ,slot)
                (window-width . ,width)
                (preserve-size . (t . t))
                (inhibit-same-window . t)))))
        (set-window-parameter window 'window-side side)
        (set-window-parameter window 'window-slot slot)
        (set-window-parameter
         window 'herdr-layout-space-state-test-token
         '(foreign . preserved))
        (set-window-parameter window 'no-delete-other-windows t)
        (set-window-dedicated-p window t)
        (window-preserve-size window t t)
        window))))

(defun herdr-layout-space-state-test--pane-key
    (space-id tab-id pane-id)
  "Return a stable Pane key for the fixture."
  (herdr-layout-pane-key
   herdr-layout-space-state-test--core space-id tab-id pane-id))

(defun herdr-layout-space-state-test--set-pane
    (window space-id tab-id pane-id &optional dedicated)
  "Mark WINDOW as a Pane Host leaf for SPACE-ID, TAB-ID and PANE-ID."
  (set-window-parameter
   window herdr-layout-space-state-pane-key-parameter
   (herdr-layout-space-state-test--pane-key
    space-id tab-id pane-id))
  (set-window-parameter
   window herdr-layout-space-state-window-role-parameter
   'pane-host)
  (when dedicated
    (set-window-dedicated-p window t))
  window)

(defun herdr-layout-space-state-test--observe (window point start)
  "Set WINDOW's point and start to POINT and START."
  (with-selected-window window
    (goto-char (point-min))
    (forward-line (1- point))
    (set-window-point window (point))
    (set-window-start window (point) t)
    (set-window-point window (point))
    (set-window-start window start t))
  window)

(defun herdr-layout-space-state-test--reset-to (frame buffer)
  "Replace FRAME's central subtree with BUFFER."
  (herdr-layout-space-state--reset-central-to-buffer frame buffer))

(defun herdr-layout-space-state-test--position (window)
  "Return WINDOW's comparable fixture observation."
  (list :buffer (window-buffer window)
        :point (window-point window)
        :start (window-start window)
        :dedicated (window-dedicated-p window)
        :pane-key
        (window-parameter
         window herdr-layout-space-state-pane-key-parameter)))

(defun herdr-layout-space-state-test--valid-selected-p (frame)
  "Return non-nil when FRAME has a live central selected window."
  (let ((window (frame-selected-window frame)))
    (and (window-live-p window)
         (eq frame (window-frame window))
         (null (window-parameter window 'window-side))
         (buffer-live-p (window-buffer window)))))

(defun herdr-layout-space-state-test--assert-selected (frame)
  "Assert FRAME has a live central selected window."
  (should (herdr-layout-space-state-test--valid-selected-p frame)))

(defun herdr-layout-space-state-test--assert-foreign (frame before)
  "Assert FRAME's foreign side windows still match BEFORE."
  (should
   (equal before
          (herdr-layout-space-state-foreign-side-snapshot frame))))

(defun herdr-layout-space-state-test--assert-central-restored (frame tab)
  "Assert FRAME currently shows TAB's saved central workspace."
  (let* ((snapshot
          (herdr-layout-space-state-tab-snapshot tab))
         (expected-tree (plist-get snapshot :tree))
         (expected-positions (plist-get snapshot :positions))
         (actual-positions
          (mapcar
           #'herdr-layout-space-state-test--position
           (herdr-layout-space-state-central-leaves frame))))
    (should
     (equal expected-tree
            (herdr-layout-space-state-window-tree frame)))
    (should (= (length expected-positions)
               (length actual-positions)))
    (cl-loop
     for expected in expected-positions
     for actual in actual-positions
     do
     (should (eq (plist-get expected :buffer)
                 (plist-get actual :buffer)))
     (should (equal (plist-get expected :point)
                    (plist-get actual :point)))
     (should (equal (plist-get expected :start)
                    (plist-get actual :start)))
     (should (equal (plist-get expected :dedicated)
                    (plist-get actual :dedicated)))
     (should (equal (plist-get expected :pane-key)
                    (plist-get actual :pane-key))))
    (let ((selected-buffer
           (plist-get snapshot :selected-buffer)))
      (when (buffer-live-p selected-buffer)
        (should
         (eq selected-buffer
             (window-buffer (frame-selected-window frame))))))
    (herdr-layout-space-state-test--assert-selected frame)
    tab))

(defun herdr-layout-space-state-test--tab (fixture space-key tab-key)
  "Return FIXTURE's Tab workspace for SPACE-KEY and TAB-KEY."
  (herdr-layout-space-state-tab-workspace
   (plist-get fixture :state) space-key tab-key))

(defun herdr-layout-space-state-test--switch (fixture space-key tab-key)
  "Switch FIXTURE to SPACE-KEY and TAB-KEY."
  (herdr-layout-space-state-switch
   (plist-get fixture :state) (plist-get fixture :frame)
   space-key tab-key))

;;; Fixture construction

(defun herdr-layout-space-state-test--build-fixture (frame)
  "Build ordinary, Space A and Space B fixtures on FRAME.
Space A owns three Tabs: three leaves, two leaves and one leaf.  Space B
owns four leaves with a dedicated terminal-like window.  Three foreign side
windows (left, right and right slot 9) are created first and never belong
to Space state."
  (let* ((ordinary
          (herdr-layout-space-state-test--buffer
           " *space-state-ordinary*" "ordinary" 120))
         (a1
          (herdr-layout-space-state-test--buffer
           " *space-state-a1*" "markdown" 120 #'text-mode))
         (a2
          (herdr-layout-space-state-test--buffer
           " *space-state-a2*" "int a_line" 120 #'prog-mode))
         (a3
          (herdr-layout-space-state-test--buffer
           " *space-state-a3*" "dired-a entry" 120))
         (a2a
          (herdr-layout-space-state-test--buffer
           " *space-state-a2a*" "python-a" 120 #'prog-mode))
         (a2b
          (herdr-layout-space-state-test--buffer
           " *space-state-a2b*" "python-b" 120 #'prog-mode))
         (a3-only
          (herdr-layout-space-state-test--buffer
           " *space-state-a3-only*" "single" 120))
         (b1
          (herdr-layout-space-state-test--buffer
           " *space-state-b1*" "regular-b" 120))
         (b2
          (herdr-layout-space-state-test--buffer
           " *space-state-b2*" "int b_line" 120 #'prog-mode))
         (b3
          (herdr-layout-space-state-test--buffer
           " *space-state-b3*" "dired-b entry" 120))
         (b4
          (herdr-layout-space-state-test--buffer
           " *space-state-b4*" "terminal-b" 120 #'special-mode))
         (left
          (herdr-layout-space-state-test--side-window
           frame 'left 0 26 " *space-state-left*"))
         (right
          (herdr-layout-space-state-test--side-window
           frame 'right 0 26 " *space-state-right*"))
         (foreign
          (herdr-layout-space-state-test--side-window
           frame 'right 9 20 " *space-state-foreign*"))
         (state (herdr-layout-space-state-create frame))
         (ordinary-key
          (herdr-layout-space-key
           herdr-layout-space-state-test--core "ordinary"))
         (a-key
          (herdr-layout-space-key
           herdr-layout-space-state-test--core "space-a"))
         (b-key
          (herdr-layout-space-key
           herdr-layout-space-state-test--core "space-b"))
         (ordinary-tab
          (herdr-layout-tab-key
           herdr-layout-space-state-test--core "ordinary" "tab-o1"))
         (a-tab1
          (herdr-layout-tab-key
           herdr-layout-space-state-test--core "space-a" "tab-a1"))
         (a-tab2
          (herdr-layout-tab-key
           herdr-layout-space-state-test--core "space-a" "tab-a2"))
         (a-tab3
          (herdr-layout-tab-key
           herdr-layout-space-state-test--core "space-a" "tab-a3"))
         (b-tab1
          (herdr-layout-tab-key
           herdr-layout-space-state-test--core "space-b" "tab-b1"))
         (foreign-before
          (herdr-layout-space-state-foreign-side-snapshot frame)))
    (when (fboundp 'tab-bar-mode)
      (tab-bar-mode -1))
    (with-selected-frame frame
      (herdr-layout-space-state-test--reset-to frame ordinary)
      (herdr-layout-space-state-test--set-pane
       (selected-window) "ordinary" "tab-o1" "p-o1")
      (herdr-layout-space-state-test--observe
       (selected-window) 40 20)
      (herdr-layout-space-state-create-space
       state ordinary-key "Ordinary" "/tmp/ordinary")
      (herdr-layout-space-state-capture-tab
       state frame ordinary-key ordinary-tab)

      ;; Space A Tab 1: three leaves, horizontal root with a vertical
      ;; right branch.
      (herdr-layout-space-state-test--reset-to frame a1)
      (herdr-layout-space-state-test--set-pane
       (selected-window) "space-a" "tab-a1" "p-a1")
      (let* ((w1 (selected-window))
             (w2 (split-window w1 nil 'right))
             (w3 (split-window w2 nil 'below)))
        (set-window-buffer w2 a2)
        (set-window-buffer w3 a3)
        (herdr-layout-space-state-test--set-pane
         w2 "space-a" "tab-a1" "p-a2")
        (herdr-layout-space-state-test--set-pane
         w3 "space-a" "tab-a1" "p-a3")
        (herdr-layout-space-state-test--observe w1 40 20)
        (herdr-layout-space-state-test--observe w2 30 12)
        (herdr-layout-space-state-test--observe w3 25 8)
        (select-window w2 t))
      (herdr-layout-space-state-create-space
       state a-key "Alpha" "/tmp/alpha")
      (herdr-layout-space-state-capture-tab
       state frame a-key a-tab1)

      ;; Space A Tab 2: two leaves.
      (herdr-layout-space-state-test--reset-to frame a2a)
      (herdr-layout-space-state-test--set-pane
       (selected-window) "space-a" "tab-a2" "p-a2a")
      (let* ((w1 (selected-window))
             (w2 (split-window w1 nil 'below)))
        (set-window-buffer w2 a2b)
        (herdr-layout-space-state-test--set-pane
         w2 "space-a" "tab-a2" "p-a2b")
        (herdr-layout-space-state-test--observe w1 60 30)
        (herdr-layout-space-state-test--observe w2 50 25)
        (select-window w2 t))
      (herdr-layout-space-state-capture-tab
       state frame a-key a-tab2)

      ;; Space A Tab 3: one leaf.
      (herdr-layout-space-state-test--reset-to frame a3-only)
      (herdr-layout-space-state-test--set-pane
       (selected-window) "space-a" "tab-a3" "p-a3only")
      (herdr-layout-space-state-test--observe
       (selected-window) 70 35)
      (herdr-layout-space-state-capture-tab
       state frame a-key a-tab3)

      ;; Space B: four leaves with a dedicated terminal-like window.
      (herdr-layout-space-state-test--reset-to frame b1)
      (herdr-layout-space-state-test--set-pane
       (selected-window) "space-b" "tab-b1" "p-b1")
      (let* ((w1 (selected-window))
             (w2 (split-window w1 nil 'below))
             (w3 (split-window w1 nil 'right))
             (w4 (split-window w2 nil 'right)))
        (set-window-buffer w2 b2)
        (set-window-buffer w3 b3)
        (set-window-buffer w4 b4)
        (herdr-layout-space-state-test--set-pane
         w2 "space-b" "tab-b1" "p-b2")
        (herdr-layout-space-state-test--set-pane
         w3 "space-b" "tab-b1" "p-b3")
        (herdr-layout-space-state-test--set-pane
         w4 "space-b" "tab-b1" "p-b4" t)
        (herdr-layout-space-state-test--observe w1 50 20)
        (herdr-layout-space-state-test--observe w2 60 30)
        (herdr-layout-space-state-test--observe w3 45 15)
        (herdr-layout-space-state-test--observe w4 55 25)
        (select-window w4 t))
      (herdr-layout-space-state-create-space
       state b-key "Beta" "/tmp/beta")
      (herdr-layout-space-state-capture-tab
       state frame b-key b-tab1)

      ;; The frame shows B while the active state is still ordinary.  Align
      ;; the active key to the visible Tab, then switch back to ordinary so
      ;; the fixture ends with a consistent state/frame pair.
      (herdr-layout-space-state-set-active-tab state b-key b-tab1)
      (herdr-layout-space-state-switch
       state frame ordinary-key ordinary-tab)
      (herdr-layout-space-state-test--assert-foreign
       frame foreign-before)
      (list
       :frame frame
       :state state
       :keys (list :ordinary ordinary-key
                   :a a-key
                   :b b-key
                   :ordinary-tab ordinary-tab
                   :a-tab1 a-tab1
                   :a-tab2 a-tab2
                   :a-tab3 a-tab3
                   :b-tab1 b-tab1)
       :buffers
       (list ordinary a1 a2 a3 a2a a2b a3-only
             b1 b2 b3 b4
             (window-buffer left)
             (window-buffer right)
             (window-buffer foreign))
       :side-windows (list left right foreign)
       :foreign
       (list :window foreign
             :buffer (window-buffer foreign)
             :side (window-parameter foreign 'window-side)
             :slot (window-parameter foreign 'window-slot)
             :width (window-total-width foreign)
             :preserve (copy-sequence (window-preserve-size foreign))
             :dedicated (window-dedicated-p foreign)
             :parameters (copy-tree (window-parameters foreign) t))
       :foreign-before foreign-before))))

(defun herdr-layout-space-state-test--call-with-fixture (function)
  "Build the fixture, call FUNCTION and clean up every test resource."
  (let* ((frame (selected-frame))
         (configuration (current-window-configuration))
         (tab-bar-was-on (and (boundp 'tab-bar-mode) tab-bar-mode))
         (fixture nil))
    (unwind-protect
        (progn
          (when (fboundp 'tab-bar-mode)
            (tab-bar-mode -1))
          (setq fixture (herdr-layout-space-state-test--build-fixture frame))
          (funcall function frame fixture))
      (when fixture
        (ignore-errors
          (herdr-layout-space-state-cleanup
           (plist-get fixture :state))))
      (when (frame-live-p frame)
        (ignore-errors
          (set-window-configuration configuration)))
      (when (fboundp 'tab-bar-mode)
        (ignore-errors
          (tab-bar-mode (if tab-bar-was-on 1 -1))))
      (when fixture
        (dolist (buffer (plist-get fixture :buffers))
          (when (buffer-live-p buffer)
            (ignore-errors (kill-buffer buffer))))))))

(defmacro herdr-layout-space-state-test--with-fixture (&rest body)
  "Run BODY with FRAME and FIXTURE bound."
  (declare (indent 0) (debug t))
  `(herdr-layout-space-state-test--call-with-fixture
    (lambda (frame fixture)
      (ignore frame)
      ,@body)))

;;; Pure lifecycle and keys

(ert-deftest herdr-test-space-state-create-and-lifecycle ()
  "Space, Tab and active lookup work without touching windows."
  (let* ((frame (selected-frame))
         (state (herdr-layout-space-state-create frame))
         (space-key (herdr-layout-space-key "core" "s1"))
         (tab-key (herdr-layout-tab-key "core" "s1" "t1"))
         (tab2-key (herdr-layout-tab-key "core" "s1" "t2")))
    (unwind-protect
        (progn
          (should (= 0 (herdr-layout-space-state-generation state)))
          (should-not (herdr-layout-space-state-active-space state))
          (should-not (herdr-layout-space-state-active-tab-workspace state))
          (herdr-layout-space-state-create-space state space-key "Alpha" "/tmp/a")
          (should (equal (list space-key)
                         (herdr-layout-space-state-space-keys state)))
          (let ((space (herdr-layout-space-state-space state space-key)))
            (should (equal "Alpha"
                           (herdr-layout-space-state-space-name space)))
            (should (herdr-layout-space-state-space-live-p space)))
          (herdr-layout-space-state-set-active-tab state space-key tab-key)
          (should (equal space-key
                         (herdr-layout-space-state-active-space state)))
          (should (equal tab-key
                         (herdr-layout-space-state-active-tab-key state)))
          (should (equal tab-key
                         (herdr-layout-space-state-tab-tab-key
                          (herdr-layout-space-state-active-tab-workspace
                           state))))
          (herdr-layout-space-state-set-active-tab state space-key tab2-key)
          (should (equal (list tab-key tab2-key)
                         (herdr-layout-space-state-tab-keys
                          state space-key)))
          (should (equal tab2-key
                         (herdr-layout-space-state-active-tab-key state)))
          (herdr-layout-space-state-rename-space
           state space-key "Alpha Renamed" "/tmp/a2")
          (should (equal "Alpha Renamed"
                         (herdr-layout-space-state-space-name
                          (herdr-layout-space-state-space state space-key))))
          (should (= 2
                     (length
                      (herdr-layout-space-state-tab-keys
                       state space-key)))))
      (herdr-layout-space-state-cleanup state))))

(ert-deftest herdr-test-space-state-invalid-keys-are-rejected ()
  "Invalid Space, Tab and cross-Space keys signal Layout errors."
  (let* ((state (herdr-layout-space-state-create (selected-frame)))
         (space-key (herdr-layout-space-key "core" "s1"))
         (tab-key (herdr-layout-tab-key "core" "s2" "t1")))
    (unwind-protect
        (progn
          (should-error
           (herdr-layout-space-state-create-space state '(:space-id "s1"))
           :type 'herdr-layout-space-state-error)
          (herdr-layout-space-state-create-space state space-key)
          (should-error
           (herdr-layout-space-state-capture-tab
            state (selected-frame) space-key tab-key)
           :type 'herdr-layout-space-state-error)
          (should-error
           (herdr-layout-space-state-prepare-switch
            state (selected-frame) space-key tab-key)
           :type 'herdr-layout-space-state-error))
      (herdr-layout-space-state-cleanup state))))

;;; Central subtree

(ert-deftest herdr-test-space-state-central-subtree-never-root ()
  "Every capture uses a true central subtree, never frame-root-window."
  (herdr-layout-space-state-test--with-fixture
    (let* ((root (frame-root-window frame))
           (captured nil)
           (original (symbol-function 'window-state-get)))
      (cl-letf
          (((symbol-function 'window-state-get)
            (lambda (&optional window writable)
              (push
               (list window
                     (herdr-layout-space-state--subtree-central-only-p
                      window)
                     (eq window root))
               captured)
              (funcall original window writable))))
        (herdr-layout-space-state-test--switch
         fixture (plist-get (plist-get fixture :keys) :a)
         (plist-get (plist-get fixture :keys) :a-tab1))
        (herdr-layout-space-state-test--switch
         fixture (plist-get (plist-get fixture :keys) :b)
         (plist-get (plist-get fixture :keys) :b-tab1))
        (herdr-layout-space-state-test--switch
         fixture (plist-get (plist-get fixture :keys) :ordinary)
         (plist-get (plist-get fixture :keys) :ordinary-tab)))
      (should captured)
      (dolist (entry captured)
        (should-not (nth 2 entry))
        (should (nth 1 entry))))
    (dolist (tab
             (list
              (herdr-layout-space-state-test--tab
               fixture
               (plist-get (plist-get fixture :keys) :ordinary)
               (plist-get (plist-get fixture :keys) :ordinary-tab))
              (herdr-layout-space-state-test--tab
               fixture
               (plist-get (plist-get fixture :keys) :a)
               (plist-get (plist-get fixture :keys) :a-tab1))
              (herdr-layout-space-state-test--tab
               fixture
               (plist-get (plist-get fixture :keys) :b)
               (plist-get (plist-get fixture :keys) :b-tab1))))
      (should
       (herdr-layout-space-state-tab-saved-window-state tab)))
    (should
     (herdr-layout-space-state-test--assert-foreign
      frame (plist-get fixture :foreign-before)))))

(ert-deftest herdr-test-space-state-saved-payloads-exclude-chrome ()
  "Saved payloads never contain a foreign side buffer or side window."
  (herdr-layout-space-state-test--with-fixture
    (let ((foreign-buffer
           (plist-get (plist-get fixture :foreign) :buffer))
          (side-windows (plist-get fixture :side-windows))
          (keys (plist-get fixture :keys)))
      (dolist (pair
               (list (cons (plist-get keys :ordinary)
                           (plist-get keys :ordinary-tab))
                     (cons (plist-get keys :a)
                           (plist-get keys :a-tab1))
                     (cons (plist-get keys :b)
                           (plist-get keys :b-tab1))))
        (let* ((tab
                (herdr-layout-space-state-test--tab
                 fixture (car pair) (cdr pair)))
               (payload
                (herdr-layout-space-state-tab-saved-window-state tab)))
          (should-not
           (herdr-layout-space-state-test--object-contains-p
            payload foreign-buffer))
          (dolist (window side-windows)
            (should-not
             (herdr-layout-space-state-test--object-contains-p
              payload window))))))))

(defun herdr-layout-space-state-test--object-contains-p (object value)
  "Return non-nil when OBJECT structure contains VALUE."
  (cond
   ((eq object value) t)
   ((consp object)
    (or (herdr-layout-space-state-test--object-contains-p
         (car object) value)
        (herdr-layout-space-state-test--object-contains-p
         (cdr object) value)))
   ((and (vectorp object)
         (not (bool-vector-p object)))
    (cl-some
     (lambda (item)
       (herdr-layout-space-state-test--object-contains-p
        item value))
     object))
   (t nil)))

;;; Selected side window

(ert-deftest herdr-test-space-state-central-subtree-from-selected-side-window ()
  "A selected side window never recurses through the central subtree.
The central fallback must come from `window-list', not from the recursive
central staircase, and an explicit Space switch must still reach its target."
  (herdr-layout-space-state-test--with-fixture
    (let* ((state (plist-get fixture :state))
           (keys (plist-get fixture :keys))
           (side-windows (plist-get fixture :side-windows))
           (foreign-before (plist-get fixture :foreign-before))
           (a-key (plist-get keys :a))
           (a-tab (plist-get keys :a-tab1))
           (target-tab
            (herdr-layout-space-state-test--tab fixture a-key a-tab)))
      (select-window (nth 0 side-windows) t)
      (should (eq (nth 0 side-windows) (frame-selected-window frame)))
      (should (window-parameter (frame-selected-window frame) 'window-side))
      ;; Before the fix this descends into `excessive-lisp-nesting'.
      (should (herdr-layout-space-state-central-subtree frame))
      (should (herdr-layout-space-state-test--valid-selected-p frame))
      (herdr-layout-space-state-test--switch fixture a-key a-tab)
      (should (equal a-key
                     (herdr-layout-space-state-active-space state)))
      (should (equal a-tab
                     (herdr-layout-space-state-active-tab-key state)))
      (herdr-layout-space-state-test--assert-central-restored
       frame target-tab)
      ;; The file tree and both Space side windows survive the switch.
      (dolist (window side-windows)
        (should (window-live-p window)))
      (herdr-layout-space-state-test--assert-foreign
       frame foreign-before))))

;;; Round trips and stress

(ert-deftest herdr-test-space-state-space-round-trip ()
  "Ordinary, three-leaf A and four-leaf B round-trip exactly."
  (herdr-layout-space-state-test--with-fixture
    (let* ((keys (plist-get fixture :keys))
           (ordinary-tab
            (herdr-layout-space-state-test--tab
             fixture (plist-get keys :ordinary)
             (plist-get keys :ordinary-tab)))
           (a-tab
            (herdr-layout-space-state-test--tab
             fixture (plist-get keys :a)
             (plist-get keys :a-tab1)))
           (b-tab
            (herdr-layout-space-state-test--tab
             fixture (plist-get keys :b)
             (plist-get keys :b-tab1))))
      (should
       (= 1 (length
             (herdr-layout-space-state-tree-buffers
              (plist-get (herdr-layout-space-state-tab-snapshot
                          ordinary-tab)
                         :tree)))))
      (should
       (= 3 (length
             (herdr-layout-space-state-tree-buffers
              (plist-get (herdr-layout-space-state-tab-snapshot
                          a-tab)
                         :tree)))))
      (should
       (= 4 (length
             (herdr-layout-space-state-tree-buffers
              (plist-get (herdr-layout-space-state-tab-snapshot
                          b-tab)
                         :tree)))))
      (dolist (target
               (list (cons (plist-get keys :a) (plist-get keys :a-tab1))
                     (cons (plist-get keys :b) (plist-get keys :b-tab1))
                     (cons (plist-get keys :ordinary)
                           (plist-get keys :ordinary-tab))
                     (cons (plist-get keys :b) (plist-get keys :b-tab1))
                     (cons (plist-get keys :a) (plist-get keys :a-tab1))))
        (herdr-layout-space-state-test--switch
         fixture (car target) (cdr target))
        (herdr-layout-space-state-test--assert-central-restored
         frame
         (herdr-layout-space-state-test--tab
          fixture (car target) (cdr target)))
        (herdr-layout-space-state-test--assert-foreign
         frame (plist-get fixture :foreign-before)))
      ;; Dedicated terminal-like window survives.
      (herdr-layout-space-state-test--switch
       fixture (plist-get keys :b) (plist-get keys :b-tab1))
      (let* ((terminal (nth 10 (plist-get fixture :buffers)))
             (window
              (cl-find-if
               (lambda (candidate)
                 (eq terminal (window-buffer candidate)))
               (herdr-layout-space-state-central-leaves frame))))
        (should window)
        (should (window-dedicated-p window))))))

(ert-deftest herdr-test-space-state-two-hundred-space-switches ()
  "200 Space transactions do not grow state, windows, buffers or hooks."
  (herdr-layout-space-state-test--with-fixture
    (let* ((state (plist-get fixture :state))
           (keys (plist-get fixture :keys))
           (targets
            (list (cons (plist-get keys :ordinary)
                        (plist-get keys :ordinary-tab))
                  (cons (plist-get keys :a) (plist-get keys :a-tab1))
                  (cons (plist-get keys :b) (plist-get keys :b-tab1))))
           (baseline-sizes nil)
           (baseline-buffers (length (buffer-list)))
           (baseline-count
            (herdr-layout-space-state-switch-count state))
           (hooks
            (mapcar
             (lambda (hook)
               (cons hook (copy-sequence (default-value hook))))
             herdr-layout-space-state--layout-hook-variables)))
      (unwind-protect
          (progn
            (dolist (hook herdr-layout-space-state--layout-hook-variables)
              (add-hook
               hook #'herdr-layout-space-state-test--hook-probe))
            (dotimes (index 200)
              (let ((target (nth (% index 3) targets)))
                (herdr-layout-space-state-test--switch
                 fixture (car target) (cdr target))
                (herdr-layout-space-state-test--assert-central-restored
                 frame
                 (herdr-layout-space-state-test--tab
                  fixture (car target) (cdr target)))
                (herdr-layout-space-state-test--assert-foreign
                 frame (plist-get fixture :foreign-before))
                (let ((tab-count
                       (length
                        (herdr-layout-space-state-tree-buffers
                         (plist-get
                          (herdr-layout-space-state-tab-snapshot
                           (herdr-layout-space-state-test--tab
                            fixture (car target) (cdr target)))
                          :tree)))))
                  (should
                   (= (+ 3 tab-count)
                      (length (window-list frame 'no-minibuf)))))
                (when (= index 3)
                  (setq baseline-sizes
                        (list
                         (herdr-layout-space-state-tab-size
                          (herdr-layout-space-state-test--tab
                           fixture (plist-get keys :ordinary)
                           (plist-get keys :ordinary-tab)))
                         (herdr-layout-space-state-tab-size
                          (herdr-layout-space-state-test--tab
                           fixture (plist-get keys :a)
                           (plist-get keys :a-tab1)))
                         (herdr-layout-space-state-tab-size
                          (herdr-layout-space-state-test--tab
                           fixture (plist-get keys :b)
                           (plist-get keys :b-tab1))))))
                (when (>= index 3)
                  (should
                   (equal
                    baseline-sizes
                    (list
                     (herdr-layout-space-state-tab-size
                      (herdr-layout-space-state-test--tab
                       fixture (plist-get keys :ordinary)
                       (plist-get keys :ordinary-tab)))
                     (herdr-layout-space-state-tab-size
                      (herdr-layout-space-state-test--tab
                       fixture (plist-get keys :a)
                       (plist-get keys :a-tab1)))
                     (herdr-layout-space-state-tab-size
                      (herdr-layout-space-state-test--tab
                       fixture (plist-get keys :b)
                       (plist-get keys :b-tab1))))))
                  (should
                   (= (+ 3
                         (length
                          (herdr-layout-space-state-tree-buffers
                           (plist-get
                            (herdr-layout-space-state-tab-snapshot
                             (herdr-layout-space-state-test--tab
                              fixture (car target) (cdr target)))
                            :tree))))
                      (length (window-list frame 'no-minibuf))))
                  (should (= baseline-buffers
                             (length (buffer-list))))
                  (dolist (hook
                           herdr-layout-space-state--layout-hook-variables)
                    (should
                     (= 1
                        (cl-count
                         #'herdr-layout-space-state-test--hook-probe
                         (default-value hook))))))))
            (should
             (= (herdr-layout-space-state-switch-count state)
                (+ baseline-count 200)))
            (should (= 3 (hash-table-count
                          (herdr-layout-space-state-spaces state))))
            (should (equal (plist-get keys :a)
                           (herdr-layout-space-state-active-space
                            state)))
            (should (zerop
                     herdr-layout-space-state-test--hook-calls)))
        (dolist (hook herdr-layout-space-state--layout-hook-variables)
          (remove-hook
           hook #'herdr-layout-space-state-test--hook-probe))
        (dolist (entry hooks)
          (should
           (equal (cdr entry)
                  (default-value (car entry)))))))))

(ert-deftest herdr-test-space-state-tab-round-trip ()
  "Space A's three Herdr Tabs round-trip independently."
  (herdr-layout-space-state-test--with-fixture
    (let* ((keys (plist-get fixture :keys))
           (a-key (plist-get keys :a)))
      (dolist (tab-key
               (list (plist-get keys :a-tab1)
                     (plist-get keys :a-tab2)
                     (plist-get keys :a-tab3)))
        (herdr-layout-space-state-test--switch
         fixture a-key tab-key)
        (herdr-layout-space-state-test--assert-central-restored
         frame
         (herdr-layout-space-state-test--tab
          fixture a-key tab-key))
        (should
         (equal tab-key
                (herdr-layout-space-state-active-tab-key
                 (plist-get fixture :state))))
        (herdr-layout-space-state-test--assert-foreign
         frame (plist-get fixture :foreign-before)))
      (should
       (= 3
          (length (herdr-layout-space-state-tab-keys
                   (plist-get fixture :state) a-key)))))))

(ert-deftest herdr-test-space-state-two-hundred-tab-switches ()
  "200 Herdr Tab transactions stay within Space A without growth."
  (herdr-layout-space-state-test--with-fixture
    (let* ((state (plist-get fixture :state))
           (keys (plist-get fixture :keys))
           (a-key (plist-get keys :a))
           (targets
            (list (plist-get keys :a-tab1)
                  (plist-get keys :a-tab2)
                  (plist-get keys :a-tab3)))
           (baseline-sizes nil)
           (baseline-buffers (length (buffer-list))))
      (herdr-layout-space-state-test--switch
       fixture a-key (plist-get keys :a-tab1))
      (let ((baseline-count
             (herdr-layout-space-state-switch-count state)))
      (dotimes (index 200)
        (let* ((tab-key (nth (% index 3) targets))
               (tab
                (herdr-layout-space-state-test--tab
                 fixture a-key tab-key)))
          (herdr-layout-space-state-test--switch
           fixture a-key tab-key)
          (herdr-layout-space-state-test--assert-central-restored
           frame tab)
          (should
           (equal a-key
                  (herdr-layout-space-state-active-space state)))
          (should
           (equal tab-key
                  (herdr-layout-space-state-active-tab-key state)))
          (should
           (= (+ 3
                 (length
                  (herdr-layout-space-state-tree-buffers
                   (plist-get
                    (herdr-layout-space-state-tab-snapshot tab)
                    :tree))))
              (length (window-list frame 'no-minibuf))))
          (herdr-layout-space-state-test--assert-foreign
           frame (plist-get fixture :foreign-before))
          (when (= index 2)
            (setq baseline-sizes
                  (mapcar
                   (lambda (key)
                     (herdr-layout-space-state-tab-size
                      (herdr-layout-space-state-test--tab
                       fixture a-key key)))
                   targets)))
          (when (>= index 2)
            (should
             (equal
              baseline-sizes
              (mapcar
               (lambda (key)
                 (herdr-layout-space-state-tab-size
                  (herdr-layout-space-state-test--tab
                   fixture a-key key)))
               targets)))))
        (should (= baseline-buffers (length (buffer-list)))))
      (should
       (= (herdr-layout-space-state-switch-count state)
          (+ baseline-count 200)))
      (should (= 3
                 (length (herdr-layout-space-state-tab-keys
                          state a-key))))
      (should (equal (nth 1 targets)
                     (herdr-layout-space-state-active-tab-key
                      state)))
      (should (= 3 (hash-table-count
                    (herdr-layout-space-state-spaces state))))))))

;;; Ordinary editor windows

(ert-deftest herdr-test-space-state-switch-preserves-ordinary-editor-window ()
  "Space/Tab switches replace only the managed subtree.
The ordinary file window keeps its window identity, buffer, layout, size,
point and window-start across every Space and Tab switch.  Saved payloads
never contain ordinary windows or their buffers."
  (let* ((frame (selected-frame))
         (configuration (current-window-configuration))
         (tab-bar-was-on (and (boundp 'tab-bar-mode) tab-bar-mode))
         (ordinary
          (herdr-layout-space-state-test--buffer
           " *space-state-editor*" "editor" 120 #'text-mode))
         (a1 (herdr-layout-space-state-test--buffer
              " *space-state-a1*" "markdown" 120))
         (a2a (herdr-layout-space-state-test--buffer
               " *space-state-a2a*" "python-a" 120))
         (a2b (herdr-layout-space-state-test--buffer
               " *space-state-a2b*" "python-b" 120))
         (b1 (herdr-layout-space-state-test--buffer
              " *space-state-b1*" "regular-b" 120))
         (state nil)
         (editor nil)
         (editor-before nil)
         (foreign-before nil)
         (side-buffers nil)
         (a-key (herdr-layout-space-key
                 herdr-layout-space-state-test--core "space-a"))
         (b-key (herdr-layout-space-key
                 herdr-layout-space-state-test--core "space-b"))
         (a-tab1 (herdr-layout-tab-key
                  herdr-layout-space-state-test--core "space-a" "tab-a1"))
         (a-tab2 (herdr-layout-tab-key
                  herdr-layout-space-state-test--core "space-a" "tab-a2"))
         (b-tab1 (herdr-layout-tab-key
                  herdr-layout-space-state-test--core "space-b" "tab-b1")))
    (unwind-protect
        (progn
          (when (fboundp 'tab-bar-mode)
            (tab-bar-mode -1))
          (with-selected-frame frame
            (delete-other-windows)
            (let* ((left
                    (herdr-layout-space-state-test--side-window
                     frame 'left 0 26 " *space-state-left*"))
                   (right
                    (herdr-layout-space-state-test--side-window
                     frame 'right 0 26 " *space-state-right*")))
              (setq side-buffers
                    (list (window-buffer left) (window-buffer right)))
              (setq state (herdr-layout-space-state-create frame))
              (let ((pane-leaf (selected-window)))
                (set-window-buffer pane-leaf a1)
                (herdr-layout-space-state-test--set-pane
                 pane-leaf "space-a" "tab-a1" "p-a1")
                (setq editor (split-window pane-leaf nil 'left))
                (set-window-buffer editor ordinary)
                (set-window-dedicated-p editor nil)
                (herdr-layout-space-state-create-space
                 state a-key "Alpha" "/tmp/alpha")
                (herdr-layout-space-state-create-space
                 state b-key "Beta" "/tmp/beta")
                (herdr-layout-space-state-capture-tab
                 state frame a-key a-tab1)
                (let* ((tab
                        (herdr-layout-space-state-tab-workspace
                         state a-key a-tab1))
                       (payload
                        (herdr-layout-space-state-tab-saved-window-state tab)))
                  (should payload)
                  (should-not
                   (eq payload herdr-layout-space-state--empty-workspace))
                  (should-not
                   (herdr-layout-space-state-test--object-contains-p
                    payload ordinary))
                  (should-not
                   (herdr-layout-space-state-test--object-contains-p
                    payload editor)))
                ;; Space A Tab 2 has two managed leaves; Space B has one.
                (let ((second (split-window pane-leaf nil 'below)))
                  (set-window-buffer pane-leaf a2a)
                  (set-window-buffer second a2b)
                  (herdr-layout-space-state-test--set-pane
                   pane-leaf "space-a" "tab-a2" "p-a2a")
                  (herdr-layout-space-state-test--set-pane
                   second "space-a" "tab-a2" "p-a2b")
                  (herdr-layout-space-state-capture-tab
                   state frame a-key a-tab2)
                  (delete-window second))
                (set-window-buffer pane-leaf b1)
                (herdr-layout-space-state-test--set-pane
                 pane-leaf "space-b" "tab-b1" "p-b1")
                (herdr-layout-space-state-capture-tab
                 state frame b-key b-tab1)
                (herdr-layout-space-state-set-active-tab
                 state b-key b-tab1)))
              (herdr-layout-space-state-test--observe editor 40 20)
              (setq editor-before
                    (list :buffer (window-buffer editor)
                          :point (window-point editor)
                          :start (window-start editor)
                          :width (window-total-width editor)
                          :height (window-total-height editor)
                          :edges (window-edges editor)))
              (setq foreign-before
                    (herdr-layout-space-state-foreign-side-snapshot frame))
              (dolist (target
                       (list (cons a-key a-tab2)
                             (cons b-key b-tab1)
                             (cons a-key a-tab1)
                             (cons a-key a-tab2)
                             (cons b-key b-tab1)
                             (cons a-key a-tab1)))
                (herdr-layout-space-state-switch
                 state frame (car target) (cdr target))
                (should (window-live-p editor))
                (should (eq (plist-get editor-before :buffer)
                            (window-buffer editor)))
                (should (equal (plist-get editor-before :point)
                               (window-point editor)))
                (should (equal (plist-get editor-before :start)
                               (window-start editor)))
                (should (= (plist-get editor-before :width)
                           (window-total-width editor)))
                (should (= (plist-get editor-before :height)
                           (window-total-height editor)))
                (should (equal (plist-get editor-before :edges)
                               (window-edges editor)))
                (should-not
                 (equal 'pane-host
                        (window-parameter
                         editor
                         herdr-layout-space-state-window-role-parameter)))
                (let* ((tab
                        (herdr-layout-space-state-tab-workspace
                         state (car target) (cdr target)))
                       (snapshot
                        (herdr-layout-space-state-tab-snapshot tab))
                       (expected
                        (herdr-layout-space-state-tree-buffers
                         (plist-get snapshot :tree)))
                       (actual
                        (mapcar #'window-buffer
                                (herdr-layout-space-state-managed-leaves
                                 frame))))
                  (should (equal expected actual)))
                (herdr-layout-space-state-test--assert-foreign
                 frame foreign-before))))
      (when state
        (ignore-errors
          (herdr-layout-space-state-cleanup state)))
      (when (frame-live-p frame)
        (ignore-errors
          (set-window-configuration configuration)))
      (when (fboundp 'tab-bar-mode)
        (ignore-errors
          (tab-bar-mode (if tab-bar-was-on 1 -1))))
      (dolist (buffer
               (append (list ordinary a1 a2a a2b b1)
                       side-buffers))
        (when (buffer-live-p buffer)
          (ignore-errors (kill-buffer buffer)))))))

;;; Foreign side windows

(ert-deftest herdr-test-space-state-foreign-properties-survive ()
  "Side, slot, width, preserve, dedicated and custom params stay identical."
  (herdr-layout-space-state-test--with-fixture
    (let ((before (copy-tree (plist-get fixture :foreign-before) t))
          (keys (plist-get fixture :keys)))
      (dolist (target
               (list (cons (plist-get keys :a) (plist-get keys :a-tab1))
                     (cons (plist-get keys :b) (plist-get keys :b-tab1))
                     (cons (plist-get keys :ordinary)
                           (plist-get keys :ordinary-tab))
                     (cons (plist-get keys :a) (plist-get keys :a-tab2))
                     (cons (plist-get keys :b) (plist-get keys :b-tab1))))
        (herdr-layout-space-state-test--switch
         fixture (car target) (cdr target))
        (herdr-layout-space-state-test--assert-foreign frame before)))))

(ert-deftest herdr-test-space-state-foreign-close-is-durable ()
  "Closing a foreign side window is not undone by later switches."
  (herdr-layout-space-state-test--with-fixture
    (let* ((foreign (plist-get fixture :foreign))
           (window (plist-get foreign :window))
           (buffer (plist-get foreign :buffer))
           (keys (plist-get fixture :keys)))
      (herdr-layout-space-state-test--switch
       fixture (plist-get keys :a) (plist-get keys :a-tab1))
      (set-window-dedicated-p window nil)
      (delete-window window)
      (should-not (window-live-p window))
      (dolist (target
               (list (cons (plist-get keys :b) (plist-get keys :b-tab1))
                     (cons (plist-get keys :ordinary)
                           (plist-get keys :ordinary-tab))
                     (cons (plist-get keys :a) (plist-get keys :a-tab1))))
        (herdr-layout-space-state-test--switch
         fixture (car target) (cdr target))
        (should-not
         (cl-find-if
          (lambda (candidate)
            (and (eq 'right
                     (window-parameter candidate 'window-side))
                 (equal 9 (window-parameter candidate 'window-slot))))
          (window-list frame 'no-minibuf)))
        (should (buffer-live-p buffer))))))

(ert-deftest herdr-test-space-state-foreign-buffer-swap-is-stable ()
  "Changing a foreign buffer in place does not resurrect the old buffer."
  (herdr-layout-space-state-test--with-fixture
    (let* ((foreign (plist-get fixture :foreign))
           (window (plist-get foreign :window))
           (old-buffer (plist-get foreign :buffer))
           (new-buffer (generate-new-buffer " *space-state-foreign-f2*"))
           (keys (plist-get fixture :keys)))
      (unwind-protect
          (progn
            (with-current-buffer new-buffer
              (insert "new foreign content\n"))
            (herdr-layout-space-state-test--switch
             fixture (plist-get keys :a) (plist-get keys :a-tab1))
            (set-window-dedicated-p window nil)
            (set-window-buffer window new-buffer)
            (set-window-dedicated-p window t)
            (dolist (target
                     (list (cons (plist-get keys :b)
                                 (plist-get keys :b-tab1))
                           (cons (plist-get keys :ordinary)
                                 (plist-get keys :ordinary-tab))
                           (cons (plist-get keys :a)
                                 (plist-get keys :a-tab1))))
              (herdr-layout-space-state-test--switch
               fixture (car target) (cdr target))
              (should (window-live-p window))
              (should (eq new-buffer (window-buffer window)))
              (should (buffer-live-p old-buffer))))
        (when (buffer-live-p new-buffer)
          (kill-buffer new-buffer))))))

;;; Hooks and transactions

(ert-deftest herdr-test-space-state-hooks-pause-and-restore ()
  "Layout hooks stay silent inside a transaction and restore exactly."
  (herdr-layout-space-state-test--with-fixture
    (let* ((keys (plist-get fixture :keys))
           (before
            (mapcar
             (lambda (hook)
               (cons hook (copy-sequence (default-value hook))))
             herdr-layout-space-state--layout-hook-variables))
           (state (plist-get fixture :state)))
      (unwind-protect
          (progn
            (dolist (hook herdr-layout-space-state--layout-hook-variables)
              (add-hook
               hook #'herdr-layout-space-state-test--hook-probe))
            (setq herdr-layout-space-state-test--hook-calls 0)
            (herdr-layout-space-state-test--switch
             fixture (plist-get keys :a) (plist-get keys :a-tab1))
            (herdr-layout-space-state-test--switch
             fixture (plist-get keys :b) (plist-get keys :b-tab1))
            (herdr-layout-space-state-test--switch
             fixture (plist-get keys :ordinary)
             (plist-get keys :ordinary-tab))
            (should
             (zerop herdr-layout-space-state-test--hook-calls))
            (dolist (hook herdr-layout-space-state--layout-hook-variables)
              (should
               (= 1
                  (cl-count
                   #'herdr-layout-space-state-test--hook-probe
                   (default-value hook)))))
            (run-hooks 'window-selection-change-functions)
            (should
             (= 1 herdr-layout-space-state-test--hook-calls))
            (setq herdr-layout-space-state-test--hook-calls 0)
            ;; A failed commit must also restore the exact hook values.
            (let ((transaction
                   (herdr-layout-space-state-prepare-switch
                    state frame
                    (plist-get keys :a) (plist-get keys :a-tab1))))
              (cl-letf
                  (((symbol-function
                     'herdr-layout-space-state-verify-foreign-side-windows)
                    (lambda (&rest _arguments)
                      (signal 'herdr-layout-space-state-error
                              '("injected foreign failure")))))
                (should-error
                 (herdr-layout-space-state-commit-switch
                  state transaction)
                 :type 'herdr-layout-space-state-error))
              (should
               (zerop herdr-layout-space-state-test--hook-calls))
              (dolist (hook
                       herdr-layout-space-state--layout-hook-variables)
                (should
                 (= 1
                    (cl-count
                     #'herdr-layout-space-state-test--hook-probe
                     (default-value hook))))))
            (herdr-layout-space-state-test--switch
             fixture (plist-get keys :ordinary)
             (plist-get keys :ordinary-tab)))
        (dolist (hook herdr-layout-space-state--layout-hook-variables)
          (remove-hook
           hook #'herdr-layout-space-state-test--hook-probe))
        (dolist (entry before)
          (should
           (equal (cdr entry)
                  (default-value (car entry)))))))))

(ert-deftest herdr-test-space-state-prepare-commit ()
  "Prepare freezes a generation; commit activates and restores the target."
  (herdr-layout-space-state-test--with-fixture
    (let* ((state (plist-get fixture :state))
           (keys (plist-get fixture :keys))
           (generation
            (herdr-layout-space-state-generation state))
           (count
            (herdr-layout-space-state-switch-count state))
           (transaction
            (herdr-layout-space-state-prepare-switch
             state frame
             (plist-get keys :a) (plist-get keys :a-tab1))))
      (should
       (herdr-layout-space-state-transaction-p transaction))
      (should
       (eq transaction
           (herdr-layout-space-state-pending state)))
      (should
       (= (1+ generation)
          (herdr-layout-space-state-transaction-generation
           transaction)))
      (should
       (= (1+ generation)
          (herdr-layout-space-state-generation state)))
      (should
       (equal (plist-get keys :ordinary)
              (herdr-layout-space-state-active-space state)))
      (herdr-layout-space-state-commit-switch state transaction)
      (should-not (herdr-layout-space-state-pending state))
      (should
       (eq 'committed
           (herdr-layout-space-state-transaction-phase transaction)))
      (should
       (equal (plist-get keys :a)
              (herdr-layout-space-state-active-space state)))
      (should
       (equal (plist-get keys :a-tab1)
              (herdr-layout-space-state-active-tab-key state)))
      (should
       (= (1+ count)
          (herdr-layout-space-state-switch-count state)))
      (should
       (herdr-layout-space-state-active-tab-workspace state))
      (herdr-layout-space-state-test--assert-central-restored
       frame
       (herdr-layout-space-state-test--tab
        fixture (plist-get keys :a) (plist-get keys :a-tab1))))))

(ert-deftest herdr-test-space-state-rollback-restores-without-switching ()
  "Rollback restores the previous central tree and active keys."
  (herdr-layout-space-state-test--with-fixture
    (let* ((state (plist-get fixture :state))
           (keys (plist-get fixture :keys))
           (count
            (herdr-layout-space-state-switch-count state))
           (transaction
            (herdr-layout-space-state-prepare-switch
             state frame
             (plist-get keys :b) (plist-get keys :b-tab1))))
      (herdr-layout-space-state-rollback-switch state transaction)
      (should-not (herdr-layout-space-state-pending state))
      (should
       (eq 'rolled-back
           (herdr-layout-space-state-transaction-phase transaction)))
      (should
       (equal (plist-get keys :ordinary)
              (herdr-layout-space-state-active-space state)))
      (should
       (equal (plist-get keys :ordinary-tab)
              (herdr-layout-space-state-active-tab-key state)))
      (should (= count
                 (herdr-layout-space-state-switch-count state)))
      (herdr-layout-space-state-test--assert-central-restored
       frame
       (herdr-layout-space-state-test--tab
        fixture (plist-get keys :ordinary)
        (plist-get keys :ordinary-tab))))))


(ert-deftest herdr-test-space-state-stale-transactions-are-rejected ()
  "Preparing twice and repeated or older commits are stale."
  (herdr-layout-space-state-test--with-fixture
    (let* ((state (plist-get fixture :state))
           (keys (plist-get fixture :keys))
           (generation
            (herdr-layout-space-state-generation state))
           (first
            (herdr-layout-space-state-prepare-switch
             state frame
             (plist-get keys :a) (plist-get keys :a-tab1))))
      ;; A second prepare while one is pending is rejected without changing
      ;; the frozen generation.
      (should-error
       (herdr-layout-space-state-prepare-switch
        state frame (plist-get keys :b) (plist-get keys :b-tab1))
       :type 'herdr-layout-space-state-stale-transaction)
      (should
       (= (1+ generation)
          (herdr-layout-space-state-generation state)))
      (should
       (eq first (herdr-layout-space-state-pending state)))
      (herdr-layout-space-state-rollback-switch state first)
      ;; Repeating a committed/rolled-back transaction is stale.
      (should-error
       (herdr-layout-space-state-commit-switch state first)
       :type 'herdr-layout-space-state-stale-transaction)
      (should-error
       (herdr-layout-space-state-rollback-switch state first)
       :type 'herdr-layout-space-state-stale-transaction)
      (let ((second
             (herdr-layout-space-state-prepare-switch
              state frame
              (plist-get keys :b) (plist-get keys :b-tab1))))
        ;; The old transaction cannot overtake the new pending one.
        (should-error
         (herdr-layout-space-state-commit-switch state first)
         :type 'herdr-layout-space-state-stale-transaction)
        (should
         (eq second (herdr-layout-space-state-pending state)))
        (herdr-layout-space-state-rollback-switch state second))
      (should-not (herdr-layout-space-state-pending state))
      (should
       (equal (plist-get keys :ordinary)
              (herdr-layout-space-state-active-space state))))))

(ert-deftest herdr-test-space-state-failed-commit-rolls-back ()
  "A commit failure restores windows, active keys and hooks."
  (herdr-layout-space-state-test--with-fixture
    (let* ((state (plist-get fixture :state))
           (keys (plist-get fixture :keys))
           (count
            (herdr-layout-space-state-switch-count state))
           (a-tab
            (herdr-layout-space-state-test--tab
             fixture (plist-get keys :a) (plist-get keys :a-tab1))))
      (herdr-layout-space-state-test--switch
       fixture (plist-get keys :a) (plist-get keys :a-tab1))
      (setq count (herdr-layout-space-state-switch-count state))
      (let ((transaction
             (herdr-layout-space-state-prepare-switch
              state frame
              (plist-get keys :b) (plist-get keys :b-tab1))))
        (cl-letf
            (((symbol-function
               'herdr-layout-space-state-verify-foreign-side-windows)
              (lambda (&rest _arguments)
                (signal 'herdr-layout-space-state-error
                        '("injected commit failure")))))
          (should-error
           (herdr-layout-space-state-commit-switch
            state transaction)
           :type 'herdr-layout-space-state-error))
        (should-not (herdr-layout-space-state-pending state))
        (should
         (eq 'rolled-back
             (herdr-layout-space-state-transaction-phase
              transaction)))
        (should (= count
                   (herdr-layout-space-state-switch-count state)))
        (should
         (equal (plist-get keys :a)
                (herdr-layout-space-state-active-space state)))
        (should
         (equal (plist-get keys :a-tab1)
                (herdr-layout-space-state-active-tab-key state)))
        (herdr-layout-space-state-test--assert-central-restored
         frame a-tab)
        (dolist (buffer (plist-get fixture :buffers))
          (should (buffer-live-p buffer))))
      (herdr-layout-space-state-test--assert-foreign
       frame (plist-get fixture :foreign-before)))))

(ert-deftest herdr-test-space-state-failed-prepare-restores-hooks ()
  "A prepare failure resumes hooks, keeps the active Tab and clears pending."
  (herdr-layout-space-state-test--with-fixture
    (let* ((state (plist-get fixture :state))
           (keys (plist-get fixture :keys))
           (generation
            (herdr-layout-space-state-generation state))
           (hooks
            (mapcar
             (lambda (hook)
               (cons hook (copy-sequence (default-value hook))))
             herdr-layout-space-state--layout-hook-variables)))
      (cl-letf
          (((symbol-function 'herdr-layout-space-state--capture-tab)
            (lambda (&rest _arguments)
              (signal 'herdr-layout-space-state-error
                      '("injected capture failure")))))
        (should-error
         (herdr-layout-space-state-prepare-switch
          state frame
          (plist-get keys :a) (plist-get keys :a-tab1))
         :type 'herdr-layout-space-state-error))
      (should-not (herdr-layout-space-state-pending state))
      (should
       (= (1+ generation)
          (herdr-layout-space-state-generation state)))
      (should
       (equal (plist-get keys :ordinary)
              (herdr-layout-space-state-active-space state)))
      (dolist (entry hooks)
        (should
         (equal (cdr entry)
                (default-value (car entry)))))
      (herdr-layout-space-state-test--assert-central-restored
       frame
       (herdr-layout-space-state-test--tab
        fixture (plist-get keys :ordinary)
        (plist-get keys :ordinary-tab))))))

;;; Pane selection data

(ert-deftest herdr-test-space-state-pane-fallback-data ()
  "Selected Pane falls back by Pane order, buffer and first live window."
  (herdr-layout-space-state-test--with-fixture
    (let* ((keys (plist-get fixture :keys))
           (a-key (plist-get keys :a))
           (a-tab-key (plist-get keys :a-tab1))
           (a-tab
            (herdr-layout-space-state-test--tab
             fixture a-key a-tab-key)))
      (herdr-layout-space-state-test--switch fixture a-key a-tab-key)
      ;; The captured selected Pane is restored.
      (should
       (equal
        (herdr-layout-space-state-tab-selected-pane-key a-tab)
        (window-parameter
         (frame-selected-window frame)
         herdr-layout-space-state-pane-key-parameter)))
      ;; A stale selected Pane falls back to the first saved Pane.  Mutate
      ;; the captured Tab after the next prepare, because prepare itself
      ;; refreshes the old Tab's captured selection.
      (let ((transaction
             (herdr-layout-space-state-prepare-switch
              (plist-get fixture :state) frame
              (plist-get keys :b) (plist-get keys :b-tab1))))
        (setf (herdr-layout-space-state-tab-selected-pane-key a-tab)
              (herdr-layout-space-state-test--pane-key
               "space-a" "tab-a1" "does-not-exist"))
        (herdr-layout-space-state-commit-switch
         (plist-get fixture :state) transaction))
      (herdr-layout-space-state-test--switch fixture a-key a-tab-key)
      (should
       (equal
        (herdr-layout-space-state-test--pane-key
         "space-a" "tab-a1" "p-a1")
        (window-parameter
         (frame-selected-window frame)
         herdr-layout-space-state-pane-key-parameter)))
      (should
       (equal
        (herdr-layout-space-state-test--pane-key
         "space-a" "tab-a1" "p-a1")
        (herdr-layout-space-state-tab-selected-pane-key a-tab)))
      ;; With no Pane order, the saved selected buffer wins.
      (let ((transaction
             (herdr-layout-space-state-prepare-switch
              (plist-get fixture :state) frame
              (plist-get keys :ordinary)
              (plist-get keys :ordinary-tab))))
        (setf (herdr-layout-space-state-tab-selected-pane-key a-tab)
              (herdr-layout-space-state-test--pane-key
               "space-a" "tab-a1" "missing")
              (herdr-layout-space-state-tab-pane-order a-tab) nil)
        (herdr-layout-space-state-commit-switch
         (plist-get fixture :state) transaction))
      (herdr-layout-space-state-test--switch fixture a-key a-tab-key)
      (should
       (equal
        (plist-get
         (herdr-layout-space-state-tab-snapshot a-tab)
         :selected-buffer)
        (window-buffer (frame-selected-window frame))))
      ;; A dead saved buffer falls back to the first live central window.
      (let ((transaction
             (herdr-layout-space-state-prepare-switch
              (plist-get fixture :state) frame
              (plist-get keys :b) (plist-get keys :b-tab1)))
            (dead (generate-new-buffer " *space-state-dead*")))
        (setf (plist-get (herdr-layout-space-state-tab-snapshot a-tab)
                         :selected-buffer)
              dead)
        (kill-buffer dead)
        (herdr-layout-space-state-commit-switch
         (plist-get fixture :state) transaction))
      (herdr-layout-space-state-test--switch fixture a-key a-tab-key)
      (should
       (herdr-layout-space-state-test--valid-selected-p frame))
      (should
       (herdr-layout-space-state-test--assert-foreign
        frame (plist-get fixture :foreign-before))))))

(ert-deftest herdr-test-space-state-pane-window-map-is-data ()
  "Pane mapping is read from Layout window parameters, not Session."
  (herdr-layout-space-state-test--with-fixture
    (ignore fixture)
    (let ((map
           (herdr-layout-space-state-pane-window-map frame)))
      (should (= 1 (length map)))
      (should
       (equal
        (herdr-layout-space-state-test--pane-key
         "ordinary" "tab-o1" "p-o1")
        (caar map)))
      (should (window-live-p (cdar map))))))

;;; Lifecycle

(ert-deftest herdr-test-space-state-delete-rename-recreate ()
  "Rename keeps the key; forget and recreate never close buffers."
  (herdr-layout-space-state-test--with-fixture
    (let* ((state (plist-get fixture :state))
           (keys (plist-get fixture :keys))
           (a-key (plist-get keys :a))
           (b-key (plist-get keys :b)))
      ;; Rename is keyed data only.
      (herdr-layout-space-state-rename-space
       state a-key "Alpha Renamed" "/tmp/alpha2")
      (let ((space (herdr-layout-space-state-space state a-key)))
        (should (equal "Alpha Renamed"
                       (herdr-layout-space-state-space-name space)))
        (should (= 3
                   (length (herdr-layout-space-state-tab-keys
                            state a-key)))))
      ;; Forget the active Tab of Space A: active moves to the next Tab and
      ;; buffers survive.
      (herdr-layout-space-state-test--switch
       fixture a-key (plist-get keys :a-tab2))
      (let ((a2a (nth 4 (plist-get fixture :buffers)))
            (a2b (nth 5 (plist-get fixture :buffers))))
        (herdr-layout-space-state-forget-tab
         state a-key (plist-get keys :a-tab2))
        (should (= 2
                   (length (herdr-layout-space-state-tab-keys
                            state a-key))))
        (should
         (equal (plist-get keys :a-tab1)
                (herdr-layout-space-state-active-tab-key state)))
        (should (buffer-live-p a2a))
        (should (buffer-live-p a2b))
        (herdr-layout-space-state-test--assert-selected frame))
      ;; Delete active Space B: the record disappears, buffers and the
      ;; current window tree remain.
      (herdr-layout-space-state-test--switch
       fixture b-key (plist-get keys :b-tab1))
      (let ((b-buffers (nthcdr 7 (butlast (plist-get fixture :buffers) 3))))
        (herdr-layout-space-state-forget-space state b-key)
        (should-not (herdr-layout-space-state-space state b-key))
        (should-not (herdr-layout-space-state-active-space state))
        (should-not (herdr-layout-space-state-tab-keys state b-key))
        (dolist (buffer b-buffers)
          (should (buffer-live-p buffer)))
        (should (= 4
                   (length
                    (herdr-layout-space-state-central-leaves frame)))))
      ;; Recreate B with the same stable key: empty workspace, no fake Pane.
      (let ((space
             (herdr-layout-space-state-recreate-space
              state b-key "Beta Recreated" "/tmp/beta2")))
        (should (equal "Beta Recreated"
                       (herdr-layout-space-state-space-name space)))
        (should (= 0
                   (length (herdr-layout-space-state-tab-keys
                            state b-key))))
        (should (herdr-layout-space-state-space-live-p space)))
      (herdr-layout-space-state-switch
       state frame b-key (plist-get keys :b-tab1))
      (should (= 1
                 (length
                  (herdr-layout-space-state-central-leaves frame))))
      (should
       (eq (get-buffer-create "*scratch*")
           (window-buffer (frame-selected-window frame))))
      (should-not
       (window-parameter
        (frame-selected-window frame)
        herdr-layout-space-state-pane-key-parameter))
      (herdr-layout-space-state-test--assert-foreign
       frame (plist-get fixture :foreign-before)))))

(ert-deftest herdr-test-space-state-forget-rejects-pending ()
  "Forgetting a Space or Tab during a prepared switch is rejected."
  (herdr-layout-space-state-test--with-fixture
    (let* ((state (plist-get fixture :state))
           (keys (plist-get fixture :keys))
           (transaction
            (herdr-layout-space-state-prepare-switch
             state frame
             (plist-get keys :a) (plist-get keys :a-tab1))))
      (should-error
       (herdr-layout-space-state-forget-space
        state (plist-get keys :b))
       :type 'herdr-layout-space-state-stale-transaction)
      (should-error
       (herdr-layout-space-state-forget-tab
        state (plist-get keys :a) (plist-get keys :a-tab2))
       :type 'herdr-layout-space-state-stale-transaction)
      (herdr-layout-space-state-rollback-switch state transaction))))

(ert-deftest herdr-test-space-state-cleanup-preserves-user-resources ()
  "Cleanup clears state only: buffers, foreign windows and tab-bar survive."
  (herdr-layout-space-state-test--with-fixture
    (let* ((state (plist-get fixture :state))
           (keys (plist-get fixture :keys))
           (user-buffer (generate-new-buffer " *space-state-user*"))
           (foreign-before (plist-get fixture :foreign-before))
           (transaction
            (herdr-layout-space-state-prepare-switch
             state frame
             (plist-get keys :a) (plist-get keys :a-tab1))))
      (unwind-protect
          (progn
            (should (herdr-layout-space-state-pending state))
            (herdr-layout-space-state-cleanup state)
            (should-not (herdr-layout-space-state-pending state))
            (should
             (= 0 (hash-table-count
                   (herdr-layout-space-state-spaces state))))
            (should-not (herdr-layout-space-state-active-space state))
            (should (= 0
                       (herdr-layout-space-state-generation state)))
            (should (= 0
                       (herdr-layout-space-state-switch-count state)))
            (should (eq 'cancelled
                        (herdr-layout-space-state-transaction-phase
                         transaction)))
            (should (buffer-live-p user-buffer))
            (dolist (buffer (plist-get fixture :buffers))
              (should (buffer-live-p buffer)))
            (herdr-layout-space-state-test--assert-foreign
             frame foreign-before)
            (herdr-layout-space-state-test--assert-selected frame)
            (when (boundp 'tab-bar-mode)
              (should-not tab-bar-mode)))
        (when (buffer-live-p user-buffer)
          (kill-buffer user-buffer))))))

;;; Tab-bar de-Space-ification

(ert-deftest herdr-test-space-state-never-creates-space-tabs ()
  "Switches neither require nor create Herdr Space tab-bar tabs."
  (herdr-layout-space-state-test--with-fixture
    (let* ((keys (plist-get fixture :keys))
           (targets
            (list (cons (plist-get keys :a) (plist-get keys :a-tab1))
                  (cons (plist-get keys :b) (plist-get keys :b-tab1))
                  (cons (plist-get keys :ordinary)
                        (plist-get keys :ordinary-tab)))))
      (when (boundp 'tab-bar-mode)
        (should-not tab-bar-mode)
        (dotimes (index 20)
          (let ((target (nth (% index 3) targets)))
            (herdr-layout-space-state-test--switch
             fixture (car target) (cdr target))
            (should-not tab-bar-mode)))
        ;; With tab-bar enabled for ordinary user tabs, switches must not
        ;; add, remove or mark any tab.
        (tab-bar-mode 1)
        (let ((tabs (tab-bar-tabs frame))
              (count (length (tab-bar-tabs frame))))
          (should-not
           (cl-find-if #'herdr-layout-tab-space-p tabs))
          (dotimes (index 20)
            (let ((target (nth (% index 3) targets)))
              (herdr-layout-space-state-test--switch
               fixture (car target) (cdr target))
              (should (= count
                         (length (tab-bar-tabs frame))))
              (should-not
               (cl-find-if #'herdr-layout-tab-space-p
                           (tab-bar-tabs frame)))
              (should-not
               (herdr-layout-space-tab-entries frame)))))))))

(ert-deftest herdr-test-space-state-source-is-tab-bar-and-session-free ()
  "The state engine has no tab-bar, Session, Runtime or Terminal edge."
  (let ((source
         (with-temp-buffer
           (insert-file-contents
            (locate-library "herdr-layout-space-state"))
           (buffer-substring-no-properties
            (point-min) (point-max)))))
    (dolist (forbidden
             '("tab-bar-new-tab"
               "tab-bar-close-tab"
               "tab-bar-tabs"
               "herdr-space-id"
               "herdr-layout-tab-set-space-key"
               "herdr-layout-tab-space-p"
               "herdr-layout-space-tab-marker"
               "herdr-layout-remove-space-tabs"
               "(require 'herdr-session"
               "(require 'herdr-app"
               "(require 'herdr-runtime"
               "(require 'herdr-terminal"
               "herdr-session-"
               "herdr-terminal-"
               "herdr-app-"))
      (should-not
       (string-match-p (regexp-quote forbidden) source)))
    (should (string-match-p
             "(provide 'herdr-layout-space-state)" source))
    (dolist (function
             '(herdr-layout-space-state-create
               herdr-layout-space-state-capture-tab
               herdr-layout-space-state-prepare-switch
               herdr-layout-space-state-commit-switch
               herdr-layout-space-state-rollback-switch
               herdr-layout-space-state-forget-space
               herdr-layout-space-state-forget-tab
               herdr-layout-space-state-active-tab-workspace))
      (should (fboundp function)))))

;;; herdr-layout-space-state-tests.el ends here
