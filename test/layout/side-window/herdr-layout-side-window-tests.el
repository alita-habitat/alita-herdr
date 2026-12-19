;;; herdr-layout-side-window-tests.el --- Side Window model/render tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Coverage for the all-Space Side Window model, stable hits, fold and
;; selection separation, independent Agents grouping, settings, icons,
;; refresh state preservation and side-effect boundaries.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hl-line)
(require 'herdr-layout)
(require 'herdr-layout-side-window)
(require 'herdr-test-helper)

(defvar herdr-layout-side-window-tests--dispatched nil
  "Hits recorded by the test dispatcher.")

;;;; Fixtures

(defun herdr-layout-side-window-tests--terminal-key (core address)
  "Return a stable Terminal key for CORE and ADDRESS."
  (list :core-id core :address address))

(defun herdr-layout-side-window-tests--pane
    (id type terminal &optional title)
  "Return a normalized Pane entry."
  (list :pane-id id
        :title title
        :content (list :type type :terminal terminal)))

(defun herdr-layout-side-window-tests--tab (id name panes)
  "Return a normalized Tab entry."
  (list :tab-id id :name name :panes panes))

(defun herdr-layout-side-window-tests--space
    (machine space name tabs)
  "Return a normalized Space entry."
  (list :machine-id machine
        :space-id space
        :name name
        :folder (format "/tmp/%s" space)
        :tabs tabs))

(defun herdr-layout-side-window-tests--agent
    (core address title status &optional status-ms)
  "Return an Agent projection entry."
  (list :key (herdr-layout-side-window-tests--terminal-key core address)
        :terminal-address address
        :status (intern (if (string-empty-p status) "idle" status))
        :status-word status
        :status-ms status-ms
        :title title
        :cwd "/tmp"
        :terminal-state 'live))

(defun herdr-layout-side-window-tests--fixture (&optional extra-agents)
  "Return (SPACES ACTIVE-SPACE-KEY ACTIVE-TAB-KEYS AGENTS ACTIVE-PANE).
Three Spaces: Alpha with two Tabs and two Agents, Beta with one Tab and one
Agent, and Gamma with no Tabs.  Alpha is current, its second Tab is current,
and its second Tab's Pane p3 is focused.  EXTRA-AGENTS is appended."
  (let* ((machine "core-test")
         (space-a (herdr-layout-space-key machine "space-a"))
         (space-b (herdr-layout-space-key machine "space-b"))
         (tab-a2 (herdr-layout-tab-key machine "space-a" "tab-a2"))
         (tab-b1 (herdr-layout-tab-key machine "space-b" "tab-b1"))
         (pane-p3 (herdr-layout-pane-key
                   machine "space-a" "tab-a2" "p3"))
         (active-tabs (make-hash-table :test #'equal))
         (now (* 1000 (round (float-time)))))
    (puthash space-a tab-a2 active-tabs)
    (puthash space-b tab-b1 active-tabs)
    (list
     (list
      (herdr-layout-side-window-tests--space
       machine "space-a" "Alpha"
       (list
        (herdr-layout-side-window-tests--tab
         "tab-a1" "main"
         (list
          (herdr-layout-side-window-tests--pane
           "p1" 'terminal "/dev/term-a1")
          (herdr-layout-side-window-tests--pane
           "p2" 'terminal "/dev/term-a2")))
        (herdr-layout-side-window-tests--tab
         "tab-a2" "dev"
         (list
          (herdr-layout-side-window-tests--pane
           "p3" 'terminal "/dev/term-a3")))))
      (herdr-layout-side-window-tests--space
       machine "space-b" "Beta"
       (list
        (herdr-layout-side-window-tests--tab
         "tab-b1" "beta-main"
         (list
          (herdr-layout-side-window-tests--pane
           "p4" 'terminal "/dev/term-b1")))))
      (herdr-layout-side-window-tests--space
       machine "space-c" "Gamma" nil))
     space-a active-tabs
     (append
      (list
       (herdr-layout-side-window-tests--agent
        machine "/dev/term-a1" "Build" "working" (- now 125000))
       (herdr-layout-side-window-tests--agent
        machine "/dev/term-a3" "Review" "idle" 1100)
       (herdr-layout-side-window-tests--agent
        machine "/dev/term-b1" "Deploy" "waiting" nil))
      extra-agents)
     pane-p3)))

(defun herdr-layout-side-window-tests--model (&optional extra-agents)
  "Return the standard Side Window model."
  (let ((fixture
         (herdr-layout-side-window-tests--fixture extra-agents)))
    (herdr-layout-side-window-model
     (nth 0 fixture) (nth 1 fixture) (nth 2 fixture)
     (nth 3 fixture) (nth 4 fixture))))

(defun herdr-layout-side-window-tests--buffer ()
  "Return a fresh temporary buffer."
  (generate-new-buffer " *herdr-side-window-tests*"))

(defmacro herdr-layout-side-window-tests--with-buffer (buffer &rest body)
  "Run BODY with BUFFER bound to a fresh buffer, then kill it."
  (declare (indent 1))
  `(let ((,buffer (herdr-layout-side-window-tests--buffer)))
     (unwind-protect
         (progn ,@body)
       (when (buffer-live-p ,buffer)
         (kill-buffer ,buffer)))))

(defun herdr-layout-side-window-tests--text (buffer)
  "Return BUFFER's text."
  (with-current-buffer buffer (buffer-string)))

(defun herdr-layout-side-window-tests--line-position (buffer regexp)
  "Return the beginning of the first line matching REGEXP in BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward regexp nil t)
        (line-beginning-position)))))

(defun herdr-layout-side-window-tests--hit-identity (hit)
  "Return a comparable identity for HIT."
  (list (plist-get hit :kind)
        (plist-get hit :key)
        (plist-get hit :space-key)
        (plist-get hit :tab-key)
        (plist-get hit :action)))

(defun herdr-layout-side-window-tests--hits (buffer)
  "Return every distinct hit in BUFFER in buffer order."
  (with-current-buffer buffer
    (let (hits (seen (make-hash-table :test #'equal)))
      (save-excursion
        (goto-char (point-min))
        (while (< (point) (point-max))
          (let ((hit (herdr-layout-side-window-hit-at-pos (point))))
            (when hit
              (let ((identity
                     (herdr-layout-side-window-tests--hit-identity hit)))
                (unless (gethash identity seen)
                  (puthash identity t seen)
                  (push hit hits)))))
          (forward-char 1)))
      (nreverse hits))))

(defun herdr-layout-side-window-tests--hit-actions (hits)
  "Return HITS' action list."
  (mapcar (lambda (hit) (plist-get hit :action)) hits))

(defun herdr-layout-side-window-tests--count-action (hits action)
  "Return how many HITS carry ACTION."
  (cl-count action hits :key (lambda (hit) (plist-get hit :action))))

;;;; Model

(ert-deftest herdr-layout-side-window-model-orders-spaces-panes-and-agents ()
  "The model keeps projection order, stable keys and exact counts."
  (let* ((model (herdr-layout-side-window-tests--model))
         (spaces (plist-get model :spaces))
         (alpha (nth 0 spaces))
         (beta (nth 1 spaces))
         (gamma (nth 2 spaces))
         (dev (nth 1 (plist-get alpha :tabs)))
         (pane (car (plist-get dev :panes)))
         (agent (car (plist-get model :agents))))
    (should (= 3 (plist-get model :space-count)))
    (should (= 3 (plist-get model :agent-count)))
    (should (equal '("Alpha" "Beta" "Gamma")
                   (mapcar (lambda (space) (plist-get space :name))
                           spaces)))
    (should (plist-get alpha :current))
    (should-not (plist-get beta :current))
    (should-not (plist-get gamma :current))
    (should (= 2 (plist-get alpha :tab-count)))
    (should (= 2 (plist-get alpha :agent-count)))
    (should (= 1 (plist-get beta :agent-count)))
    (should (= 0 (plist-get gamma :agent-count)))
    (should (plist-get dev :current))
    (should (plist-get pane :focused))
    (should (equal "Shell" (plist-get pane :label)))
    (should (equal (nth 4 (herdr-layout-side-window-tests--fixture))
                   (plist-get pane :pane-key)))
    (should (equal "Alpha" (plist-get agent :space-name)))
    (should (equal "main" (plist-get agent :tab-name)))
    (should (eq 'working (plist-get agent :status-group)))
    (should (equal "Working" (plist-get agent :status-label)))
    ;; Agent order is projection order, not status order.
    (should (equal '("Build" "Review" "Deploy")
                   (mapcar (lambda (item) (plist-get item :title))
                           (plist-get model :agents))))))

(ert-deftest herdr-layout-side-window-agent-without-pane-stays-current ()
  "A live Agent is not dropped just because no visible Pane references it.
This keeps the current Agents list derived from Session Agents rather than
from Pane visibility."
  (let* ((model
          (herdr-layout-side-window-tests--model
           (list
            (herdr-layout-side-window-tests--agent
             "core-test" "/dev/orphan" "Orphan" "working"))))
         (agent
          (cl-find-if
           (lambda (entry)
             (equal "Orphan" (plist-get entry :title)))
           (plist-get model :agents))))
    (should agent)
    (should (= 4 (plist-get model :agent-count)))
    (should-not (plist-get agent :space-name))))

(ert-deftest herdr-layout-side-window-agent-groups-are-stable ()
  "Agent grouping is Working, Waiting, Idle, then unknown statuses."
  (let* ((model (herdr-layout-side-window-tests--model))
         (agents (append
                  (plist-get model :agents)
                  (list
                   (herdr-layout-side-window-tests--agent
                    "curious" "/dev/term-x" "Mystery" "curious"))))
         (groups (herdr-layout-side-window-agent-groups agents)))
    (should (equal '("Working" "Waiting" "Idle" "Curious")
                   (mapcar (lambda (group)
                             (plist-get group :label))
                           groups)))
    (should (equal '("Build")
                   (mapcar (lambda (item) (plist-get item :title))
                           (plist-get (nth 0 groups) :agents))))
    (should (= 1 (length (plist-get (nth 3 groups) :agents))))))

(ert-deftest herdr-layout-side-window-agent-status-groups-match-core-words ()
  "blocked/error map to Waiting, done is distinct from idle."
  (dolist (case '(("working" . working)
                  ("blocked" . waiting)
                  ("error" . waiting)
                  ("waiting" . waiting)
                  ("done" . done)
                  ("idle" . idle)))
    (let ((group
           (herdr-layout-side-window--status-group (car case))))
      (should (eq (cdr case) (plist-get group :key))))))

(ert-deftest herdr-layout-side-window-agent-transition-updates-layout ()
  "A Terminal transition immediately updates Session-derived Agent state.
This is the Core -> Session -> Layout -> Side Window path; it must not wait
for a full projection or a Settings interaction."
  (let* ((layout (herdr-layout-create 'side-window-agent-sync))
         (state (herdr-layout--state layout))
         (machine "core-sync")
         (space-key (herdr-layout-space-key machine "space-a"))
         (tab-key (herdr-layout-tab-key machine "space-a" "tab-a"))
         (pane-key (herdr-layout-pane-key
                    machine "space-a" "tab-a" "pane-a"))
         (terminal-key (herdr-layout-side-window-tests--terminal-key
                        machine "/dev/term-a1"))
         (path (list :space-key space-key
                     :tab-key tab-key
                     :pane-key pane-key
                     :display-p t))
         (space (list :space-key space-key
                      :machine-id machine
                      :space-id "space-a"
                      :name "Alpha"
                      :folder "/tmp/a"
                      :tabs (list (list :space-key space-key
                                        :tab-key tab-key
                                        :tab-id "tab-a"
                                        :name "main"
                                        :panes nil))))
         (agent (list :key terminal-key
                      :terminal-address "/dev/term-a1"
                      :status (list (cons "state" "working"))
                      :status-word "working"
                      :status-ms 1000
                      :turn 1
                      :title "Build"
                      :cwd "/tmp"))
         (record (list :address "/dev/term-a1"
                       :key terminal-key
                       :state 'live
                       :status (list (cons "state" "working"))
                       :status-ms 1000
                       :turn 1))
         (active-tabs (make-hash-table :test #'equal)))
    (puthash space-key tab-key active-tabs)
    (setf (herdr-layout-ui-projection state)
          (list :projection-version 1
                :agents nil
                :terminals nil
                :documents nil)
          (herdr-layout-ui-pane-projection state)
          (list :spaces (list space)
                :agents nil
                :agent-paths (list (cons terminal-key path))))
    (let* ((data
            (list :terminal "/dev/term-a1"
                  :key terminal-key
                  :seq 10
                  :transition (list :kind "status"
                                    :terminal "/dev/term-a1"
                                    :key terminal-key
                                    :seq 10)
                  :record record
                  :agent agent
                  :agent-present t))
           (result
            (herdr-layout--apply-terminal-transition
             layout state (list :payload data :context nil)))
           (next (car result))
           (pane-projection
            (herdr-layout-ui-pane-projection next))
           (model
            (herdr-layout-side-window-model
             (plist-get pane-projection :spaces)
             space-key active-tabs
             (plist-get pane-projection :agents)
             nil)))
      (should (= 1 (length (plist-get pane-projection :agents))))
      (should (= 1 (length (plist-get
                            (herdr-layout-ui-projection next) :agents))))
      (should (= 1 (plist-get model :agent-count)))
      (should (equal terminal-key
                     (plist-get (car (plist-get model :agents)) :key)))
      ;; The Agent exits while its Terminal stays live: the transition
      ;; removes it immediately from both projections.
      (let* ((removal (copy-tree data t)))
        (setq removal
              (plist-put removal :agent nil)
              removal (plist-put removal :agent-present nil)
              removal (plist-put removal :seq 11)
              removal (plist-put removal :transition
                                 (list :kind "status"
                                       :terminal "/dev/term-a1"
                                       :key terminal-key
                                       :seq 11)))
        (let* ((result
                (herdr-layout--apply-terminal-transition
                 layout next (list :payload removal :context nil)))
               (after (car result)))
          (should-not
           (plist-get (herdr-layout-ui-pane-projection after) :agents))
          (should-not
           (plist-get (herdr-layout-ui-projection after) :agents)))))))

(defun herdr-layout-side-window-tests--turn-model (key status title)
  "Project one turn of KEY with STATUS and TITLE, or no Agent for nil STATUS."
  (let ((fixture (herdr-layout-side-window-tests--fixture)))
    (herdr-layout-side-window-model
     (nth 0 fixture) (nth 1 fixture) (nth 2 fixture)
     (when status
       (list (plist-put (herdr-layout-side-window-tests--agent
                         (plist-get key :core-id) (plist-get key :address)
                         title status)
                        :turn 7)))
     (nth 4 fixture))))

(defun herdr-layout-side-window-tests--check-completion (title label face wide)
  "Check TITLE under LABEL with FACE and details only when WIDE."
  (goto-char (point-min))
  (let ((text (buffer-substring-no-properties (point-min) (point-max))))
    (should (string-match-p (concat (upcase label) "  1") text))
    (should-not (string-match-p (if (equal label "Done") "IDLE" "DONE") text))
    (should (eq wide (and (string-match-p " · " text) t))))
  (search-forward (upcase label))
  (forward-line 1)
  (should (search-forward title (line-end-position) t))
  (should (memq face (ensure-list (get-text-property
                                 (+ 2 (line-beginning-position)) 'face))))
  (when wide (should (search-forward (concat " · " label) nil t))))

(ert-deftest herdr-layout-side-window-t43-completion ()
  "A completed turn stays in Done through title changes until RET."
  (dolist (width '(48 20))
    (with-temp-buffer
      (let* ((herdr-layout-side-window-width width)
             (key (herdr-layout-side-window-tests--terminal-key
                   "core-test" "/dev/term-a1"))
             (payload (list :terminal-key key))
             (wide (> width 22)))
        (herdr-layout-side-window-render-agents
         (current-buffer)
         (herdr-layout-side-window-tests--turn-model key "working" "Build"))
        (setq-local herdr-layout-buffer-role 'side-window
                    herdr-layout-side-window-dispatch-function #'ignore)
        (herdr-layout-side-window-update-terminal
         nil (current-buffer) payload
         (herdr-layout-side-window-tests--turn-model key "idle" "Build"))
        (dolist (title '("Build" "First" "Final"))
          (unless (equal title "Build")
            (let ((header-end (save-excursion
                                (goto-char (point-min))
                                (line-beginning-position 3))))
              (let ((before-change-functions
                     (list (lambda (start _end) (should (>= start header-end))))))
                (herdr-layout-side-window-update-terminal
                 nil (current-buffer) (list :terminal-key key :title title) nil))))
          (herdr-layout-side-window-tests--check-completion
           title "Done" 'herdr-layout-side-window-done-face wide))
        (goto-char (herdr-layout-side-window-tests--line-position
                    (current-buffer) "Final"))
        (herdr-layout-side-window-agents-ret)
        (herdr-layout-side-window-tests--check-completion
         "Final" "Idle" 'herdr-layout-side-window-idle-face wide)))))

(ert-deftest herdr-layout-side-window-t43-render-parity ()
  "Incremental changes match full rendering through the last Agent's exit."
  (dolist (width '(48 20))
    (let ((herdr-layout-side-window-width width)
          (key (herdr-layout-side-window-tests--terminal-key
                "core-test" "/dev/term-a2")))
      (with-temp-buffer
        (herdr-layout-side-window-render-agents
         (current-buffer)
         (herdr-layout-side-window-tests--turn-model key nil nil))
        (dolist (status '(nil "working" "blocked" "error" "idle" nil))
          (let ((model (herdr-layout-side-window-tests--turn-model
                        key status "Build")))
            (herdr-layout-side-window-update-terminal
             nil (current-buffer) (list :terminal-key key) model)
            (should
             (equal-including-properties
              (buffer-string)
              (with-temp-buffer
                (herdr-layout-side-window-render-agents (current-buffer) model)
                (buffer-string))))))))))

(ert-deftest herdr-layout-side-window-t43-empty-stays-intact ()
  "A terminal update with no Agents leaves the empty row intact."
  (with-temp-buffer
    (let* ((key (herdr-layout-side-window-tests--terminal-key
                 "core-test" "/dev/term-a2"))
           (model (herdr-layout-side-window-tests--turn-model key nil nil)))
      (herdr-layout-side-window-render-agents (current-buffer) model)
      (should (string-match-p "(no agents)" (buffer-string)))
      (let ((tick (buffer-chars-modified-tick)))
        (herdr-layout-side-window-update-terminal
         nil (current-buffer) (list :terminal-key key) model)
        (should (= tick (buffer-chars-modified-tick)))))))

(ert-deftest herdr-layout-side-window-done-becomes-idle-when-seen ()
  "A finished unseen turn is Done; marking it seen makes it Idle."
  (let* ((key (herdr-layout-side-window-tests--terminal-key
               "core-test" "/dev/term-done"))
         (agent (herdr-layout-side-window-tests--agent
                 "core-test" "/dev/term-done" "Done Agent" "idle"))
         (agent (plist-put (copy-tree agent t) :turn 1))
         (effective
          (herdr-layout-side-window--effective-agent agent)))
    ;; First observation marks the current turn seen: Idle.
    (should (eq 'idle (plist-get effective :status-group)))
    (let ((next (plist-put (copy-tree agent t) :turn 2)))
      (setq effective
            (herdr-layout-side-window--effective-agent next))
      (should (eq 'done (plist-get effective :status-group))))
    (herdr-layout-side-window--mark-agent-seen key 2)
    (setq effective
          (herdr-layout-side-window--effective-agent
           (plist-put (copy-tree agent t) :turn 2)))
    (should (eq 'idle (plist-get effective :status-group)))))

(ert-deftest herdr-layout-side-window-pane-id-is-not-a-label ()
  "A Pane whose fallback title is its id shows Shell instead."
  (let* ((machine "core-label")
         (pane
          (herdr-layout-side-window-tests--pane
           "pane-internal" 'terminal "term-1"))
         (pane (plist-put pane :title "pane-internal"))
         (space
          (herdr-layout-side-window-tests--space
           machine "space-label" "Label"
           (list
            (herdr-layout-side-window-tests--tab
             "tab-label" "main" (list pane)))))
         (model
          (herdr-layout-side-window-model
           (list space)
           (herdr-layout-space-key machine "space-label")
           nil nil nil))
         (tab (car (plist-get (car (plist-get model :spaces)) :tabs))))
    (should (equal "Shell"
                   (plist-get (car (plist-get tab :panes)) :label)))))

(ert-deftest herdr-layout-side-window-rejects-invalid-active-keys ()
  "Malformed active Space and Pane keys are ignored instead of invented."
  (should-error
   (herdr-layout-side-window-model
    nil (list :machine-id "" :space-id "s") nil nil)
   :type 'herdr-layout-error)
  (let ((model
         (herdr-layout-side-window-model
          nil nil nil nil (list :machine-id "core" :space-id "s"
                                :tab-id "t" :pane-id "missing"))))
    (should (null (plist-get model :active-pane-key)))
    (should (null (plist-get model :spaces)))))

;;;; Spaces rendering

(ert-deftest herdr-layout-side-window-render-spaces-tree ()
  "The Spaces zone shows a Space/Tab/Pane tree with fold and select hits."
  (herdr-layout-side-window-tests--with-buffer buffer
    (herdr-layout-side-window-render-all-spaces
     buffer (herdr-layout-side-window-tests--model))
    (let* ((text (herdr-layout-side-window-tests--text buffer))
           (hits (herdr-layout-side-window-tests--hits buffer)))
      (should (string-match-p "^Spaces" text))
      (should (string-match-p "Alpha" text))
      (should (string-match-p "dev" text))
      (should (string-match-p "│" text))
      ;; A Terminal Pane with an Agent uses the Agent title and icon, never
      ;; the internal Pane id or Terminal address.
      (should (string-match-p "✦ Review" text))
      (should-not (string-match-p "/dev/term-a3" text))
      ;; Internal Pane ids never leak into the display.
      (should-not (string-match-p "\\bp1\\b" text))
      (should-not (string-match-p "\\bp3\\b" text))
      ;; Non-current Space and non-current Tab are collapsed by default.
      (should-not (string-match-p "beta-main" text))
      (dolist (action '(space-select space-toggle tab-select tab-toggle
                        pane-select tab-new space-new))
        (should (>= (herdr-layout-side-window-tests--count-action
                     hits action)
                    1)))
      (should (= 3 (herdr-layout-side-window-tests--count-action
                    hits 'space-select)))
      (should (= 2 (herdr-layout-side-window-tests--count-action
                    hits 'tab-select)))
      (should (= 1 (herdr-layout-side-window-tests--count-action
                    hits 'pane-select)))
      ;; The statistics are replaced by one Tab + per Space.
      (should (= 3 (herdr-layout-side-window-tests--count-action
                    hits 'tab-new)))
      (should (= 0 (herdr-layout-side-window-tests--count-action
                    hits 'terminal-new))))))

(ert-deftest herdr-layout-side-window-fold-is-separate-from-selection ()
  "TAB changes only local fold state and never dispatches a selection."
  (let ((herdr-layout-side-window-tests--dispatched nil))
    (herdr-layout-side-window-tests--with-buffer buffer
      (with-current-buffer buffer
        (setq-local herdr-layout-side-window-dispatch-function
                    (lambda (hit)
                      (push hit herdr-layout-side-window-tests--dispatched))))
      (herdr-layout-side-window-render-all-spaces
       buffer (herdr-layout-side-window-tests--model))
      (let ((tab-line
             (herdr-layout-side-window-tests--line-position
              buffer "dev")))
        (should tab-line)
        (with-current-buffer buffer
          (goto-char tab-line)
          (herdr-layout-side-window-toggle-fold-at-point)
          (should (string-match-p "▸ ▤ dev" (buffer-string)))
          (should-not (string-match-p "Review" (buffer-string)))
          (should-not herdr-layout-side-window-tests--dispatched)
          (herdr-layout-side-window-toggle-fold-at-point)
          (should (string-match-p "Review" (buffer-string)))
          (should-not herdr-layout-side-window-tests--dispatched)
          ;; RET dispatches the same row instead.
          (herdr-layout-side-window-spaces-ret)
          (should (= 1 (length
                        herdr-layout-side-window-tests--dispatched))))))))

(ert-deftest herdr-layout-side-window-space-fold-hides-tabs ()
  "Collapsing a Space hides its Tabs without changing selection."
  (herdr-layout-side-window-tests--with-buffer buffer
    (herdr-layout-side-window-render-all-spaces
     buffer (herdr-layout-side-window-tests--model))
    (let ((space-line
           (herdr-layout-side-window-tests--line-position buffer "Alpha")))
      (with-current-buffer buffer
        (goto-char space-line)
        (herdr-layout-side-window-toggle-fold-at-point)
        (should-not (string-match-p "dev" (buffer-string)))
        (herdr-layout-side-window-toggle-fold-at-point)
        (should (string-match-p "dev" (buffer-string)))))))

(ert-deftest herdr-layout-side-window-hit-rejects-stale-keys ()
  "Stale or removed keys do not produce a canonical hit."
  (let ((model (herdr-layout-side-window-tests--model)))
    (should-not
     (herdr-layout-side-window--canonical-hit
      (list :kind 'agent
            :key (herdr-layout-side-window-tests--terminal-key
                  "core-test" "/dev/missing")
            :action 'agent-focus)
      model))
    (should-not
     (herdr-layout-side-window--canonical-hit
      (list :kind 'space :key nil :action 'space-select)
      model))
    (should-not
     (herdr-layout-side-window--canonical-hit
      (list :kind 'action :action 'not-a-real-action)
      model))))

;;;; Agents rendering and time

(ert-deftest herdr-layout-side-window-render-agents-groups-and-times ()
  "The Agents zone groups by status and shows only available times."
  (let* ((now (* 1000 (round (float-time))))
         (model (herdr-layout-side-window-tests--model)))
    (herdr-layout-side-window-tests--with-buffer buffer
      (herdr-layout-side-window-render-agents buffer model)
      (let ((text (herdr-layout-side-window-tests--text buffer)))
        (should (string-match-p "^Agents" text))
        (should (string-match-p "● WORKING  1" text))
        (should (string-match-p "● WAITING  1" text))
        (should (string-match-p "● IDLE  1" text))
        (should (string-match-p "Build" text))
        (should (string-match-p "Alpha / main · working" text))
        (should (string-match-p "Deploy" text))
        (should (string-match-p "Beta / beta-main · waiting" text))
        (should (string-match-p "2m" text))
        ;; The status dot is the only icon in an Agent row.
        (should-not (string-match-p "✦" text))
        ;; Small non-epoch fixtures do not produce a fake 1970 date.
        (should-not (string-match-p "2000" text)))
      (ignore now))))

(ert-deftest herdr-layout-side-window-focus-return-and-hits ()
  "Agent rows dispatch their stable Terminal key on RET."
  (let ((herdr-layout-side-window-tests--dispatched nil))
    (herdr-layout-side-window-tests--with-buffer buffer
      (with-current-buffer buffer
        (setq-local herdr-layout-side-window-dispatch-function
                    (lambda (hit)
                      (push hit herdr-layout-side-window-tests--dispatched))))
      (herdr-layout-side-window-render-agents
       buffer (herdr-layout-side-window-tests--model))
      (let ((line
             (herdr-layout-side-window-tests--line-position buffer "Build")))
        (with-current-buffer buffer
          (goto-char line)
          (herdr-layout-side-window-agents-ret)))
      (should (= 1 (length herdr-layout-side-window-tests--dispatched)))
      (should (eq 'agent-focus
                  (plist-get (car herdr-layout-side-window-tests--dispatched)
                             :action))))))

(ert-deftest herdr-layout-side-window-independent-expansion ()
  "Switching the current Space does not collapse another expanded Space/Tab."
  (herdr-layout-side-window-tests--with-buffer buffer
    (let* ((fixture (herdr-layout-side-window-tests--fixture))
           (spaces (nth 0 fixture))
           (agents (nth 3 fixture))
           (space-b (herdr-layout-space-key "core-test" "space-b"))
           (tab-b1 (herdr-layout-tab-key
                    "core-test" "space-b" "tab-b1"))
           (active-tabs (make-hash-table :test #'equal)))
      (puthash space-b tab-b1 active-tabs)
      (herdr-layout-side-window-render-all-spaces
       buffer
       (herdr-layout-side-window-model
        spaces (nth 1 fixture) (nth 2 fixture) agents nil))
      (herdr-layout-side-window-render-all-spaces
       buffer
       (herdr-layout-side-window-model
        spaces space-b active-tabs agents nil))
      (let ((text (herdr-layout-side-window-tests--text buffer)))
        ;; Alpha was current before Beta; its current Tab remains expanded.
        (should (string-match-p "dev" text))
        (should (string-match-p "beta-main" text))))))

(ert-deftest herdr-layout-side-window-space-row-path-and-plus ()
  "A Space row keeps its name, inline truncated path, and fixed + button."
  (herdr-layout-side-window-tests--with-buffer buffer
    (let* ((long-folder
            "/tmp/a/very/long/workspace/path/that/needs/truncation")
           (space (list :machine-id "core-row"
                        :space-id "space-row"
                        :name "Alpha"
                        :folder long-folder
                        :tabs nil))
           (space-key
            (herdr-layout-space-key "core-row" "space-row"))
           (model (herdr-layout-side-window-model
                   (list space) space-key nil nil nil)))
      (herdr-layout-side-window-render-all-spaces buffer model)
      (with-current-buffer buffer
        (let ((lines (split-string (buffer-string) "\n" t))
              (row (herdr-layout-side-window-tests--line-position
                    buffer "Alpha")))
          (should (= 3 (length lines)))
          (should (string-match-p "Alpha" (nth 1 lines)))
          (should (string-match-p "…" (nth 1 lines)))
          (should (string-suffix-p "+ " (nth 1 lines)))
          (should (equal long-folder
                         (get-text-property row 'help-echo)))
          (should (= 1
                     (herdr-layout-side-window-tests--count-action
                      (herdr-layout-side-window-tests--hits buffer)
                      'tab-new))))))))

(ert-deftest herdr-layout-side-window-rename-helpers-use-commands ()
  "Right-click rename helpers share the Commands rename path."
  (herdr-layout-side-window-tests--with-buffer buffer
    (herdr-layout-side-window-render-all-spaces
     buffer (herdr-layout-side-window-tests--model))
    (with-current-buffer buffer
      (let* ((space-line
              (herdr-layout-side-window-tests--line-position
               buffer "Alpha"))
             (space-hit nil)
             (calls nil)
             (herdr-layout-side-window-read-string-function
              (lambda (&rest _arguments) "Renamed Space")))
        (goto-char space-line)
        (search-forward "Alpha")
        (setq space-hit
              (herdr-layout-side-window-hit-at-pos (match-beginning 0)))
        (cl-letf
            (((symbol-function 'herdr-commands-submit)
              (lambda (command arguments &rest _arguments)
                (push (cons command arguments) calls))))
          (herdr-layout-side-window--rename-space space-hit)
          (should (eq 'herdr-space-rename (caar calls)))
          (should (equal "Renamed Space"
                         (plist-get (cdar calls) :name)))
          (should (equal (plist-get space-hit :space-key)
                         (plist-get (cdar calls) :space-key)))
          ;; Tab rename uses the same command boundary.
          (let* ((tab-line
                  (herdr-layout-side-window-tests--line-position
                   buffer "dev"))
                 (tab-hit nil))
            (goto-char tab-line)
            (setq tab-hit
                  (herdr-layout-side-window-hit-at-pos
                   (line-beginning-position)))
            (herdr-layout-side-window--rename-tab tab-hit))
          (should (eq 'herdr-tab-rename (caar calls))))))))

;;;; Mouse sequence

(ert-deftest herdr-layout-side-window-mouse-click-runs-once ()
  "A full press/release sequence dispatches exactly one row action.
Only mouse-1 is bound on rows; down-mouse-1 must stay unbound so a click
cannot execute the same command twice."
  (let ((herdr-layout-side-window-tests--dispatched nil))
    (herdr-layout-side-window-tests--with-buffer buffer
      (herdr-layout-side-window-render-all-spaces
       buffer (herdr-layout-side-window-tests--model))
      (with-current-buffer buffer
        (setq-local herdr-layout-side-window-dispatch-function
                    (lambda (hit)
                      (push hit herdr-layout-side-window-tests--dispatched))))
      (let ((window (split-window (selected-window)))
            (line (herdr-layout-side-window-tests--line-position
                   buffer "Alpha")))
        (with-current-buffer buffer
          (goto-char line)
          (search-forward "Alpha")
          (setq line (match-beginning 0)))
        (unwind-protect
            (progn
              (set-window-buffer window buffer)
              (with-current-buffer buffer
                ;; The mode map has no press binding; Emacs' global
                ;; mouse-drag-region may still see the press, but it never
                ;; reaches the Side Window dispatcher.
                (should-not
                 (lookup-key
                  alita-herdr-sidebar-mode-map
                  [down-mouse-1]))
                (should
                 (eq (key-binding [mouse-1])
                     #'herdr-internal-side-window-spaces-mouse-select))
                (let* ((event
                        (list 'mouse-1
                              (list window line '(0 . 0) 0)))
                       (press
                        (lookup-key
                         alita-herdr-sidebar-mode-map
                         [down-mouse-1]))
                       (release (key-binding [mouse-1])))
                  (should-not press)
                  (should-not herdr-layout-side-window-tests--dispatched)
                  (funcall release event)
                  (should (= 1 (length
                                herdr-layout-side-window-tests--dispatched)))
                  (should (eq 'space-select
                              (plist-get
                               (car herdr-layout-side-window-tests--dispatched)
                               :action))))))
          (when (window-live-p window)
            (delete-window window)))))))

(ert-deftest herdr-layout-side-window-new-tab-click-runs-once ()
  "A Space's + creates exactly one Tab per full click.
This is the reported duplicate-trigger path: binding both press and release
would submit tab-new twice for one physical click."
  (let ((calls nil)
        (herdr-commands-read-string-function
         (lambda (&rest _arguments) "Side Tab")))
    (herdr-layout-side-window-tests--with-buffer buffer
      (herdr-layout-side-window-render-all-spaces
       buffer (herdr-layout-side-window-tests--model))
      (let ((button
             (with-current-buffer buffer
               (let ((position (point-min))
                     found)
                 (while (and (< position (point-max)) (not found))
                   (let* ((hit
                           (herdr-layout-side-window-hit-at-pos position)))
                     (when (eq 'tab-new (plist-get hit :action))
                       (setq found position)))
                   (setq position (1+ position)))
                 found)))
            (window (split-window (selected-window))))
        (unwind-protect
            (progn
              (should button)
              (set-window-buffer window buffer)
              (with-current-buffer buffer
                (should-not
                 (lookup-key
                  alita-herdr-sidebar-mode-map
                  [down-mouse-1]))
                (let ((event
                       (list 'mouse-1
                             (list window button '(0 . 0) 0))))
                  (cl-letf
                      (((symbol-function 'herdr-commands-submit)
                        (lambda (command arguments &rest _arguments)
                          (push (cons command arguments) calls))))
                    (should-not
                     (lookup-key
                      alita-herdr-sidebar-mode-map
                      [down-mouse-1]))
                    (funcall (key-binding [mouse-1]) event)
                    (should (= 1 (length calls)))
                    (should (eq 'herdr-tab-new (caar calls)))
                    (should
                     (equal (list :machine-id "core-test"
                                  :space-id "space-a")
                            (plist-get (cdar calls) :space-key)))
                    (should (equal "Side Tab"
                                   (plist-get (cdar calls) :name)))))))
          (when (window-live-p window)
            (delete-window window)))))))

(ert-deftest herdr-layout-side-window-all-modes-bind-release-only ()
  "The single Side Window mode binds mouse-1, never down-mouse-1."
  (dolist (region '(spaces agents settings))
    (with-temp-buffer
      (herdr-layout-side-window-set-region region)
      (alita-herdr-sidebar-mode)
      (should (eq major-mode 'alita-herdr-sidebar-mode))
      (should (eq region herdr-layout-side-window-region))
      (should-not
       (lookup-key alita-herdr-sidebar-mode-map [down-mouse-1]))
      (should
       (eq (lookup-key alita-herdr-sidebar-mode-map [mouse-1])
           #'herdr-internal-side-window-spaces-mouse-select))
      (should
       (eq (lookup-key alita-herdr-sidebar-mode-map [mouse-3])
           #'herdr-internal-side-window-context-menu))
      (should
       (eq (lookup-key alita-herdr-sidebar-mode-map (kbd "RET"))
           #'herdr-internal-side-window-spaces-ret))
      (should
       (eq (lookup-key alita-herdr-sidebar-mode-map (kbd "TAB"))
           #'herdr-internal-side-window-toggle-fold-at-point)))))

(ert-deftest herdr-layout-side-window-divider-drag-binds-press-only ()
  "The divider keeps its drag binding without a second release handler."
  (should
   (eq (lookup-key herdr-layout-side-window--divider-keymap
                   [mode-line down-mouse-1])
       #'herdr-internal-side-window-divider-drag))
  (should-not
   (lookup-key herdr-layout-side-window--divider-keymap
               [mode-line mouse-1])))

;;;; Settings

(ert-deftest herdr-layout-side-window-settings-toggle-compact-and-guides ()
  "Settings toggle compact rows and tree guides for every zone."
  (unwind-protect
      (progn
        (setq herdr-layout-side-window--compact nil
              herdr-layout-side-window--guides t)
        (herdr-layout-side-window-tests--with-buffer buffer
          (herdr-layout-side-window-render-all-spaces
           buffer (herdr-layout-side-window-tests--model))
          (with-current-buffer buffer
            (should (string-match-p "/tmp/space-a" (buffer-string)))
            (should (string-match-p "│" (buffer-string)))
            (herdr-layout-side-window-toggle-compact)
            ;; The inline path is part of the primary Space row.
            (should (string-match-p "/tmp/space-a" (buffer-string)))
            (herdr-layout-side-window-toggle-guides)
            (should-not (string-match-p "│" (buffer-string))))))
    (setq herdr-layout-side-window--compact nil
          herdr-layout-side-window--guides t)))

(ert-deftest herdr-layout-side-window-settings-footer-is-actionable ()
  "The Settings footer carries the settings action."
  (herdr-layout-side-window-tests--with-buffer buffer
    (herdr-layout-side-window-render-settings buffer)
    (with-current-buffer buffer
      (should (string-match-p "Settings" (buffer-string)))
      (should (equal 'settings
                     (plist-get
                      (herdr-layout-side-window-hit-at-pos
                       (line-beginning-position))
                      :action))))))

(ert-deftest herdr-layout-side-window-header-without-action-skips-icons ()
  "An Agents header with no button never asks Nerd Icons for a nil name."
  (should (equal "" (herdr-layout-side-window-icon nil)))
  (let ((herdr-layout-side-window-icon-function
         (lambda (name)
           (error "Header requested icon %S" name))))
    (with-temp-buffer
      (herdr-layout-side-window--insert-header "Agents" 0 nil nil)
      (should (string-match-p "Agents" (buffer-string))))))

;;;; Icons

(ert-deftest herdr-layout-side-window-icon-adapter-is-optional ()
  "Icon rendering uses the configured function and text fallback."
  (let ((herdr-layout-side-window-icon-function
         (lambda (name) (format "<%s>" name))))
    (should (equal "<terminal>"
                   (herdr-layout-side-window-icon 'terminal))))
  (let ((herdr-layout-side-window-icon-function nil)
        (herdr-layout-side-window-icon-style 'text))
    (should (equal "❯" (herdr-layout-side-window-icon 'terminal))))
  (should (stringp (herdr-layout-side-window-default-icon 'tab))))

;;;; Refresh state

(ert-deftest herdr-layout-side-window-render-preserves-point-and-scroll ()
  "Rendering preserves point, the selected hit and window-start."
  (let* ((model (herdr-layout-side-window-tests--model))
         (central-buffer (get-buffer-create " *herdr-central*"))
         (side-buffer (herdr-layout-side-window-tests--buffer))
         (central (selected-window))
         (side-window nil))
    (unwind-protect
        (progn
          (set-window-buffer central central-buffer)
          (with-current-buffer central-buffer
            (erase-buffer)
            (insert "central\n")
            (goto-char 2))
          (setq side-window (split-window central))
          (set-window-buffer side-window side-buffer)
          (select-window side-window)
          (herdr-layout-side-window-render-all-spaces side-buffer model)
          (let ((line
                 (herdr-layout-side-window-tests--line-position
                  side-buffer "β\\|Beta\\|Alpha")))
            (goto-char line))
          (let ((point-before (point))
                (start-before (window-start side-window))
                (central-point (with-current-buffer central-buffer
                                 (point))))
            (herdr-layout-side-window-render-all-spaces side-buffer model)
            (should (= point-before (point)))
            (should (= start-before (window-start side-window)))
            (should (= central-point
                       (with-current-buffer central-buffer (point))))
            (should (eq side-window (selected-window))))
          ;; Fold state survives a redraw.
          (goto-char
           (herdr-layout-side-window-tests--line-position
            side-buffer "Alpha"))
          (herdr-layout-side-window-toggle-fold-at-point)
          (let ((folded (buffer-string)))
            (herdr-layout-side-window-redraw side-buffer)
            (should (equal folded (buffer-string)))))
      (when (window-live-p side-window)
        (delete-window side-window))
      (when (window-live-p central)
        (select-window central))
      (when (buffer-live-p side-buffer)
        (kill-buffer side-buffer))
      (when (buffer-live-p central-buffer)
        (kill-buffer central-buffer)))))

(ert-deftest herdr-layout-side-window-render-does-not-change-selection ()
  "Rendering a Side Window buffer never selects another window."
  (let* ((model (herdr-layout-side-window-tests--model))
         (central (selected-window))
         (side-buffer (herdr-layout-side-window-tests--buffer)))
    (unwind-protect
        (progn
          (herdr-layout-side-window-render-all-spaces side-buffer model)
          (should (eq central (selected-window)))
          (herdr-layout-side-window-render-agents side-buffer model)
          (should (eq central (selected-window)))
          (herdr-layout-side-window-render-settings side-buffer)
          (should (eq central (selected-window))))
      (when (buffer-live-p side-buffer)
        (kill-buffer side-buffer)))))

;;;; Projection adapter and nested panes

(ert-deftest herdr-layout-side-window-projection-model-readiness ()
  "Projection modelling uses ready documents in document order."
  (let* ((machine "core-one")
         (space (herdr-layout-space-key machine "space-a"))
         (tab (herdr-layout-tab-key machine "space-a" "tab-a"))
         (active (make-hash-table :test #'equal))
         (projection
          (list
           :agents nil
           :documents
           (list
            (list :name "herdr-app"
                  :status 'ready
                  :machine-id machine
                  :shared-model
                  (list :spaces
                        (list (list :id "space-a"
                                    :name "Alpha"
                                    :folder "/tmp/a"
                                    :tabs
                                    (list (list :id "tab-a"
                                                :name "main"
                                                :root
                                                (list :id "root"
                                                      :type 'row
                                                      :children nil)))))))
            (list :name "herdr-app"
                  :status 'loading
                  :machine-id "core-two"
                  :shared-model (list :spaces nil))))))
    (puthash space tab active)
    (let* ((model
            (herdr-layout-side-window-projection-model
             projection space active))
           (spaces (plist-get model :spaces)))
      (should (= 1 (length spaces)))
      (should (equal "Alpha" (plist-get (car spaces) :name)))
      (should (= 1 (plist-get model :space-count))))))

(ert-deftest herdr-layout-side-window-nested-panes-and-stack ()
  "Nested and stacked roots contribute visible Panes in display order."
  (let* ((machine "core-nested")
         (stack (list :id "stack"
                      :type 'stack
                      :active "b"
                      :children
                      (list (list :id "hidden"
                                  :type 'hidden
                                  :children nil)
                            (list :id "a"
                                  :type 'block
                                  :content (list :type 'terminal
                                                 :terminal "/dev/a")
                                  :children nil)
                            (list :id "b"
                                  :type 'block
                                  :content (list :type 'terminal
                                                 :terminal "/dev/b")
                                  :children nil))))
         (row (list :id "row"
                    :type 'row
                    :children
                    (list (list :id "c"
                                :type 'block
                                :content (list :type 'terminal
                                               :terminal "/dev/c")
                                :children nil)
                          stack)))
         (space (list :machine-id machine
                      :space-id "space"
                      :name "Nested"
                      :folder "/tmp/nested"
                      :tabs
                      (list (list :tab-id "tab"
                                  :name "main"
                                  :root row))))
         (model (herdr-layout-side-window-model
                 (list space)
                 (herdr-layout-space-key machine "space")
                 nil nil))
         (tab (car (plist-get
                    (car (plist-get model :spaces)) :tabs))))
    ;; The stack only shows its active child; hidden children never appear.
    (should (equal '("/dev/c" "/dev/b")
                   (mapcar
                    (lambda (pane) (plist-get pane :terminal-address))
                    (plist-get tab :panes))))))

;;;; Single sidebar mode and regions

(defun herdr-layout-side-window-tests--tall-model ()
  "Return the standard model with enough Agents to scroll."
  (herdr-layout-side-window-tests--model
   (cl-loop for index from 1 to 20
            collect
            (herdr-layout-side-window-tests--agent
             "core-test"
             (format "/dev/extra-%d" index)
             (format "Extra %d" index)
             "idle"))))

(ert-deftest herdr-layout-side-window-single-mode-covers-all-regions ()
  "Spaces, Agents and Settings share one mode with distinct regions."
  (let ((model (herdr-layout-side-window-tests--model))
        (spaces (herdr-layout-side-window-tests--buffer))
        (agents (herdr-layout-side-window-tests--buffer))
        (settings (herdr-layout-side-window-tests--buffer)))
    (unwind-protect
        (progn
          (herdr-layout-side-window-render-all-spaces spaces model)
          (herdr-layout-side-window-render-agents agents model)
          (herdr-layout-side-window-render-settings settings)
          (should-not (eq spaces agents))
          (should-not (eq spaces settings))
          (should-not (eq agents settings))
          (dolist (entry (list (cons spaces 'spaces)
                               (cons agents 'agents)
                               (cons settings 'settings)))
            (with-current-buffer (car entry)
              (should (eq major-mode 'alita-herdr-sidebar-mode))
              (should (derived-mode-p 'alita-herdr-sidebar-mode))
              (should (eq (cdr entry)
                          herdr-layout-side-window-region))
              (should (eq (cdr entry)
                          (herdr-layout-side-window-current-region)))
              (should buffer-read-only)))
          (with-current-buffer spaces
            (should mode-line-format)
            (when (fboundp 'hl-line-mode)
              (should hl-line-mode)))
          (with-current-buffer agents
            (should-not mode-line-format)
            (when (fboundp 'hl-line-mode)
              (should hl-line-mode)))
          (with-current-buffer settings
            (should-not mode-line-format)
            (when (fboundp 'hl-line-mode)
              (should-not hl-line-mode))))
      (dolist (buffer (list spaces agents settings))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest herdr-layout-side-window-mode-initialization-reads-region ()
  "Mode initialization identifies the region before configuring the buffer."
  (with-temp-buffer
    (herdr-layout-side-window-set-region 'agents)
    (alita-herdr-sidebar-mode)
    (should (eq 'agents herdr-layout-side-window-region))
    (should (derived-mode-p 'alita-herdr-sidebar-mode))
    (should-not mode-line-format)
    (should (eq (key-binding (kbd "RET"))
                #'herdr-internal-side-window-spaces-ret))
    (should (eq (key-binding [mouse-1])
                #'herdr-internal-side-window-spaces-mouse-select)))
  (with-temp-buffer
    (herdr-layout-side-window-set-region 'settings)
    (alita-herdr-sidebar-mode)
    (should (eq 'settings herdr-layout-side-window-region))
    (when (fboundp 'hl-line-mode)
      (should-not hl-line-mode)))
  ;; The legacy single-region view is the same mode with the spaces region.
  (let ((buffer (generate-new-buffer " *herdr-legacy-side-window*"))
        (model
         (list :space-key
               (herdr-layout-space-key "core-test" "space-a")
               :space-name "Alpha"
               :active-tab-key nil
               :tabs (list (list :tab-key "tab"
                                 :name "main"
                                 :active t))
               :agents nil)))
    (unwind-protect
        (progn
          (herdr-layout-side-window-render buffer model)
          (with-current-buffer buffer
            (should (eq major-mode 'alita-herdr-sidebar-mode))
            (should (derived-mode-p 'alita-herdr-sidebar-mode))
            (should (eq 'spaces herdr-layout-side-window-region))
            (should buffer-read-only)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun herdr-layout-side-window-tests--named-region-buffer (name region)
  "Return NAME buffer set up as a rendered sidebar REGION."
  (when (get-buffer name)
    (kill-buffer (get-buffer name)))
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (setq-local herdr-layout-buffer-role 'side-window)
      (herdr-layout-side-window-set-region region))
    buffer))

(ert-deftest herdr-layout-side-window-regions-keep-independent-state ()
  "Independent buffers keep scroll, refresh, focus and key/mouse actions."
  (let* ((frame (selected-frame))
         (configuration (current-window-configuration))
         (original-width (frame-width frame))
         (original-height (frame-height frame))
         (model (herdr-layout-side-window-tests--tall-model))
         (spaces (herdr-layout-side-window-tests--named-region-buffer
                  herdr-layout-side-window-buffer-name 'spaces))
         (agents (herdr-layout-side-window-tests--named-region-buffer
                  herdr-layout-side-window-agents-buffer-name 'agents))
         (settings (herdr-layout-side-window-tests--named-region-buffer
                    herdr-layout-side-window-settings-buffer-name 'settings))
         (dispatched nil))
    (unwind-protect
        (progn
          (set-frame-size frame 120 18)
          (delete-other-windows)
          (herdr-layout-side-window-render-all-spaces spaces model)
          (herdr-layout-side-window-render-agents agents model)
          (herdr-layout-side-window-render-settings settings)
          (let* ((spaces-window (selected-window))
                 (agents-window
                  (split-window spaces-window nil 'below))
                 (settings-window
                  (split-window agents-window 1 'below)))
            (set-window-buffer spaces-window spaces)
            (set-window-buffer agents-window agents)
            (set-window-buffer settings-window settings)
            (set-window-dedicated-p spaces-window nil)
            (set-window-dedicated-p agents-window nil)
            (set-window-dedicated-p settings-window nil)
            (with-current-buffer spaces
              (goto-char
               (herdr-layout-side-window-tests--line-position
                spaces "Beta")))
            (with-current-buffer agents
              (goto-char
               (herdr-layout-side-window-tests--line-position
                agents "Extra 15")))
            (set-window-start
             spaces-window
             (with-current-buffer spaces (line-beginning-position)))
            (set-window-start
             agents-window
             (with-current-buffer agents (line-beginning-position)))
            (let ((spaces-point (with-current-buffer spaces (point)))
                  (agents-point (with-current-buffer agents (point)))
                  (settings-point (with-current-buffer settings (point)))
                  (spaces-start (window-start spaces-window))
                  (agents-start (window-start agents-window)))
              (should (> spaces-start 1))
              (should (> agents-start 1))
              (herdr-layout-side-window-toggle-compact)
              (herdr-layout-side-window-toggle-compact)
              (should (= spaces-point
                         (with-current-buffer spaces (point))))
              (should (= agents-point
                         (with-current-buffer agents (point))))
              (should (= settings-point
                         (with-current-buffer settings (point))))
              (should (= spaces-start
                         (window-start spaces-window)))
              (should (= agents-start
                         (window-start agents-window))))
            (herdr-layout-side-window-focus-agents)
            (should (eq agents-window (selected-window)))
            (herdr-layout-side-window-focus-spaces)
            (should (eq spaces-window (selected-window)))
            (dolist (buffer (list spaces agents))
              (with-current-buffer buffer
                (setq-local
                 herdr-layout-side-window-dispatch-function
                 (let ((name (buffer-name buffer)))
                   (lambda (hit)
                     (push (list name hit) dispatched))))))
            ;; Keyboard RET in Spaces selects the Space.
            (with-current-buffer spaces
              (goto-char
               (herdr-layout-side-window-tests--line-position
                spaces "Alpha"))
              (call-interactively (key-binding (kbd "RET"))))
            (should (eq 'space-select
                        (plist-get (nth 1 (car dispatched)) :action)))
            ;; Keyboard RET in Agents focuses the Agent.
            (setq dispatched nil)
            (with-current-buffer agents
              (goto-char
               (herdr-layout-side-window-tests--line-position
                agents "Build"))
              (call-interactively (key-binding (kbd "RET"))))
            (should (eq 'agent-focus
                        (plist-get (nth 1 (car dispatched)) :action)))
            ;; Mouse-1 in Agents focuses the Agent under the event.
            (setq dispatched nil)
            (with-current-buffer agents
              (let ((position
                     (herdr-layout-side-window-tests--line-position
                      agents "Build")))
                (funcall (key-binding [mouse-1])
                         (list 'mouse-1
                               (list agents-window position '(0 . 0) 0)))))
            (should (eq 'agent-focus
                        (plist-get (nth 1 (car dispatched)) :action)))
            ;; Settings RET and mouse-1 both open the settings chooser.
            (let ((opened 0))
              (cl-letf (((symbol-function
                          'herdr-layout-side-window-open-settings)
                         (lambda ()
                           (setq opened (1+ opened)))))
                (with-current-buffer settings
                  (call-interactively (key-binding (kbd "RET")))
                  (funcall (key-binding [mouse-1])
                           (list 'mouse-1
                                 (list settings-window (point-min)
                                       '(0 . 0) 0))))
                (should (= 2 opened))))))
      (ignore-errors (set-window-configuration configuration))
      (when (frame-live-p frame)
        (ignore-errors
          (set-frame-size frame original-width original-height)))
      (dolist (buffer (list spaces agents settings))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest herdr-layout-side-window-divider-drag-resizes-zones ()
  "Dragging the Spaces mode line resizes the top zone and stores its height."
  (let* ((frame (selected-frame))
         (configuration (current-window-configuration))
         (spaces (herdr-layout-side-window-tests--named-region-buffer
                  herdr-layout-side-window-buffer-name 'spaces))
         (agents (herdr-layout-side-window-tests--named-region-buffer
                  herdr-layout-side-window-agents-buffer-name 'agents))
         (model (herdr-layout-side-window-tests--model)))
    (unwind-protect
        (progn
          (set-frame-size frame 120 30)
          (delete-other-windows)
          (herdr-layout-side-window-render-all-spaces spaces model)
          (herdr-layout-side-window-render-agents agents model)
          (let* ((top (selected-window))
                 (below (split-window top nil 'below)))
            (set-window-buffer top spaces)
            (set-window-buffer below agents)
            (with-current-buffer spaces
              (setq-local
               herdr-layout-side-window--preferred-top-height nil))
            (let ((height-before (window-total-height top))
                  (below-before (window-total-height below)))
              (herdr-layout-side-window--divider-resize top below 2)
              (should (= 2
                         (- (window-total-height top)
                            height-before)))
              (should (= (- below-before 2)
                         (window-total-height below)))
              (with-current-buffer spaces
                (should (= (window-total-height top)
                           herdr-layout-side-window--preferred-top-height))))))
      (ignore-errors (set-window-configuration configuration))
      (dolist (buffer (list spaces agents))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest herdr-layout-side-window-layout-zones-share-mode ()
  "Layout creates three distinct zone buffers in the single sidebar mode."
  (let* ((frame (selected-frame))
         (configuration (current-window-configuration))
         (original-width (frame-width frame))
         (original-height (frame-height frame))
         (layout (herdr-layout-create 'sidebar-regions))
         (model (herdr-layout-side-window-tests--model)))
    (unwind-protect
        (progn
          (set-frame-size frame 140 30)
          (delete-other-windows)
          (herdr-layout-activate-frame layout frame)
          (herdr-layout--side-window-refresh-multi
           layout frame nil model)
          (let* ((view (herdr-layout-frame-view layout frame))
                 (record
                  (herdr-layout-frame-view-side-window view))
                 (spaces (plist-get record :buffer))
                 (agents (plist-get record :agents-buffer))
                 (settings (plist-get record :settings-buffer))
                 (windows (plist-get record :windows)))
            (should (= 3 (length windows)))
            (should (= 3 (length (delete-dups
                                  (list spaces agents settings)))))
            (dolist (entry (list (cons spaces 'spaces)
                                 (cons agents 'agents)
                                 (cons settings 'settings)))
              (with-current-buffer (car entry)
                (should (eq major-mode 'alita-herdr-sidebar-mode))
                (should (eq (cdr entry)
                            herdr-layout-side-window-region))
                (should (eq 'side-window
                            herdr-layout-buffer-role))))
            (should (= 1
                       (window-total-height
                        (plist-get record :settings-window))))
            (should-not (window-live-p nil))))
      (ignore-errors (herdr-layout-side-window-clear layout))
      (ignore-errors (herdr-layout-deactivate-frame frame))
      (ignore-errors (set-window-configuration configuration))
      (when (frame-live-p frame)
        (ignore-errors
          (set-frame-size frame original-width original-height)))
      (dolist (name (list herdr-layout-side-window-buffer-name
                          herdr-layout-side-window-agents-buffer-name
                          herdr-layout-side-window-settings-buffer-name))
        (when (get-buffer name)
          (kill-buffer (get-buffer name)))))))

;;;; Source boundaries

(ert-deftest herdr-layout-side-window-source-has-no-window-mutation ()
  "The model and renderer never select, split or delete a window."
  (dolist (feature
           '(herdr-layout-side-window-model
             herdr-layout-side-window-render))
    (let* ((library (locate-library (symbol-name feature)))
           (source
            (and library
                 (with-temp-buffer
                   (insert-file-contents library)
                   (buffer-string)))))
      (should source)
      (dolist (forbidden
               '("select-window"
                 "split-window"
                 "delete-window"
                 "window-configuration"))
        (should-not (string-match-p (regexp-quote forbidden) source))))))

(provide 'herdr-layout-side-window-tests)
;;; herdr-layout-side-window-tests.el ends here
