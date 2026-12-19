;;; herdr-layout-side-window-model.el --- Side Window data model -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Pure, read-only model construction for the Herdr Side Window.
;;
;; The model is built from Layout's normalized Space entries, a frame-view's
;; active Space/Tab keys, the focused Pane key and the Session projection's
;; ordered Agent list.  It owns no Layout, Runtime or Session state, creates
;; no Emacs window and never mutates the selected window.
;;
;; Public entity hits carry a stable key and an action:
;;
;;   Space: (:kind space :key SPACE-KEY :action space-select)
;;   Tab:   (:kind tab   :key TAB-KEY   :action tab-select)
;;   Pane:  (:kind pane  :key PANE-KEY  :action pane-select)
;;   Agent: (:kind agent :key TERMINAL-KEY :action agent-focus)
;;
;; Fold and button hits are pure UI actions.  They never become a Layout
;; mutation by themselves.
;;
;; This file is loaded by the module entry `herdr-layout-side-window'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'herdr-layout-frame-view)

(defgroup herdr nil
  "Herdr Emacs frontend."
  :group 'applications)

(defconst herdr-layout-side-window-hit-property
  'herdr-layout-side-window-hit
  "Text property carrying a Side Window entity hit plist.")

(defconst herdr-layout-side-window-row-property
  'herdr-layout-side-window-row
  "Text property marking one keyboard-navigable Side Window row.")

(defconst herdr-layout-side-window-hit-kinds
  '(space tab pane agent action)
  "Entity kinds that may carry a Side Window hit plist.")

(defconst herdr-layout-side-window-actions
  '(space-select tab-select pane-select agent-focus
    space-toggle tab-toggle
    space-new tab-new
    settings
    compact-toggle guides-toggle)
  "Actions a Side Window hit may request.")

(defconst herdr-layout-side-window-status-groups
  '(("working" . "Working")
    ("waiting" . "Waiting")
    ("done" . "Done")
    ("idle" . "Idle"))
  "Known Agent status groups and their display labels.
Core words `blocked', `error' and `waiting' share the Waiting group.")

(defvar-local herdr-layout-side-window--model nil
  "The all-Space model currently rendered in this buffer.")

(defvar-local herdr-layout-side-window-dispatch-function nil
  "Buffer-local function receiving a validated Side Window entity hit.
Integration sets this in each Side Window buffer.  The function submits
the hit through its Runtime binding and must not be called by this module's
model or renderer.")

(defvar-local herdr-layout-side-window-refresh-function nil
  "Buffer-local function that refreshes this Side Window from Layout.")

(defcustom herdr-layout-side-window-width 32
  "Default total width of the right Herdr Side Window."
  :type 'integer
  :group 'herdr)

(defcustom herdr-layout-side-window-split-ratio 0.52
  "Default height share of the Spaces zone in the Side Window."
  :type 'number
  :group 'herdr)

(defconst herdr-layout-side-window-buffer-name " *Herdr Side Window*"
  "Name of the Side Window's Spaces zone buffer.")

(defconst herdr-layout-side-window-agents-buffer-name " *Herdr Side Agents*"
  "Name of the Side Window's Agents zone buffer.")

(defconst herdr-layout-side-window-settings-buffer-name " *Herdr Side Settings*"
  "Name of the Side Window's settings footer buffer.")

(defconst herdr-layout-side-window-regions '(spaces agents settings)
  "Regions covered by `alita-herdr-sidebar-mode'.
Every Side Window buffer carries one of these symbols in its
buffer-local `herdr-layout-side-window-region' property.")

(defvar-local herdr-layout-side-window-region nil
  "Buffer-local region of this Herdr Side Window buffer.
The value is one of `herdr-layout-side-window-regions'.  The property is
permanent-local so the single major mode can identify the region while
it initializes the buffer.")

(put 'herdr-layout-side-window-region 'permanent-local t)

(defun herdr-layout-side-window-set-region (region &optional buffer)
  "Set REGION as BUFFER's Side Window region and return REGION.
BUFFER defaults to the current buffer."
  (unless (memq region herdr-layout-side-window-regions)
    (signal 'herdr-layout-error
            (list "Unknown Herdr Side Window region" region)))
  (with-current-buffer (or buffer (current-buffer))
    (setq-local herdr-layout-side-window-region region))
  region)

(defun herdr-layout-side-window-current-region (&optional buffer)
  "Return BUFFER's Herdr Side Window region.
BUFFER defaults to the current buffer.  A missing property is inferred
from the dedicated zone buffer name and otherwise defaults to `spaces'."
  (let* ((buffer (or buffer (current-buffer)))
         (region
          (and (buffer-live-p buffer)
               (buffer-local-value
                'herdr-layout-side-window-region buffer))))
    (cond
     ((memq region herdr-layout-side-window-regions) region)
     ((and (buffer-live-p buffer)
           (equal (buffer-name buffer)
                  herdr-layout-side-window-agents-buffer-name))
      'agents)
     ((and (buffer-live-p buffer)
           (equal (buffer-name buffer)
                  herdr-layout-side-window-settings-buffer-name))
      'settings)
     (t 'spaces))))

(defconst herdr-layout-side-window-agents-slot 1
  "Right side-window slot used by the Agents zone.")

(defconst herdr-layout-side-window-settings-slot 2
  "Right side-window slot used by the settings footer.")

;;; Small pure helpers

(defun herdr-layout-side-window--nonempty-string-p (value)
  "Return non-nil when VALUE is a non-empty string."
  (and (stringp value) (not (string-empty-p value))))

(defun herdr-layout-side-window--display-string (value fallback)
  "Return VALUE as one safe display line, or FALLBACK.
Embedded newlines, carriage returns and tabs are collapsed to spaces."
  (let ((display
         (and (stringp value)
              (string-trim
               (replace-regexp-in-string "[\r\n\t]+" " " value)))))
    (if (and display (not (string-empty-p display)))
        display
      fallback)))

(defun herdr-layout-side-window--terminal-key-p (key)
  "Return non-nil when KEY has the Session stable Terminal key shape."
  (and (listp key)
       (herdr-layout-side-window--nonempty-string-p
        (plist-get key :core-id))
       (herdr-layout-side-window--nonempty-string-p
        (plist-get key :address))))

(defun herdr-layout-side-window--terminal-key-address (key)
  "Return KEY's Terminal address, or nil."
  (and (herdr-layout-side-window--terminal-key-p key)
       (plist-get key :address)))

(defun herdr-layout-side-window--symbol (value)
  "Return VALUE as a non-keyword symbol, or nil."
  (cond
   ((and (symbolp value) value (not (keywordp value))) value)
   ((keywordp value)
    (intern (substring (symbol-name value) 1)))
   ((and (stringp value) (not (string-empty-p value)))
    (intern value))
   (t nil)))

(defun herdr-layout-side-window--status-group (status)
  "Return STATUS's display group plist.
STATUS may be a string or symbol.  The result carries :key, :label and
:known.  Core `blocked', `error' and legacy `waiting' words share the
Waiting group; `done' is distinct from `idle'."
  (let* ((raw (cond
               ((stringp status) status)
               ((symbolp status) (symbol-name status))
               ((and (plist-get status :status-word)
                     (stringp (plist-get status :status-word)))
                (plist-get status :status-word))
               (t nil)))
         (word (downcase
                (or (herdr-layout-side-window--display-string raw nil)
                    ""))))
    (cond
     ((member word '("blocked" "error" "waiting"))
      (list :key 'waiting :label "Waiting" :known t))
     ((equal word "working")
      (list :key 'working :label "Working" :known t))
     ((equal word "done")
      (list :key 'done :label "Done" :known t))
     ((equal word "idle")
      (list :key 'idle :label "Idle" :known t))
     ((string-empty-p word)
      (list :key 'other :label "Other" :known nil))
     (t
      (list :key (intern (replace-regexp-in-string
                          "[^[:alnum:]-]+" "-" word))
            :label (capitalize word)
            :known nil)))))

(defcustom herdr-layout-side-window-relative-time-limit (* 365 24 60 60)
  "Maximum age in seconds rendered as a relative Agent time."
  :type 'integer
  :group 'herdr)

(defun herdr-layout-side-window-format-age (milliseconds &optional now)
  "Return a compact age for MILLISECONDS, or nil when unavailable.
MILLISECONDS may be an epoch value in milliseconds or seconds.  Tiny
development fixtures are ignored instead of rendering a fake 1970 date."
  (let* ((now (or now (float-time)))
         (milliseconds (and (numberp milliseconds) milliseconds))
         (seconds
          (cond
           ((null milliseconds) nil)
           ((> milliseconds 100000000000)
            (/ milliseconds 1000.0))
           ((> milliseconds 100000000)
            (float milliseconds))
           (t nil))))
    (when seconds
      (let ((age (- now seconds)))
        (when (and (>= age 0)
                   (< age herdr-layout-side-window-relative-time-limit))
          (cond
           ((< age 60) "<1m")
           ((< age 3600) (format "%dm" (floor (/ age 60))))
           ((< age 86400) (format "%dh" (floor (/ age 3600))))
           (t (format "%dd" (floor (/ age 86400))))))))))

;;; Model construction

(defun herdr-layout-side-window--active-tab-key
    (active-tab-keys space-key)
  "Return SPACE-KEY's active Tab key from ACTIVE-TAB-KEYS.
ACTIVE-TAB-KEYS is either an `equal' hash table or an alist whose entries
are `(SPACE-KEY . TAB-KEY)'."
  (cond
   ((hash-table-p active-tab-keys)
    (gethash space-key active-tab-keys))
   ((listp active-tab-keys)
    (cdr (assoc space-key active-tab-keys)))
   (t nil)))

(defun herdr-layout-side-window--tab-key-belongs-p (tab-key space-key)
  "Return non-nil when TAB-KEY is a valid key inside SPACE-KEY."
  (and (herdr-layout-tab-key-p tab-key)
       (equal (plist-get tab-key :machine-id)
              (plist-get space-key :machine-id))
       (equal (plist-get tab-key :space-id)
              (plist-get space-key :space-id))))

(defun herdr-layout-side-window--pane-descriptor (node)
  "Return a pane descriptor for normalized NODE."
  (list :pane-id (plist-get node :id)
        :title (or (plist-get node :title)
                   (plist-get node :name))
        :content (plist-get node :content)
        :type (or (plist-get (plist-get node :content) :type)
                  (plist-get node :type))))

(defun herdr-layout-side-window--collect-panes (node)
  "Return visible pane descriptors below normalized NODE in order.
Hidden and floating subtrees are not displayed.  A stack shows its active
child, falling back to its first visible child."
  (when (listp node)
    (let ((type (plist-get node :type))
          (children (plist-get node :children)))
      (cond
       ((memq type '(hidden floating)) nil)
       ((eq type 'stack)
        (let* ((visible
                (cl-remove-if
                 (lambda (child)
                   (memq (plist-get child :type)
                         '(hidden floating)))
                 children))
               (active-value (plist-get node :active))
               (active
                (cond
                 ((stringp active-value)
                  (cl-find-if
                   (lambda (child)
                     (equal active-value (plist-get child :id)))
                   visible))
                 ((integerp active-value)
                  (nth active-value visible))
                 (t
                  (cl-find-if (lambda (child)
                                (plist-get child :active))
                              visible)))))
          (herdr-layout-side-window--collect-panes
           (or active (car visible)))))
       (children
        (mapcan #'herdr-layout-side-window--collect-panes children))
       ((plist-get node :id)
        (list (herdr-layout-side-window--pane-descriptor node)))
       (t nil)))))

(defun herdr-layout-side-window--build-pane
    (machine-id space-id tab-id pane active-pane-key)
  "Return the normalized Pane model for PANE under MACHINE-ID and IDs.
ACTIVE-PANE-KEY marks the focused Pane."
  (let* ((pane-id (or (plist-get pane :pane-id)
                      (plist-get pane :id)))
         (content (let ((value (plist-get pane :content)))
                    (and (listp value) value)))
         (type (or (plist-get content :type)
                   (plist-get pane :content-type)
                   (plist-get pane :type)))
         (explicit-address
          (let ((value (or (plist-get pane :terminal-address)
                           (plist-get content :terminal)
                           (plist-get pane :terminal))))
            (and (herdr-layout-side-window--nonempty-string-p value)
                 value)))
         (terminal-key
          (or (plist-get pane :terminal-key)
              (plist-get content :terminal-key)
              (and (herdr-layout-side-window--terminal-key-p
                    (plist-get content :terminal))
                   (plist-get content :terminal))))
         (terminal-key
          (and (herdr-layout-side-window--terminal-key-p terminal-key)
               (copy-tree terminal-key t)))
         (terminal-address
          (or explicit-address
              (herdr-layout-side-window--terminal-key-address
               terminal-key)))
         (title
          (let ((value
                 (herdr-layout-side-window--display-string
                  (or (plist-get pane :title)
                      (plist-get pane :display-title)
                      (plist-get pane :name))
                  nil)))
            ;; The Session projection falls back to the Pane id when no
            ;; display name exists.  Never show that internal id.
            (and value
                 (not (equal value pane-id))
                 value)))
         (declared-key (plist-get pane :pane-key))
         (pane-key
          (if (herdr-layout-pane-key-p declared-key)
              (copy-tree declared-key t)
            (herdr-layout-pane-key
             machine-id space-id tab-id pane-id))))
    (when (herdr-layout-side-window--nonempty-string-p pane-id)
      (list :kind 'pane
              :pane-id pane-id
              :pane-key pane-key
              :space-key (herdr-layout-space-key machine-id space-id)
              :tab-key (herdr-layout-tab-key machine-id space-id tab-id)
              :type type
              :title title
              :terminal-key terminal-key
              :terminal-address terminal-address
              :focused (and active-pane-key
                            (equal active-pane-key pane-key))
              :label
              (or title
                  (and (eq type 'terminal) "Shell")
                  (and (eq type 'agent) "Agent")
                  (and (eq type 'mod) "Mod")
                  "Terminal")))))

(defun herdr-layout-side-window--build-tab
    (machine-id space-id tab active-tab-key active-pane-key
     &optional display-index)
  "Return the normalized Tab model for TAB under MACHINE-ID and IDs.
DISPLAY-INDEX is used as the automatic name when the Tab has no name."
  (let ((tab-id (plist-get tab :tab-id)))
    (when (herdr-layout-side-window--nonempty-string-p tab-id)
      (let* ((tab-key
              (herdr-layout-tab-key machine-id space-id tab-id))
             (descriptors
              (cond
               ((consp (plist-get tab :panes))
                (append (plist-get tab :panes) nil))
               ((plist-get tab :root)
                (herdr-layout-side-window--collect-panes
                 (plist-get tab :root)))
               (t nil)))
             (panes
              (delq nil
                    (mapcar
                     (lambda (pane)
                       (herdr-layout-side-window--build-pane
                        machine-id space-id tab-id pane
                        active-pane-key))
                     descriptors))))
        (list :kind 'tab
              :key tab-key
              :tab-key tab-key
              :space-key
              (herdr-layout-space-key machine-id space-id)
              :name
              (herdr-layout-side-window--display-string
               (plist-get tab :name)
               (if (integerp display-index)
                   (number-to-string display-index)
                 "Unnamed Tab"))
              :current
              (and active-tab-key (equal active-tab-key tab-key))
              :panes panes
              :agents nil)))))

(defun herdr-layout-side-window--build-space
    (entry active-space-key active-tab-keys active-pane-key)
  "Return the normalized Space model for ENTRY, or nil when malformed."
  (let* ((declared-space-key (plist-get entry :space-key))
         (machine-id (or (plist-get entry :machine-id)
                         (plist-get declared-space-key :machine-id)))
         (space-id (or (plist-get entry :space-id)
                       (plist-get declared-space-key :space-id))))
    (when (and (herdr-layout-side-window--nonempty-string-p machine-id)
               (herdr-layout-side-window--nonempty-string-p space-id))
      (let* ((space-key (herdr-layout-space-key machine-id space-id))
             (active-tab-key
              (herdr-layout-side-window--active-tab-key
               active-tab-keys space-key))
             (active-tab-key
              (and (herdr-layout-side-window--tab-key-belongs-p
                    active-tab-key space-key)
                   (copy-tree active-tab-key t)))
             (tabs
              (delq nil
                    (cl-loop
                     for tab in (append (plist-get entry :tabs) nil)
                     for index from 1
                     collect
                     (herdr-layout-side-window--build-tab
                      machine-id space-id tab
                      active-tab-key active-pane-key index)))))
        (list :kind 'space
              :key space-key
              :space-key space-key
              :name
              (herdr-layout-side-window--display-string
               (plist-get entry :name)
               "Unnamed Space")
              :folder
              (herdr-layout-side-window--display-string
               (plist-get entry :folder)
               nil)
              :current
              (and active-space-key
                   (equal active-space-key space-key))
              :expanded
              (and active-space-key
                   (equal active-space-key space-key))
              :tab-count (length tabs)
              :agent-count 0
              :agents nil
              :tabs tabs)))))

(defun herdr-layout-side-window--agent-terminal-key (agent)
  "Return AGENT's stable Terminal key, or nil."
  (let ((declared (plist-get agent :terminal-key))
        (fallback (plist-get agent :key)))
    (cond
     ((herdr-layout-side-window--terminal-key-p declared)
      (copy-tree declared t))
     ((herdr-layout-side-window--terminal-key-p fallback)
      (copy-tree fallback t))
     (t nil))))

(defun herdr-layout-side-window--agent-address (agent terminal-key)
  "Return AGENT's Terminal address, falling back to TERMINAL-KEY."
  (let ((address (plist-get agent :terminal-address)))
    (if (herdr-layout-side-window--nonempty-string-p address)
        address
      (herdr-layout-side-window--terminal-key-address terminal-key))))

(defun herdr-layout-side-window--pane-address (pane)
  "Return PANE's Terminal address, or nil."
  (or (plist-get pane :terminal-address)
      (herdr-layout-side-window--terminal-key-address
       (plist-get pane :terminal-key))))

(defun herdr-layout-side-window--pane-matches-agent-p
    (pane terminal-key address)
  "Return non-nil when PANE references TERMINAL-KEY or ADDRESS."
  (and (herdr-layout-pane-key-p (plist-get pane :pane-key))
       (if (herdr-layout-side-window--terminal-key-p
            (plist-get pane :terminal-key))
           (equal terminal-key
                  (plist-get pane :terminal-key))
         (and (herdr-layout-side-window--nonempty-string-p address)
              (equal address
                     (herdr-layout-side-window--pane-address pane))))))

(defun herdr-layout-side-window--find-agent-pane
    (spaces terminal-key address)
  "Return the first Pane in SPACES referencing TERMINAL-KEY or ADDRESS.
The result is a plist with :space, :tab and :pane."
  (cl-block find
    (dolist (space spaces)
      (dolist (tab (plist-get space :tabs))
        (dolist (pane (plist-get tab :panes))
          (when (herdr-layout-side-window--pane-matches-agent-p
                 pane terminal-key address)
            (cl-return-from
                find
              (list :space space :tab tab :pane pane))))))
    nil))

(defun herdr-layout-side-window--agent-model
    (agent space tab pane)
  "Return the normalized Agent model for AGENT.
SPACE, TAB and PANE may be nil when the Agent's Terminal has no visible
Pane; its own path fields are used as a fallback."
  (let* ((terminal-key
          (herdr-layout-side-window--agent-terminal-key agent))
         (status-word
          (herdr-layout-side-window--display-string
           (plist-get agent :status-word)
           nil))
         (status
          (or status-word
              (let ((value (plist-get agent :status)))
                (and (or (stringp value) (symbolp value))
                     (herdr-layout-side-window--display-string
                      (format "%s" value)
                      nil)))
              "unknown"))
         (group (herdr-layout-side-window--status-group status)))
    (list :kind 'agent
          :key terminal-key
          :terminal-key terminal-key
          :terminal-address
          (herdr-layout-side-window--agent-address
           agent terminal-key)
          :space-key
          (copy-tree
           (or (plist-get space :space-key)
               (plist-get agent :space-key))
           t)
          :tab-key
          (copy-tree
           (or (plist-get tab :tab-key)
               (plist-get agent :tab-key))
           t)
          :pane-key
          (copy-tree
           (or (plist-get pane :pane-key)
               (plist-get agent :pane-key))
           t)
          :space-name (or (plist-get space :name)
                          (plist-get agent :space-name))
          :tab-name (or (plist-get tab :name)
                        (plist-get agent :tab-name))
          :title
          (herdr-layout-side-window--display-string
           (plist-get agent :title)
           "Untitled Agent")
          :status status
          :status-ms (plist-get agent :status-ms)
          :turn (plist-get agent :turn)
          :status-group (plist-get group :key)
          :status-label (plist-get group :label)
          :focused (plist-get pane :focused))))

(defun herdr-layout-side-window--agent-path (agent)
  "Return AGENT's projected path plist, or nil."
  (let ((path (plist-get agent :path)))
    (if (listp path)
        path
      (when (or (plist-get agent :space-key)
                (plist-get agent :tab-key)
                (plist-get agent :pane-key))
        (list :space-key (plist-get agent :space-key)
              :tab-key (plist-get agent :tab-key)
              :pane-key (plist-get agent :pane-key))))))

(defun herdr-layout-side-window--find-space-in (spaces key)
  "Return SPACES entry with stable KEY, or nil."
  (and key
       (cl-find-if
        (lambda (space)
          (equal key (plist-get space :space-key)))
        spaces)))

(defun herdr-layout-side-window--find-tab-in (space key)
  "Return SPACE's Tab with stable KEY, or nil."
  (and space key
       (cl-find-if
        (lambda (tab)
          (equal key (plist-get tab :tab-key)))
        (plist-get space :tabs))))

(defun herdr-layout-side-window--attach-agents (spaces agents)
  "Attach AGENTS to SPACES, preserving every live Agent.
Agents are kept in projection order and de-duplicated by stable Terminal
key.  A matching visible Pane supplies its exact location; an Agent without
a visible Pane is still current and uses its projected path fields, or no
location when the projection has none."
  (let ((seen (make-hash-table :test #'equal))
        (flat nil)
        (tab-agents (make-hash-table :test #'equal))
        (space-agents (make-hash-table :test #'equal)))
    (dolist (agent (append agents nil))
      (let* ((terminal-key
              (herdr-layout-side-window--agent-terminal-key agent))
             (address
              (and terminal-key
                   (herdr-layout-side-window--agent-address
                    agent terminal-key)))
             (match
              (and terminal-key
                   (herdr-layout-side-window--find-agent-pane
                    spaces terminal-key address)))
             (path
              (or (herdr-layout-side-window--agent-path agent)
                  (and match
                       (list :space-key
                             (plist-get (plist-get match :space)
                                        :space-key)
                             :tab-key
                             (plist-get (plist-get match :tab)
                                        :tab-key)
                             :pane-key
                             (plist-get (plist-get match :pane)
                                        :pane-key)))))
             (space
              (or (plist-get match :space)
                  (herdr-layout-side-window--find-space-in
                   spaces (plist-get path :space-key))))
             (tab
              (or (plist-get match :tab)
                  (herdr-layout-side-window--find-tab-in
                   space (plist-get path :tab-key))))
             (pane (plist-get match :pane)))
        (when (and terminal-key
                   (not (gethash terminal-key seen)))
          (puthash terminal-key t seen)
          (let ((model
                 (herdr-layout-side-window--agent-model
                  agent space tab pane)))
            (push model flat)
            (when tab
              (push model
                    (gethash (plist-get tab :tab-key) tab-agents)))
            (when space
              (push model
                    (gethash (plist-get space :space-key)
                             space-agents)))))))
    (list (nreverse flat) tab-agents space-agents)))

(defun herdr-layout-side-window--finalize-spaces
    (spaces tab-agents space-agents)
  "Return SPACES with per-Tab/per-Space agent lists and counts."
  (mapcar
   (lambda (space)
     (let* ((space-key (plist-get space :space-key))
            (agents (reverse
                     (gethash space-key space-agents)))
            (tabs
             (mapcar
              (lambda (tab)
                (plist-put tab :agents
                           (reverse
                            (gethash (plist-get tab :tab-key)
                                     tab-agents))))
              (plist-get space :tabs))))
       (plist-put space :tabs tabs)
       (plist-put space :agents agents)
       (plist-put space :agent-count (length agents))
       space))
   spaces))

(defun herdr-layout-side-window-model
    (spaces active-space-key active-tab-keys agents &optional active-pane-key)
  "Return the pure all-Space Side Window model.

SPACES is Layout's normalized Space entry list in document order.  Each
entry carries :machine-id, :space-id, :name, :folder and ordered :tabs;
each Tab carries :tab-id, :name and either flat :panes or a nested :root.
Each Pane carries :pane-id plus :content (or :type/:terminal-address/
:terminal-key).

ACTIVE-SPACE-KEY is the frame-view's current stable Space key or nil.
ACTIVE-TAB-KEYS is an `equal' hash table or `(SPACE-KEY . TAB-KEY)' alist.
AGENTS is the Session projection's ordered Agent list.
ACTIVE-PANE-KEY optionally marks the focused Pane and its Agent.

Only valid, machine-scoped keys survive.  Agents are attached to the first
visible Pane that references their stable Terminal key (or Terminal
address), preserving projection order and never duplicating or inventing an
Agent.  The function reads no buffer/window state and has no side effects."
  (when (and active-space-key
             (not (herdr-layout-space-key-p active-space-key)))
    (signal 'herdr-layout-error
            (list "Invalid active Space key" active-space-key)))
  (when (and active-pane-key
             (not (herdr-layout-pane-key-p active-pane-key)))
    (setq active-pane-key nil))
  (let* ((active-pane-key (copy-tree active-pane-key t))
         (space-models
          (delq nil
                (mapcar
                 (lambda (entry)
                   (herdr-layout-side-window--build-space
                    entry active-space-key active-tab-keys
                    active-pane-key))
                 (append spaces nil))))
         (attached
          (herdr-layout-side-window--attach-agents
           space-models agents))
         (flat-agents (nth 0 attached))
         (tab-agents (nth 1 attached))
         (space-agents (nth 2 attached))
         (final-spaces
          (herdr-layout-side-window--finalize-spaces
           space-models tab-agents space-agents))
         (active-pane-key
          (and active-pane-key
               (herdr-layout-side-window--find-pane
                (list :spaces final-spaces) active-pane-key)
               active-pane-key)))
    (list :spaces final-spaces
          :agents flat-agents
          :active-space-key (copy-tree active-space-key t)
          :active-pane-key active-pane-key
          :space-count (length final-spaces)
          :agent-count (length flat-agents))))

(defun herdr-layout-side-window-agent-groups (agents)
  "Return AGENTS grouped by status in stable display order.
The result is a list of (:key KEY :label LABEL :known BOOL :agents LIST).
Known groups come first in Working/Waiting/Done/Idle order; unknown
status groups follow alphabetically.  Agent order inside a group follows
the projection order."
  (let ((table (make-hash-table :test #'equal))
        (order nil))
    (dolist (agent (append agents nil))
      (let* ((group
              (herdr-layout-side-window--status-group
               ;; Seen state can override the reported completion word.
               (pcase (plist-get agent :status-group)
                 ((and (or 'done 'idle) effective) effective)
                 (_ (or (plist-get agent :status-word)
                        (plist-get agent :status))))))
             (key (plist-get group :key)))
        (unless (gethash key table)
          (puthash key (list :key key
                             :label (plist-get group :label)
                             :known (plist-get group :known)
                             :agents nil)
                   table)
          (push key order))
        (let ((entry (gethash key table)))
          (plist-put entry :agents
                     (cons agent (plist-get entry :agents)))
          (puthash key entry table))))
    (let* ((known-order
            (mapcar (lambda (pair) (intern (car pair)))
                    herdr-layout-side-window-status-groups))
           (keys
            (sort order
                  (lambda (left right)
                    (let ((left-index (cl-position left known-order))
                          (right-index (cl-position right known-order)))
                      (cond
                       ((and left-index right-index)
                        (< left-index right-index))
                       (left-index t)
                       (right-index nil)
                       (t (string< (symbol-name left)
                                   (symbol-name right)))))))))
      (mapcar
       (lambda (key)
         (let ((entry (gethash key table)))
           (plist-put entry :agents
                      (nreverse (plist-get entry :agents)))
           entry))
       keys))))

;;; Session projection adapter

(defun herdr-layout-side-window--herdr-app-document-p (document)
  "Return non-nil when DOCUMENT is the shared Herdr App document."
  (let* ((name (plist-get document :name))
         (name (cond
                ((herdr-layout-side-window--nonempty-string-p name)
                 name)
                ((and (symbolp name) name)
                 (symbol-name name))
                (t "herdr-app"))))
    (equal name "herdr-app")))

(defun herdr-layout-side-window--projection-space-entry
    (machine-id space)
  "Return a Layout-shaped Space entry for normalized SPACE."
  (list :machine-id machine-id
        :space-id (plist-get space :id)
        :name (plist-get space :name)
        :folder (plist-get space :folder)
        :tabs
        (mapcar
         (lambda (tab)
           (list :tab-id (plist-get tab :id)
                 :name (plist-get tab :name)
                 :root (plist-get tab :root)))
         (append (plist-get space :tabs) nil))))

(defun herdr-layout-side-window--projection-spaces (projection)
  "Return Layout-shaped Space entries from ready documents in PROJECTION."
  (let (entries)
    (dolist (document (append (plist-get projection :documents) nil))
      (let* ((status
              (herdr-layout-side-window--symbol
               (plist-get document :status)))
             (model (plist-get document :shared-model))
             (machine-id (plist-get document :machine-id)))
        (when (and (herdr-layout-side-window--herdr-app-document-p document)
                   (eq status 'ready)
                   (listp model)
                   (herdr-layout-side-window--nonempty-string-p machine-id))
          (dolist (space (append (plist-get model :spaces) nil))
            (push (herdr-layout-side-window--projection-space-entry
                   machine-id space)
                  entries)))))
    (nreverse entries)))

(defun herdr-layout-side-window-projection-model
    (projection active-space-key active-tab-keys &optional active-pane-key)
  "Return the all-Space model for Session PROJECTION.
Ready Herdr App documents contribute Spaces in document order; non-ready or
foreign documents contribute nothing.  AGENTS are read from PROJECTION's
ordered :agents list."
  (herdr-layout-side-window-model
   (herdr-layout-side-window--projection-spaces projection)
   active-space-key
   active-tab-keys
   (plist-get projection :agents)
   active-pane-key))

;;; Stable hits

(defun herdr-layout-side-window--space-hit (space &optional action)
  "Return SPACE's canonical stable hit plist with ACTION."
  (let ((key (copy-tree (plist-get space :space-key) t)))
    (list :kind 'space
          :key key
          :space-key key
          :action (or action 'space-select))))

(defun herdr-layout-side-window--tab-hit (tab &optional action)
  "Return TAB's canonical stable hit plist with ACTION."
  (let ((key (copy-tree (plist-get tab :tab-key) t)))
    (list :kind 'tab
          :key key
          :tab-key key
          :space-key (copy-tree (plist-get tab :space-key) t)
          :action (or action 'tab-select))))

(defun herdr-layout-side-window--pane-hit (pane)
  "Return PANE's canonical stable hit plist."
  (let ((key (copy-tree (plist-get pane :pane-key) t)))
    (list :kind 'pane
          :key key
          :pane-key key
          :space-key (copy-tree (plist-get pane :space-key) t)
          :tab-key (copy-tree (plist-get pane :tab-key) t)
          :action 'pane-select)))

(defun herdr-layout-side-window--agent-hit (agent)
  "Return AGENT's canonical stable hit plist."
  (let ((key (copy-tree (plist-get agent :terminal-key) t)))
    (list :kind 'agent
          :key key
          :terminal-key key
          :space-key (copy-tree (plist-get agent :space-key) t)
          :tab-key (copy-tree (plist-get agent :tab-key) t)
          :pane-key (copy-tree (plist-get agent :pane-key) t)
          :action 'agent-focus)))

(defun herdr-layout-side-window--action-hit (action &rest properties)
  "Return a canonical button hit for ACTION with PROPERTIES."
  (append (list :kind 'action :key nil :action action)
          properties))

(defun herdr-layout-side-window--find-space (model key)
  "Return MODEL's Space with stable KEY, or nil."
  (and (listp model)
       (cl-find-if
        (lambda (space)
          (equal key (plist-get space :space-key)))
        (plist-get model :spaces))))

(defun herdr-layout-side-window--find-tab (model key)
  "Return MODEL's Tab with stable KEY, or nil."
  (when (listp model)
    (cl-block find
      (dolist (space (plist-get model :spaces))
        (dolist (tab (plist-get space :tabs))
          (when (equal key (plist-get tab :tab-key))
            (cl-return-from find tab))))
      nil)))

(defun herdr-layout-side-window--find-pane (model key)
  "Return MODEL's Pane with stable KEY, or nil."
  (when (listp model)
    (cl-block find
      (dolist (space (plist-get model :spaces))
        (dolist (tab (plist-get space :tabs))
          (dolist (pane (plist-get tab :panes))
            (when (equal key (plist-get pane :pane-key))
              (cl-return-from find pane)))))
      nil)))

(defun herdr-layout-side-window--find-agent (model key)
  "Return MODEL's Agent with stable Terminal KEY, or nil."
  (and (listp model)
       (cl-find-if
        (lambda (agent)
          (equal key (plist-get agent :terminal-key)))
        (plist-get model :agents))))

(defun herdr-layout-side-window--canonical-hit (hit model)
  "Return the canonical hit for HIT when it names a live entity in MODEL.
A stale, malformed or missing key is rejected with nil."
  (when (listp hit)
    (let ((kind (plist-get hit :kind))
          (key (plist-get hit :key))
          (action (plist-get hit :action)))
      (when (memq kind herdr-layout-side-window-hit-kinds)
        (pcase kind
          ('space
           (when-let* ((space
                        (herdr-layout-side-window--find-space
                         model key)))
             (herdr-layout-side-window--space-hit
              space
              (if (memq action '(space-select space-toggle))
                  action
                'space-select))))
          ('tab
           (when-let* ((tab
                        (herdr-layout-side-window--find-tab
                         model key)))
             (herdr-layout-side-window--tab-hit
              tab
              (if (memq action '(tab-select tab-toggle))
                  action
                'tab-select))))
          ('pane
           (when-let* ((pane
                        (herdr-layout-side-window--find-pane
                         model key)))
             (herdr-layout-side-window--pane-hit pane)))
          ('agent
           (when-let* ((agent
                        (herdr-layout-side-window--find-agent
                         model key)))
             (herdr-layout-side-window--agent-hit agent)))
          ('action
           (when (memq action herdr-layout-side-window-actions)
             (let ((properties (copy-tree hit t)))
               (cond
                ((eq action 'tab-new)
                 (when-let* ((space
                              (herdr-layout-side-window--find-space
                               model (plist-get hit :space-key))))
                   (plist-put properties :space-key
                              (copy-tree
                               (plist-get space :space-key) t))
                   properties))
                (t properties))))))))))

(defun herdr-layout-side-window-hit-at-pos (pos &optional buffer)
  "Return the validated hit plist at POS in BUFFER, or nil.

This is a pure lookup: it only reads BUFFER's text properties and its
rendered model.  POS may be an integer or a marker in BUFFER.  A hit is
returned only when its stable key still names a live entity in the current
model, so stale, missing or malformed metadata is rejected."
  (let ((buffer (or buffer (current-buffer))))
    (when (and (buffer-live-p buffer)
               (or (integerp pos)
                   (and (markerp pos)
                        (eq (marker-buffer pos) buffer))))
      (with-current-buffer buffer
        (let ((position (if (markerp pos)
                            (marker-position pos)
                          pos)))
          (when (and (>= position (point-min))
                     (< position (point-max)))
            (herdr-layout-side-window--canonical-hit
             (get-text-property
              position herdr-layout-side-window-hit-property)
             herdr-layout-side-window--model)))))))

(provide 'herdr-layout-side-window-model)
;;; herdr-layout-side-window-model.el ends here
