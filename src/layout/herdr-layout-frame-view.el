;;; herdr-layout-frame-view.el --- Per-frame Herdr Layout view state -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Frame-view is Layout's per-frame local View: active Space, the Space ->
;; active Herdr Tab mapping, side-window state, Pane Host root,
;; focused/zoomed Pane, file-tree state, the local recent-Space list and
;; pending Space create/close transactions.  It is the data structure behind
;; the `frame -> frame-view' mapping; there is no global active-Space
;; singleton.
;;
;; This file also owns Emacs tab-bar classification: a Herdr Space tab
;; carries a stable `herdr-space-id' marker whose value is a Space key scoped
;; by the document's machine/core identity.  A bare space-id is never a key.
;; Ordinary tabs carry no marker.
;;
;; M3-B3/B4 migration: Space and Tab window state is owned by
;; `herdr-layout-space-state', which never creates or reads tab-bar tabs.
;; Herdr Space tabs are legacy compatibility only.  New integration must
;; not create them, and `herdr-layout-remove-space-tabs' removes existing
;; marked tabs without closing ordinary tabs or any user buffer.
;;
;; This file also owns the local View file, the frontend's equivalent of the
;; Herdr App's `view.json': the selected Space, each Space's selected Tab,
;; each Tab's focused Pane and the recent-Space list.  It is local View data
;; only, never part of the Core document and never written to the Vault.
;; Zoom, settled state, Pane structure and Pane sizes are not part of it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function herdr-layout--data-get "herdr-layout")
(declare-function herdr-layout--symbol "herdr-layout")
(declare-function tab-bar-close-tab "tab-bar" (&optional tab frame))
(declare-function herdr-layout-side-window-set-region
                  "herdr-layout-side-window-model" (region &optional buffer))
(declare-function herdr-layout-side-window--apply-region
                  "herdr-layout-side-window-commands" ())
(declare-function alita-herdr-sidebar-mode
                  "herdr-layout-side-window-commands" (&optional arg))

(defvar herdr-layout--suppress-prevent-close)

(unless (get 'herdr-layout-error 'error-conditions)
  (define-error 'herdr-layout-error "Herdr layout error"))

(defconst herdr-layout-space-tab-marker 'herdr-space-id
  "Tab-bar parameter marking a tab as a Herdr Space tab.
Its value is a stable machine-scoped Space key plist.  Ordinary tabs
never carry this parameter.")

(cl-defstruct (herdr-layout-frame-view
               (:constructor herdr-layout--frame-view-make))
  frame
  active-space
  space-tabs
  current-tab-key
  side-window
  pane-host-root
  focused-pane
  zoomed-pane
  tree
  recent-spaces
  tab-focus
  pending-space-close
  pending-space-create)

(defconst herdr-layout-recent-spaces-max 20
  "Maximum kept recent-Space entries, matching the Herdr App.")

(defun herdr-layout--frame-view-empty-hash (&optional test)
  "Return an empty hash table with TEST, defaulting to `equal'."
  (make-hash-table :test (or test #'equal)))

(defun herdr-layout--frame-view-initial-tree ()
  "Return a fresh per-frame file-tree state.
M3-A only establishes the per-frame slot; tree rendering still reads
the Layout UI tree until the file-tree slice wires this state."
  (list :mode 'follow
        :root nil
        :root-terminal nil
        :last-terminal-id nil
        :visible nil
        :expanded (herdr-layout--frame-view-empty-hash)
        :buffer nil
        :dirty nil
        :revision 0
        :watch-generation 1))

(defun herdr-layout--frame-view-copy-tree (tree)
  "Return a mutable copy of per-frame file-tree state TREE."
  (let ((copy (copy-sequence tree)))
    (setq copy
          (plist-put
           copy :expanded
           (let ((expanded
                  (or (plist-get tree :expanded)
                      (herdr-layout--frame-view-empty-hash)))
                 (next (herdr-layout--frame-view-empty-hash)))
             (maphash (lambda (key value)
                        (puthash key (copy-tree value t) next))
                      expanded)
             next)))
    copy))

(defun herdr-layout--frame-view-make-copy (frame-view)
  "Return a mutable copy of FRAME-VIEW."
  (let ((copy (copy-herdr-layout-frame-view frame-view)))
    (setf (herdr-layout-frame-view-space-tabs copy)
          (let ((source (herdr-layout-frame-view-space-tabs frame-view))
                (next (herdr-layout--frame-view-empty-hash)))
            (maphash (lambda (key value)
                       (puthash key (copy-tree value t) next))
                     (or source (herdr-layout--frame-view-empty-hash)))
            next)
          (herdr-layout-frame-view-tree copy)
          (herdr-layout--frame-view-copy-tree
           (or (herdr-layout-frame-view-tree frame-view)
               (herdr-layout--frame-view-initial-tree)))
          (herdr-layout-frame-view-recent-spaces copy)
          (copy-tree (herdr-layout-frame-view-recent-spaces frame-view) t)
          (herdr-layout-frame-view-tab-focus copy)
          (let ((source
                 (herdr-layout-frame-view-tab-focus frame-view))
                (next (herdr-layout--frame-view-empty-hash)))
            (maphash (lambda (key value)
                       (puthash key (copy-tree value t) next))
                     (or source
                         (herdr-layout--frame-view-empty-hash)))
            next)
          (herdr-layout-frame-view-pending-space-close copy)
          (copy-tree (herdr-layout-frame-view-pending-space-close
                      frame-view)
                     t)
          (herdr-layout-frame-view-pending-space-create copy)
          (copy-tree (herdr-layout-frame-view-pending-space-create
                      frame-view)
                     t))
    copy))

(defun herdr-layout--frame-view-create (frame)
  "Return a fresh frame-view for FRAME."
  (herdr-layout--frame-view-make
   :frame frame
   :active-space nil
   :space-tabs (herdr-layout--frame-view-empty-hash)
   :current-tab-key nil
   :side-window nil
   :pane-host-root nil
   :focused-pane nil
   :zoomed-pane nil
   :tree (herdr-layout--frame-view-initial-tree)
   :recent-spaces nil
   :tab-focus (herdr-layout--frame-view-empty-hash)
   :pending-space-close nil
   :pending-space-create nil))

;;; Stable keys

(defun herdr-layout-space-key (machine-id space-id)
  "Return a stable Space key scoped by MACHINE-ID and SPACE-ID.
Keys always carry the document's machine/core scope; a bare space-id is
never used as a key."
  (unless (and (stringp machine-id)
               (not (string-empty-p machine-id))
               (stringp space-id)
               (not (string-empty-p space-id)))
    (signal 'herdr-layout-error
            (list "Space key requires non-empty machine-id and space-id"
                  machine-id space-id)))
  (list :machine-id machine-id :space-id space-id))

(defun herdr-layout-tab-key (machine-id space-id tab-id)
  "Return a stable Herdr Tab key for MACHINE-ID, SPACE-ID and TAB-ID."
  (append (herdr-layout-space-key machine-id space-id)
          (list :tab-id tab-id)))

(defun herdr-layout-pane-key (machine-id space-id tab-id pane-id)
  "Return a stable Pane key for MACHINE-ID, SPACE-ID, TAB-ID and PANE-ID."
  (append (herdr-layout-tab-key machine-id space-id tab-id)
          (list :pane-id pane-id)))

(defun herdr-layout-space-key-p (value)
  "Return non-nil when VALUE is a valid Space key plist."
  (and (listp value)
       (null (plist-get value :tab-id))
       (null (plist-get value :pane-id))
       (stringp (plist-get value :machine-id))
       (not (string-empty-p (plist-get value :machine-id)))
       (stringp (plist-get value :space-id))
       (not (string-empty-p (plist-get value :space-id)))))

(defun herdr-layout-tab-key-p (value)
  "Return non-nil when VALUE is a valid Herdr Tab key plist."
  (and (listp value)
       (null (plist-get value :pane-id))
       (stringp (plist-get value :machine-id))
       (not (string-empty-p (plist-get value :machine-id)))
       (stringp (plist-get value :space-id))
       (not (string-empty-p (plist-get value :space-id)))
       (stringp (plist-get value :tab-id))
       (not (string-empty-p (plist-get value :tab-id)))))

(defun herdr-layout-pane-key-p (value)
  "Return non-nil when VALUE is a valid Pane key plist."
  (and (listp value)
       (stringp (plist-get value :machine-id))
       (not (string-empty-p (plist-get value :machine-id)))
       (stringp (plist-get value :space-id))
       (not (string-empty-p (plist-get value :space-id)))
       (stringp (plist-get value :tab-id))
       (not (string-empty-p (plist-get value :tab-id)))
       (stringp (plist-get value :pane-id))
       (not (string-empty-p (plist-get value :pane-id)))))

(defun herdr-layout-key-machine-id (key)
  "Return KEY's machine/core scope."
  (and (listp key) (plist-get key :machine-id)))

;;; Tab classification

(defun herdr-layout-tab-space-key (tab)
  "Return TAB's stable Space key, or nil for an ordinary tab.
TAB is one entry from `tab-bar-tabs': the entry's parameters carry the
`herdr-space-id' marker; ordinary tabs have no marker."
  (let ((key (and (listp tab)
                  (cdr (assq herdr-layout-space-tab-marker (cdr tab))))))
    (and (herdr-layout-space-key-p key)
         (copy-tree key t))))

(defun herdr-layout-tab-space-p (tab)
  "Return non-nil when TAB is a Herdr Space tab."
  (not (null (herdr-layout-tab-space-key tab))))

(defun herdr-layout-tab-set-space-key (tab space-key)
  "Set SPACE-KEY as TAB's `herdr-space-id' marker.
TAB must be a live tab-bar tab entry; the marker is stored in the
frame's tab-bar data so it survives tab switching."
  (unless (herdr-layout-space-key-p space-key)
    (signal 'herdr-layout-error
            (list "Invalid Space key for tab marker" space-key)))
  (unless (and (listp tab) (listp (cdr tab)))
    (signal 'herdr-layout-error
            (list "Cannot mark a non-tab entry" tab)))
  (let ((cell (assq herdr-layout-space-tab-marker (cdr tab))))
    (if cell
        (setcdr cell (copy-tree space-key t))
      (setcdr (last (cdr tab))
              (list (cons herdr-layout-space-tab-marker
                          (copy-tree space-key t))))))
  tab)

(defun herdr-layout-tab-clear-space-key (tab)
  "Remove TAB's `herdr-space-id' marker, making it an ordinary tab."
  (when (and (listp tab) (listp (cdr tab)))
    (let ((cell (assq herdr-layout-space-tab-marker (cdr tab))))
      (when cell
        (setcdr tab (delq cell (cdr tab))))))
  tab)

(defun herdr-layout-tab-name (tab)
  "Return TAB's display name."
  (let ((name (and (listp tab) (cdr (assq 'name (cdr tab))))))
    (if (and (stringp name) (not (string-empty-p name)))
        name
      "")))

(defun herdr-layout-tab-set-name (tab name)
  "Set TAB's display NAME and mark it explicit."
  (when (and (listp tab) (listp (cdr tab)))
    (let ((name-cell (assq 'name (cdr tab))))
      (if name-cell
          (setcdr name-cell name)
        (setcdr (last (cdr tab)) (list (cons 'name name)))))
    (unless (assq 'explicit-name (cdr tab))
      (setcdr (last (cdr tab)) '((explicit-name)))))
  tab)

(defun herdr-layout--tab-bar-entries (&optional frame)
  "Return FRAME's raw tab-bar entries without tab-bar side effects.
`tab-bar-tabs' auto-creates an initial tab when the frame parameter is
empty, so read paths use the frame parameter directly."
  (and (boundp 'tab-bar-mode)
       tab-bar-mode
       (or (null frame) (frame-live-p frame))
       (frame-parameter (or frame (selected-frame)) 'tabs)))

(defun herdr-layout--current-tab (&optional frame)
  "Return FRAME's current tab-bar tab, or nil when tab-bar is disabled."
  (let ((tabs (herdr-layout--tab-bar-entries frame)))
    (cl-find-if (lambda (tab) (eq (car tab) 'current-tab)) tabs)))

(defun herdr-layout--tab-by-space-key (space-key &optional frame)
  "Return FRAME's tab marked with SPACE-KEY, or nil."
  (cl-find-if
   (lambda (tab)
     (equal space-key (herdr-layout-tab-space-key tab)))
   (herdr-layout--tab-bar-entries frame)))

(defun herdr-layout--tab-index (tab &optional frame)
  "Return TAB's 1-based index in FRAME's tab-bar, or nil."
  (let ((tabs (herdr-layout--tab-bar-entries frame))
        (index 1)
        found)
    (while (and tabs (not found))
      (when (eq (car tabs) tab)
        (setq found index))
      (cl-incf index)
      (setq tabs (cdr tabs)))
    found))

(defun herdr-layout-space-tab-entries (&optional frame)
  "Return FRAME's legacy Herdr Space tab entries.
This is a read-only migration helper; it never creates a tab."
  (cl-remove-if-not
   #'herdr-layout-tab-space-p
   (herdr-layout--tab-bar-entries frame)))

(defun herdr-layout-remove-space-tabs (&optional frame)
  "Remove legacy Herdr Space tabs from FRAME's tab-bar.
Only entries carrying a valid `herdr-space-id\=' marker are touched.
Ordinary tabs, user buffers and Herdr-managed window state are preserved.  When
the last remaining tab is a Space tab it is converted to an ordinary tab
instead of leaving an empty tab-bar.  Return the number of Space tabs
removed or converted.  The M3-B3/B4 Space-state engine never calls this
function and never creates tab-bar tabs."
  (let ((frame (or frame (selected-frame)))
        (removed 0))
    (when (and (frame-live-p frame)
               (boundp 'tab-bar-mode)
               tab-bar-mode
               (fboundp 'tab-bar-close-tab))
      (with-selected-frame frame
        (let ((initial (length (herdr-layout--tab-bar-entries frame))))
          (dotimes (_ initial)
            (let* ((tabs (herdr-layout--tab-bar-entries frame))
                   (position
                    (cl-position-if #'herdr-layout-tab-space-p tabs)))
              (when position
                (if (= 1 (length tabs))
                    (progn
                      (herdr-layout-tab-clear-space-key (nth 0 tabs))
                      (cl-incf removed))
                  (let ((herdr-layout--suppress-prevent-close t))
                    (tab-bar-close-tab (1+ position)))
                  (cl-incf removed))))))))
    removed))

;;; Frame-view accessors

(defun herdr-layout--frame-view-tab-focus (frame-view tab-key)
  "Return FRAME-VIEW's remembered focused Pane key for TAB-KEY."
  (and frame-view
       (herdr-layout-tab-key-p tab-key)
       (let ((table
              (herdr-layout-frame-view-tab-focus frame-view)))
         (and table (gethash tab-key table)))))

(defun herdr-layout--frame-view-set-tab-focus
    (frame-view tab-key pane-key)
  "Remember PANE-KEY as FRAME-VIEW's focused Pane for TAB-KEY.
A nil or invalid PANE-KEY forgets the Tab's remembered focus."
  (when (and frame-view (herdr-layout-tab-key-p tab-key))
    (let ((table (herdr-layout-frame-view-tab-focus frame-view)))
      (unless table
        (setq table (herdr-layout--frame-view-empty-hash))
        (setf (herdr-layout-frame-view-tab-focus frame-view)
              table))
      (if (herdr-layout-pane-key-p pane-key)
          (puthash tab-key (copy-tree pane-key t) table)
        (remhash tab-key table))))
  frame-view)

(defun herdr-layout--frame-view-record-focus (frame-view)
  "Remember FRAME-VIEW's focused Pane under its current Tab.
The remembered key is local View data only; it never selects a Window."
  (when frame-view
    (let ((tab-key
           (herdr-layout-frame-view-current-tab-key frame-view))
          (pane-key
           (herdr-layout-frame-view-focused-pane frame-view)))
      (when (and (herdr-layout-tab-key-p tab-key)
                 (herdr-layout-pane-key-p pane-key))
        (herdr-layout--frame-view-set-tab-focus
         frame-view tab-key pane-key))))
  frame-view)

(defun herdr-layout--frame-view-space-tab (frame-view space-key)
  "Return FRAME-VIEW's Space entry for SPACE-KEY, or nil."
  (gethash space-key (herdr-layout-frame-view-space-tabs frame-view)))

(defun herdr-layout--frame-view-space-tab-put
    (frame-view space-key tab-key)
  "Record TAB-KEY as FRAME-VIEW's active Herdr Tab for SPACE-KEY."
  (puthash space-key
           (list :active-tab-key (copy-tree tab-key t))
           (herdr-layout-frame-view-space-tabs frame-view))
  frame-view)

(defun herdr-layout--frame-view-space-tab-remove (frame-view space-key)
  "Forget FRAME-VIEW's Space entry for SPACE-KEY."
  (remhash space-key (herdr-layout-frame-view-space-tabs frame-view))
  frame-view)

(defun herdr-layout-frame-view-active-tab-key (frame-view space-key)
  "Return FRAME-VIEW's active Herdr Tab key for SPACE-KEY, or nil."
  (let ((entry (herdr-layout--frame-view-space-tab
                frame-view space-key)))
    (and entry (plist-get entry :active-tab-key))))

;;; Normalized-model walkers

(defun herdr-layout--model-panes (node)
  "Return Pane descriptors below normalized NODE in depth-first order.
Each descriptor is a plist with :pane-id and :content (:type plus the
terminal address for terminal panes)."
  (let ((content (plist-get node :content))
        panes)
    (when (and content
               (memq (plist-get content :type) '(terminal mod)))
      (push (list :pane-id (plist-get node :id)
                  :content content)
            panes))
    (dolist (child (plist-get node :children))
      (setq panes
            (nconc panes (herdr-layout--model-panes child))))
    (nreverse panes)))

(defun herdr-layout--model-space-entry (machine-id space)
  "Return a Layout space entry for normalized SPACE under MACHINE-ID."
  (list :machine-id machine-id
        :space-id (plist-get space :id)
        :name (plist-get space :name)
        :folder (plist-get space :folder)
        :tabs
        (mapcar
         (lambda (tab)
           (list :tab-id (plist-get tab :id)
                 :name (plist-get tab :name)
                 :panes
                 (herdr-layout--model-panes (plist-get tab :root))))
         (plist-get space :tabs))))

(defun herdr-layout--herdr-app-document-p (document)
  "Return non-nil when DOCUMENT is a shared Herdr App document.
The Session's established default-name representation uses a missing or
nil name for `herdr-app'."
  (let ((name
         (herdr-layout--data-get document "name" "herdr-app")))
    (equal (or name "herdr-app") "herdr-app")))

(defun herdr-layout--projection-startup-space-ready-p (projection)
  "Return non-nil when no relevant document in PROJECTION is loading.
Readiness is derived from the Session projection itself rather than a
separate Layout registry."
  (let ((ready t))
    (dolist (document
             (append
              (herdr-layout--data-get projection "documents")
              nil))
      (when
          (and
           (herdr-layout--herdr-app-document-p document)
           (or
            (eq (herdr-layout--symbol
                 (herdr-layout--data-get document "status"))
                'loading)
            (herdr-layout--data-get document "loading")))
        (setq ready nil)))
    ready))

(defun herdr-layout--projection-space-entries (projection)
  "Return Space entries from PROJECTION's ready Herdr App documents.
Each entry is a plist built by `herdr-layout--model-space-entry'.  Only
documents with a normalized shared model participate; Layout never
parses raw document JSON."
  (let (entries)
    (dolist (document
             (append
              (herdr-layout--data-get projection "documents")
              nil))
      (let* ((status (herdr-layout--symbol
                      (herdr-layout--data-get document "status")))
             (model (herdr-layout--data-get
                     document "shared-model"))
             (machine-id (herdr-layout--data-get
                          document "machine-id")))
        (when (and (herdr-layout--herdr-app-document-p document)
                   (eq status 'ready)
                   (listp model)
                   (stringp machine-id)
                   (not (string-empty-p machine-id)))
          (dolist (space (plist-get model :spaces))
            (push (herdr-layout--model-space-entry
                   machine-id space)
                  entries)))))
    (nreverse entries)))

(defun herdr-layout--space-entry (space-key projection)
  "Return the Space entry for SPACE-KEY in PROJECTION, or nil."
  (cl-find-if
   (lambda (entry)
     (and (equal (plist-get entry :machine-id)
                 (plist-get space-key :machine-id))
          (equal (plist-get entry :space-id)
                 (plist-get space-key :space-id))))
   (herdr-layout--projection-space-entries projection)))

(defun herdr-layout--space-tab-count (entry)
  "Return ENTRY's Tab count."
  (length (plist-get entry :tabs)))

(defun herdr-layout--space-terminal-count (entry)
  "Return ENTRY's Terminal pane count."
  (let ((count 0))
    (dolist (tab (plist-get entry :tabs))
      (dolist (pane (plist-get tab :panes))
        (when (eq (plist-get (plist-get pane :content) :type)
                  'terminal)
          (cl-incf count))))
    count))

(defun herdr-layout--space-terminal-addresses (entry)
  "Return ENTRY's ordered Terminal addresses."
  (let (addresses)
    (dolist (tab (plist-get entry :tabs))
      (dolist (pane (plist-get tab :panes))
        (let* ((content (plist-get pane :content))
               (address
                (and (eq (plist-get content :type) 'terminal)
                     (plist-get content :terminal))))
          (when (and (stringp address)
                     (not (string-empty-p address)))
            (push address addresses)))))
    (nreverse addresses)))

(defun herdr-layout--pane-projection-space
    (pane-projection space-key)
  "Return PANE-PROJECTION's Space for SPACE-KEY."
  (and pane-projection
       (cl-find-if
        (lambda (space)
          (equal space-key (plist-get space :space-key)))
        (plist-get pane-projection :spaces))))

(defun herdr-layout--pane-projection-tab
    (pane-projection tab-key)
  "Return PANE-PROJECTION's Tab for TAB-KEY."
  (and pane-projection
       (cl-find-if
        (lambda (tab)
          (equal tab-key (plist-get tab :tab-key)))
        (cl-mapcan
         (lambda (space)
           (copy-sequence (plist-get space :tabs)))
         (plist-get pane-projection :spaces)))))

(defun herdr-layout--pane-projection-pane
    (pane-projection tab-key pane-key)
  "Return PANE-PROJECTION's Pane for TAB-KEY and PANE-KEY, or nil."
  (let ((tab
         (herdr-layout--pane-projection-tab
          pane-projection tab-key)))
    (and tab
         (herdr-layout-pane-key-p pane-key)
         (cl-find-if
          (lambda (pane)
            (equal pane-key (plist-get pane :pane-key)))
          (plist-get tab :panes)))))

(defun herdr-layout--reconcile-b3b4-frame-view
    (pane-projection view)
  "Reconcile VIEW's active Space/Tab with PANE-PROJECTION."
  (let* ((spaces (plist-get pane-projection :spaces))
         (active-space
          (herdr-layout-frame-view-active-space view))
         (active-entry
          (herdr-layout--pane-projection-space
           pane-projection active-space))
         (active-space
          (or (and active-entry
                   (copy-tree active-space t))
              (copy-tree
               (plist-get (car spaces) :space-key)
               t))))
    (dolist (space spaces)
      (let* ((space-key (plist-get space :space-key))
             (tabs (plist-get space :tabs))
             (active-tab
              (herdr-layout-frame-view-active-tab-key
               view space-key))
             (tab
              (cl-find-if
               (lambda (candidate)
                 (equal active-tab
                        (plist-get candidate :tab-key)))
               tabs))
             (tab-key
              (or (and tab active-tab)
                  (plist-get (car tabs) :tab-key))))
        (if tab-key
            (herdr-layout--frame-view-space-tab-put
             view space-key tab-key)
          (herdr-layout--frame-view-space-tab-remove
           view space-key))))
    (let ((active-tab
           (and active-space
                (herdr-layout-frame-view-active-tab-key
                 view active-space))))
      (setf (herdr-layout-frame-view-active-space view)
            active-space
            (herdr-layout-frame-view-current-tab-key view)
            (or active-tab 'ordinary)))
    view))

;;; Side Window data and rendering

(defun herdr-layout--side-window-string (value fallback)
  "Return VALUE as a safe single display line, or FALLBACK."
  (let ((display
         (and (stringp value)
              (string-trim
               (replace-regexp-in-string
                "[\r\n\t]+" " " value)))))
    (if (and display (not (string-empty-p display)))
        display
      fallback)))

(defun herdr-layout-side-window-view-model
    (space-key space-entry active-tab-key agents)
  "Return the read-only Side Window model for the current Space.
SPACE-KEY scopes SPACE-ENTRY, ACTIVE-TAB-KEY selects the active Tab,
and AGENTS is the Session projection's ordered Agent list.  Include
only Agents whose Terminal address is referenced by a Terminal Pane in
SPACE-ENTRY.  Preserve Tab, Pane and Agent projection order without
deriving Agent identity or status."
  (let* ((machine-id (plist-get space-key :machine-id))
         (space-id (plist-get space-key :space-id))
         (terminal-addresses
          (herdr-layout--space-terminal-addresses space-entry))
         (tabs
          (mapcar
           (lambda (tab)
             (let ((tab-key
                    (herdr-layout-tab-key
                     machine-id space-id (plist-get tab :tab-id))))
               (list :tab-key tab-key
                     :name
                     (herdr-layout--side-window-string
                      (plist-get tab :name)
                      "Unnamed Tab")
                     :active
                     (and active-tab-key
                          (equal tab-key active-tab-key)))))
           (plist-get space-entry :tabs)))
         (filtered-agents nil))
    (dolist (agent agents)
      (when (member (plist-get agent :terminal-address)
                    terminal-addresses)
        (push (copy-tree agent t) filtered-agents)))
    (list :space-key (copy-tree space-key t)
          :space-name
          (herdr-layout--side-window-string
           (plist-get space-entry :name)
           "Unnamed Space")
          :active-tab-key (copy-tree active-tab-key t)
          :tabs tabs
          :agents (nreverse filtered-agents))))

(defun herdr-layout-side-window-render (buffer model)
  "Render MODEL into BUFFER as read-only Herdr Side Window text.
Only BUFFER is cleared and redrawn.  MODEL is the plist returned by
`herdr-layout-side-window-view-model'.  This legacy single-region view
uses `alita-herdr-sidebar-mode' with the `spaces' region."
  (unless (buffer-live-p buffer)
    (user-error "Cannot render Herdr Side Window into a dead buffer"))
  (with-current-buffer buffer
    (herdr-layout-side-window-set-region 'spaces buffer)
    (unless (derived-mode-p 'alita-herdr-sidebar-mode)
      (alita-herdr-sidebar-mode))
    (herdr-layout-side-window--apply-region)
    (let ((inhibit-read-only t)
          (tabs (plist-get model :tabs))
          (agents (plist-get model :agents)))
      (erase-buffer)
      (insert
       (herdr-layout--side-window-string
        (plist-get model :space-name)
        "Unnamed Space")
       "\n\nTabs:\n")
      (if tabs
          (dolist (tab tabs)
            (insert
             (if (plist-get tab :active) "  * " "    ")
             (herdr-layout--side-window-string
              (plist-get tab :name)
              "Unnamed Tab")
             "\n"))
        (insert "    (none)\n"))
      (insert "\nAgents:\n")
      (if agents
          (dolist (agent agents)
            (insert
             "  - "
             (herdr-layout--side-window-string
              (plist-get agent :title)
              "Untitled Agent")
             " ["
             (herdr-layout--side-window-string
              (plist-get agent :status-word)
              "unknown")
             "]\n"))
        (insert "    (none)\n"))
      (setq buffer-read-only t)
      (goto-char (point-min))))
  buffer)

;;; Recent Spaces

(defun herdr-layout--frame-view-recent-insert
    (frame-view name folder)
  "Record NAME/FOLDER as FRAME-VIEW's most recent Space.
The Herdr App keeps at most 20 entries; a name already present moves to
the front."
  (let ((kept nil)
        (source
         (cons (list :name name :folder folder)
               (cl-remove-if
                (lambda (entry)
                  (equal name (plist-get entry :name)))
                (herdr-layout-frame-view-recent-spaces frame-view))))
        (count 0))
    (while (and source
                (< count herdr-layout-recent-spaces-max))
      (push (car source) kept)
      (cl-incf count)
      (setq source (cdr source)))
    (setf (herdr-layout-frame-view-recent-spaces frame-view)
          (nreverse kept)))
  frame-view)

;;; Local View file

;; The local View is Layout's own view.json equivalent: the selected Space,
;; each Space's selected Tab, each Tab's focused Pane and the recent-Space
;; list.  It is never part of the Core document and is never written to the
;; Vault.  Zoom, settled state, Pane structure and Pane sizes are owned
;; elsewhere and are deliberately absent from this file.

(defconst herdr-layout-view-state-version 1
  "Version of the local Herdr Layout View file format.")

(defvar herdr-layout-view-state-file nil
  "Explicit local View file path, overriding the cache convention.
When nil the path is derived from `herdr-layout-view-state-directory'.
Batch (noninteractive) sessions persist only when this is set, so tests
never touch the user's cache.")

(defcustom herdr-layout-view-state-directory nil
  "Directory for Herdr Layout's local View file.
When nil, use a `herdr' subdirectory of `user-emacs-directory'.  Users
and integrations may point this at their own cache directory instead."
  :type '(choice (const nil) directory)
  :group 'herdr)

(defun herdr-layout-view-state-persist-p ()
  "Return non-nil when the local View should be written and restored."
  (or herdr-layout-view-state-file
      (not noninteractive)))

(defun herdr-layout-view-state-path ()
  "Return the local View file path, or nil when it cannot be derived."
  (let ((override herdr-layout-view-state-file))
    (cond
     ((and (stringp override) (not (string-empty-p override)))
      (expand-file-name override))
     ((herdr-layout-view-state-persist-p)
      (let ((directory
             (and (stringp herdr-layout-view-state-directory)
                  (not (string-empty-p herdr-layout-view-state-directory))
                  herdr-layout-view-state-directory)))
        (expand-file-name
         "herdr-layout-view.eld"
         (if directory
             directory
           (expand-file-name "herdr" user-emacs-directory)))))
     (t nil))))

(defun herdr-layout-view-state-encode (view)
  "Return VIEW's persistable local View plist.
Only the selected Space, each Space's selected Tab, each Tab's focused
Pane and the recent-Space list are encoded."
  (let (space-tabs tab-focus)
    (let ((table
           (or (herdr-layout-frame-view-space-tabs view)
               (herdr-layout--frame-view-empty-hash))))
      (maphash
       (lambda (space-key entry)
         (let ((tab-key (plist-get entry :active-tab-key)))
           (when (and (herdr-layout-space-key-p space-key)
                      (herdr-layout-tab-key-p tab-key))
             (push (list :space-key (copy-tree space-key t)
                         :tab-key (copy-tree tab-key t))
                   space-tabs))))
       table))
    (let ((table
           (or (herdr-layout-frame-view-tab-focus view)
               (herdr-layout--frame-view-empty-hash))))
      (maphash
       (lambda (tab-key pane-key)
         (when (and (herdr-layout-tab-key-p tab-key)
                    (herdr-layout-pane-key-p pane-key))
           (push (list :tab-key (copy-tree tab-key t)
                       :pane-key (copy-tree pane-key t))
                 tab-focus)))
       table))
    (list :version herdr-layout-view-state-version
          :active-space
          (let ((space-key
                 (herdr-layout-frame-view-active-space view)))
            (and (herdr-layout-space-key-p space-key)
                 (copy-tree space-key t)))
          :space-tabs
          (sort space-tabs
                (lambda (left right)
                  (string< (format "%S" left)
                           (format "%S" right))))
          :tab-focus
          (sort tab-focus
                (lambda (left right)
                  (string< (format "%S" left)
                           (format "%S" right))))
          :recent-spaces
          (copy-tree
           (herdr-layout-frame-view-recent-spaces view) t))))

(defun herdr-layout-view-state--valid-pairs (entries key)
  "Return ENTRIES that are plists carrying KEY and no other requirement."
  (let (kept)
    (dolist (entry entries)
      (when (and (listp entry)
                 (or (null entry) (keywordp (car entry)))
                 (plist-get entry key))
        (push (copy-tree entry t) kept)))
    (nreverse kept)))

(defun herdr-layout-view-state--decode-recent (entries)
  "Return validated recent-Space ENTRIES from decoded View data."
  (let (kept (count 0))
    (dolist (entry entries)
      (when (and (< count herdr-layout-recent-spaces-max)
                 (listp entry)
                 (or (null entry) (keywordp (car entry))))
        (let ((name (plist-get entry :name))
              (folder (plist-get entry :folder)))
          (when (and (stringp name) (not (string-empty-p name)))
            (push (list :name name
                        :folder (and (stringp folder) folder))
                  kept)
            (cl-incf count)))))
    (nreverse kept)))

(defun herdr-layout-view-state-decode (data)
  "Return a validated local View plist from DATA, or nil.
A missing, malformed or mismatched version falls back to nil so startup
proceeds with default View state."
  (and (listp data)
       (or (null data) (keywordp (car data)))
       (equal herdr-layout-view-state-version
              (plist-get data :version))
       (let* ((active (plist-get data :active-space))
              (space-tabs
               (herdr-layout-view-state--valid-pairs
                (plist-get data :space-tabs) :space-key))
              (tab-focus
               (herdr-layout-view-state--valid-pairs
                (plist-get data :tab-focus) :tab-key))
              (recent
               (herdr-layout-view-state--decode-recent
                (plist-get data :recent-spaces)))
              (space-tabs
               (cl-remove-if-not
                (lambda (entry)
                  (and (herdr-layout-space-key-p
                        (plist-get entry :space-key))
                       (herdr-layout-tab-key-p
                        (plist-get entry :tab-key))))
                space-tabs))
              (tab-focus
               (cl-remove-if-not
                (lambda (entry)
                  (and (herdr-layout-tab-key-p
                        (plist-get entry :tab-key))
                       (herdr-layout-pane-key-p
                        (plist-get entry :pane-key))))
                tab-focus)))
         (when (or (null active)
                   (herdr-layout-space-key-p active))
           (list :active-space
                 (and active (copy-tree active t))
                 :space-tabs space-tabs
                 :tab-focus tab-focus
                 :recent-spaces recent)))))

(defun herdr-layout-view-state-write (view &optional path)
  "Write VIEW's local View state to PATH.  Return PATH or nil.
The write is atomic: a temporary sibling is renamed into place."
  (let ((path (or path (herdr-layout-view-state-path))))
    (when path
      (let* ((directory (file-name-directory path))
             (temporary (concat path ".tmp"))
             (data (herdr-layout-view-state-encode view)))
        (when directory
          (make-directory directory t))
        (unwind-protect
            (progn
              (with-temp-buffer
                (let ((print-length nil)
                      (print-level nil)
                      (print-circle nil)
                      (coding-system-for-write 'utf-8-unix))
                  (prin1 data (current-buffer))
                  (insert "\n")
                  (write-region (point-min) (point-max)
                                temporary nil 'silent)))
              (rename-file temporary path t)
              path)
          (when (file-exists-p temporary)
            (ignore-errors (delete-file temporary))))))))

(defun herdr-layout-view-state-read (&optional path)
  "Return the validated local View plist from PATH, or nil.
Missing, unreadable, corrupt and version-mismatched files all return
nil; no error escapes."
  (let ((path (or path (herdr-layout-view-state-path))))
    (when (and (stringp path) (file-readable-p path))
      (condition-case nil
          (with-temp-buffer
            (let ((coding-system-for-read 'utf-8-unix))
              (insert-file-contents path))
            (goto-char (point-min))
            (let ((read-eval nil))
              (ignore read-eval)
              (herdr-layout-view-state-decode
               (read (current-buffer)))))
        (error nil)))))

(provide 'herdr-layout-frame-view)

;;; herdr-layout-frame-view.el ends here
