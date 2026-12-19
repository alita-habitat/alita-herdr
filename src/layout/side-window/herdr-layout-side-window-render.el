;;; herdr-layout-side-window-render.el --- Side Window renderer -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Faces, optional icons and the read-only renderer for the two scrolling
;; Side Window zones plus the fixed settings footer.
;;
;; The renderer never creates, deletes or selects a window.  It only redraws
;; its own buffer and restores that buffer's point and window-start, so a
;; passive refresh cannot steal focus or reset the user's scroll position.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'herdr-layout-side-window-model)

(declare-function alita-herdr-sidebar-mode
                  "herdr-layout-side-window-commands" (&optional arg))
(declare-function herdr-layout-side-window--apply-region
                  "herdr-layout-side-window-commands" ())
(declare-function herdr-layout-side-window--side-buffers
                  "herdr-layout-side-window-commands" ())

(defgroup herdr-layout-side-window nil
  "Herdr right Side Window."
  :group 'herdr)

;;;; Faces

(defface herdr-layout-side-window-title-face
  '((t (:inherit bold)))
  "Face for Side Window section titles.")

(defface herdr-layout-side-window-muted-face
  '((t (:inherit shadow)))
  "Face for Side Window secondary text and counts.")

(defface herdr-layout-side-window-space-name-face
  '((t (:inherit bold)))
  "Face for a Space name.")

(defface herdr-layout-side-window-space-current-face
  '((t (:inherit (hl-line highlight) :extend t)))
  "Face for the current Space row.")

(defface herdr-layout-side-window-tab-current-face
  '((t (:inherit bold)))
  "Face for the current Tab name.")

(defface herdr-layout-side-window-selected-face
  '((t (:inherit highlight :extend t)))
  "Face for the focused Pane or Agent row.")

(defface herdr-layout-side-window-hover-face
  '((t (:inherit highlight)))
  "Face used for mouse hover on a Side Window row.")

(defface herdr-layout-side-window-line-face
  '((t (:inherit hl-line)))
  "Face for the keyboard cursor line.")

(defface herdr-layout-side-window-guide-face
  '((t (:foreground "gray35")))
  "Face for tree guide lines.")

(defface herdr-layout-side-window-button-face
  '((t (:foreground "green" :weight bold)))
  "Face for actionable Side Window buttons.")

(defface herdr-layout-side-window-divider-face
  '((t (:inherit (vertical-border default) :extend t)))
  "Face for the draggable Side Window divider.")

(defface herdr-layout-side-window-working-face
  '((t (:foreground "green" :weight bold)))
  "Face for working Agents.")

(defface herdr-layout-side-window-waiting-face
  '((t (:foreground "orange" :weight bold)))
  "Face for waiting Agents.")

(defface herdr-layout-side-window-done-face
  '((t (:foreground "deep sky blue" :weight bold)))
  "Face for Agents that finished a task and need attention.")

(defface herdr-layout-side-window-idle-face
  '((t (:foreground "gray60")))
  "Face for idle Agents.")

(defface herdr-layout-side-window-space-tile-face
  '((t (:inherit font-lock-function-name-face :weight bold)))
  "Face for the single theme-coloured Space tile.")

(defface herdr-layout-side-window-space-action-face
  '((t (:foreground "DarkSeaGreen" :weight bold)))
  "Face for the grey-green Space action button.")

(defface herdr-layout-side-window-icon-face
  '((t (:height 1.15)))
  "Face that enlarges Side Window icons without changing line spacing.")

;;;; Optional icons

(defcustom herdr-layout-side-window-icon-style 'auto
  "Icon style used by the Side Window.
`auto' uses Nerd Icons when that package is already available and falls
back to plain text glyphs.  Herdr never installs or requires Nerd Icons."
  :type '(choice (const auto) (const text) (const nerd-icons))
  :group 'herdr-layout-side-window)

(defcustom herdr-layout-side-window-icons
  '((fold-open . "▾")
    (fold-closed . "▸")
    (tab . "▤")
    (terminal . "❯")
    (mod . "◈")
    (agent . "✦")
    (dot . "●")
    (dot-outline . "○")
    (settings . "⚙")
    (new . "+")
    (divider . "─"))
  "Plain-text Side Window icons."
  :type '(alist :key-type symbol :value-type string)
  :group 'herdr-layout-side-window)

(defcustom herdr-layout-side-window-icon-function nil
  "Function returning the icon string for a Side Window icon name.
When nil, `herdr-layout-side-window-icon-style' selects the default."
  :type '(choice (const nil) function)
  :group 'herdr-layout-side-window)

(defcustom herdr-layout-side-window-icon-height 1.15
  "Height factor for Nerd Icons, matching Alita Emacs' icon policy."
  :type 'number
  :group 'herdr-layout-side-window)

(defcustom herdr-layout-side-window-icon-v-adjust 0.0
  "Baseline adjustment for Nerd Icons, matching Alita Emacs' icon policy."
  :type 'number
  :group 'herdr-layout-side-window)

(defvar herdr-layout-side-window--nerd-icons-availability 'unknown
  "Cached result of the optional Nerd Icons availability check.")

(defun herdr-layout-side-window-nerd-icons-available-p ()
  "Return non-nil when the optional Nerd Icons package can be used."
  (when (eq herdr-layout-side-window--nerd-icons-availability 'unknown)
    (setq herdr-layout-side-window--nerd-icons-availability
          (and (require 'nerd-icons nil t)
               (or (fboundp 'nerd-icons-codicon)
                   (fboundp 'nerd-icons-mdicon)))))
  herdr-layout-side-window--nerd-icons-availability)

(defun herdr-layout-side-window--nerd-icon (name)
  "Return the Nerd Icons glyph for NAME, or nil."
  (when (and name
             (herdr-layout-side-window-nerd-icons-available-p))
    (let ((codicon
           (pcase name
             ('fold-open "nf-cod-chevron_down")
             ('fold-closed "nf-cod-chevron_right")
             ('tab "nf-cod-multiple_windows")
             ('terminal "nf-cod-terminal")
             ('mod "nf-cod-extensions")
             ('agent "nf-cod-hubot")
             ('dot "nf-cod-circle_filled")
             ('dot-outline "nf-cod-circle_outline")
             ('settings "nf-cod-settings_gear")
             ('new "nf-cod-add")
             ('divider "nf-cod-horizontal_rule"))))
      (cond
       ((and codicon (fboundp 'nerd-icons-codicon))
        (funcall 'nerd-icons-codicon codicon
                 :height herdr-layout-side-window-icon-height
                 :v-adjust herdr-layout-side-window-icon-v-adjust))
       ((fboundp 'nerd-icons-mdicon)
        (funcall 'nerd-icons-mdicon
                 (pcase name
                   ('fold-open "nf-md-chevron_down")
                   ('fold-closed "nf-md-chevron_right")
                   ('tab "nf-md-tab")
                   ('terminal "nf-md-console")
                   ('mod "nf-md-puzzle")
                   ('agent "nf-md-robot")
                   ('dot "nf-md-circle")
                   ('dot-outline "nf-md-circle_outline")
                   ('settings "nf-md-cog")
                   ('new "nf-md-plus")
                   ('divider "nf-md-minus"))
                 :height herdr-layout-side-window-icon-height
                 :v-adjust herdr-layout-side-window-icon-v-adjust))))))

(defun herdr-layout-side-window-default-icon (name)
  "Return the plain-text icon for NAME."
  (or (cdr (assq name herdr-layout-side-window-icons))
      ""))

(defun herdr-layout-side-window-icon (name)
  "Return the icon string for NAME using the configured icon style."
  (if (null name)
      ""
    (let ((function herdr-layout-side-window-icon-function))
      (cond
     ((functionp function) (funcall function name))
     ((eq herdr-layout-side-window-icon-style 'text)
      (herdr-layout-side-window-default-icon name))
     ((eq herdr-layout-side-window-icon-style 'nerd-icons)
      (or (herdr-layout-side-window--nerd-icon name)
          (herdr-layout-side-window-default-icon name)))
       ((and (eq herdr-layout-side-window-icon-style 'auto)
             (herdr-layout-side-window-nerd-icons-available-p))
        (or (herdr-layout-side-window--nerd-icon name)
            (herdr-layout-side-window-default-icon name)))
       (t (herdr-layout-side-window-default-icon name))))))

;;;; Buffer-local UI state

(defvar-local herdr-layout-side-window--model nil
  "The model currently rendered in this Side Window buffer.")

(defvar-local herdr-layout-side-window--expanded nil
  "Hash table of explicit fold overrides keyed by Space or Tab key.
A value of t expands, nil collapses.  Missing keys use the current entity.")

(defconst herdr-layout-side-window--unset
  (make-symbol "herdr-side-window-unset")
  "Sentinel distinguishing an absent fold override from an explicit nil.")

(defvar herdr-layout-side-window--seen-turns
  (make-hash-table :test #'equal)
  "Terminal key to the Agent turn the person has seen.
Used to distinguish a finished task (done) from an idle Agent without
introducing a second source of Core status.")

(defvar herdr-layout-side-window--seen-done-turns
  (make-hash-table :test #'equal)
  "Terminal key to the Agent turn whose done state was seen.")

(defvar herdr-layout-side-window--known-agent-turns
  (make-hash-table :test #'equal)
  "Latest Agent turn seen for each Terminal key.")

(defvar herdr-layout-side-window--busy-agent-turns
  (make-hash-table :test #'equal)
  "Terminal key to the turn in which the Agent was last busy.")


(defvar herdr-layout-side-window--compact nil
  "Non-nil when secondary Side Window rows are hidden.")

(defvar herdr-layout-side-window--guides t
  "Non-nil when tree guide lines are drawn.")

(defvar-local herdr-layout-side-window--preferred-top-height nil
  "Preferred height of the Spaces zone, when the user dragged the divider.")

;;;; Width and text helpers

(defun herdr-layout-side-window--display-width (buffer)
  "Return a usable text width for BUFFER."
  (let ((window (get-buffer-window buffer t)))
    (max 12
         (if (window-live-p window)
             (window-body-width window)
           herdr-layout-side-window-width))))

(defun herdr-layout-side-window--segments-width (segments)
  "Return the display width of SEGMENTS."
  (let ((width 0))
    (dolist (segment segments)
      (setq width (+ width (string-width (car segment)))))
    width))

(defun herdr-layout-side-window--truncate-segments (segments width)
  "Return SEGMENTS truncated to WIDTH with an ellipsis."
  (let ((remaining (max 0 width))
        result
        truncated)
    (dolist (segment segments)
      (unless truncated
        (let* ((text (car segment))
               (face (cdr segment))
               (text-width (string-width text)))
          (cond
           ((<= text-width remaining)
            (push (cons text face) result)
            (setq remaining (- remaining text-width)))
           (t
            (when (> remaining 0)
              (push (cons (truncate-string-to-width
                           text remaining nil nil "…")
                          face)
                    result))
            (setq truncated t))))))
    (nreverse result)))

(defun herdr-layout-side-window--insert-segments (segments &optional base-face)
  "Insert SEGMENTS, combining each face with BASE-FACE."
  (dolist (segment segments)
    (let* ((text (car segment))
           (face (cdr segment))
           (face (cond
                  ((and base-face face) (list base-face face))
                  (base-face base-face)
                  (t face))))
      (when (and (stringp text) (not (string-empty-p text)))
        (let ((start (point)))
          (insert text)
          (when face
            (add-face-text-property start (point) face)))))))

(defun herdr-layout-side-window--put-property
    (start end property value)
  "Put PROPERTY VALUE between START and END when the range is non-empty."
  (when (< start end)
    (put-text-property start end property value)))

(defun herdr-layout-side-window--put-hit (start end hit)
  "Put the validated canonical HIT between START and END."
  (herdr-layout-side-window--put-property
   start end herdr-layout-side-window-hit-property
   (copy-tree hit t)))

(defun herdr-layout-side-window--finish-row
    (start width base-face hit row-p right-segments &optional help-echo)
  "Finish the row started at START.
WIDTH is the whole line width.  BASE-FACE is combined with each segment.
HIT and ROW-P are applied to the whole row.  RIGHT-SEGMENTS is right aligned."
  (let ((right-width
         (herdr-layout-side-window--segments-width right-segments)))
    (let* ((body-end (point))
           (body-width (string-width
                        (buffer-substring-no-properties start body-end)))
           (left-width (max 1 (- width right-width)))
           (padding (max 0 (- left-width body-width)))
           (right-width (min right-width (max 0 (- width 1)))))
      (when (> padding 0)
        (insert (if base-face
                    (propertize (make-string padding ?\s)
                                'face base-face)
                  (make-string padding ?\s))))
      (when right-segments
        (herdr-layout-side-window--insert-segments
         (herdr-layout-side-window--truncate-segments
          right-segments (max 0 right-width))
         base-face))
      (insert "\n")
      (let ((end (1- (point))))
        (add-text-properties
         start end
         (append
          (list 'mouse-face 'herdr-layout-side-window-hover-face)
          (when help-echo
            (list 'help-echo help-echo))))
        (when hit
          (herdr-layout-side-window--put-hit start end hit))
        (when row-p
          (herdr-layout-side-window--put-property
           start end herdr-layout-side-window-row-property t))))))

(defun herdr-layout-side-window--insert-row
    (segments width hit &optional right-segments base-face row-p help-echo)
  "Insert one row.
SEGMENTS is the left side, WIDTH the whole line, HIT the select hit,
RIGHT-SEGMENTS the right-aligned controls and BASE-FACE a row face."
  (let* ((right-width
          (herdr-layout-side-window--segments-width right-segments))
         (left-width (max 1 (- width right-width)))
         (segments
          (herdr-layout-side-window--truncate-segments
           segments left-width))
         (start (point)))
    (herdr-layout-side-window--insert-segments segments base-face)
    (herdr-layout-side-window--finish-row
     start width base-face hit row-p right-segments help-echo)))

(defun herdr-layout-side-window--status-face (group)
  "Return the face for status GROUP."
  (pcase group
    ('working 'herdr-layout-side-window-working-face)
    ('waiting 'herdr-layout-side-window-waiting-face)
    ('done 'herdr-layout-side-window-done-face)
    ('idle 'herdr-layout-side-window-idle-face)
    (_ 'herdr-layout-side-window-muted-face)))

(defun herdr-layout-side-window--space-tile (space)
  "Return a one-letter tile for SPACE."
  (let* ((name (herdr-layout-side-window--display-string
                (plist-get space :name) "?"))
         (letter (upcase (substring name 0 1))))
    (format " %s " letter)))

(defun herdr-layout-side-window--pane-icon (pane)
  "Return the icon name for PANE."
  (pcase (plist-get pane :type)
    ('terminal 'terminal)
    ('mod 'mod)
    ('agent 'agent)
    (_ 'terminal)))

(defun herdr-layout-side-window--agent-time (agent)
  "Return AGENT's compact age string, or nil."
  (herdr-layout-side-window-format-age
   (plist-get agent :status-ms)))

(defun herdr-layout-side-window--guide-segment (guides depth)
  "Return a guide segment for DEPTH when GUIDES is non-nil."
  (if guides
      (list (cons (make-string (max 0 (1- depth)) ?\s) nil)
            (cons "│ " 'herdr-layout-side-window-guide-face))
    (list (cons (make-string depth ?\s) nil))))

;;;; Fold state

(defun herdr-layout-side-window--expanded-map ()
  "Return this buffer's explicit fold override table."
  (or herdr-layout-side-window--expanded
      (setq herdr-layout-side-window--expanded
            (make-hash-table :test #'equal))))

(defun herdr-layout-side-window--explicit-fold (key)
  "Return KEY's explicit fold value, or the unset sentinel."
  (gethash key (herdr-layout-side-window--expanded-map)
           herdr-layout-side-window--unset))

(defun herdr-layout-side-window--space-expanded-p (space)
  "Return non-nil when SPACE is expanded."
  (let ((explicit
         (herdr-layout-side-window--explicit-fold
          (plist-get space :space-key))))
    (if (eq explicit herdr-layout-side-window--unset)
        (and (plist-get space :current) t)
      explicit)))

(defun herdr-layout-side-window--tab-expanded-p (tab space-expanded)
  "Return non-nil when TAB is expanded inside SPACE-EXPANDED."
  (and space-expanded
       (let ((explicit
              (herdr-layout-side-window--explicit-fold
               (plist-get tab :tab-key))))
         (if (eq explicit herdr-layout-side-window--unset)
             (and (plist-get tab :current) t)
           explicit))))

(defun herdr-layout-side-window--space-or-tab (key)
  "Return the model Space or Tab with stable KEY."
  (let ((model herdr-layout-side-window--model))
    (or (herdr-layout-side-window--find-space model key)
        (herdr-layout-side-window--find-tab model key))))

(defun herdr-layout-side-window-toggle-fold (hit)
  "Toggle the fold named by HIT and redraw the Spaces zone."
  (let* ((key (plist-get hit :key))
         (entity (herdr-layout-side-window--space-or-tab key))
         (kind (plist-get entity :kind))
         (space
          (pcase kind
            ('space entity)
            ('tab
             (herdr-layout-side-window--find-space
              herdr-layout-side-window--model
              (plist-get entity :space-key)))))
         (current
          (pcase kind
            ('space (herdr-layout-side-window--space-expanded-p entity))
            ('tab
             (herdr-layout-side-window--tab-expanded-p
              entity
              (and space
                   (herdr-layout-side-window--space-expanded-p space)))))))
    (when entity
      (puthash key (not current)
               (herdr-layout-side-window--expanded-map))
      (herdr-layout-side-window-redraw (current-buffer)))))

;;;; Rendering

(defun herdr-layout-side-window--remember-view (buffer)
  "Return BUFFER's point, hit and window starts for restoration."
  (with-current-buffer buffer
    (list :point (point)
          :hit (herdr-layout-side-window-hit-at-pos (point))
          :starts
          (mapcar
           (lambda (window)
             (cons window (and (window-live-p window)
                               (window-start window))))
           (get-buffer-window-list buffer nil t)))))

(defun herdr-layout-side-window--hit-equal-p (left right)
  "Return non-nil when hits LEFT and RIGHT name the same entity action."
  (and left right
       (eq (plist-get left :kind) (plist-get right :kind))
       (equal (plist-get left :key) (plist-get right :key))
       (eq (plist-get left :action) (plist-get right :action))))

(defun herdr-layout-side-window--find-hit-position (hit)
  "Return the first position carrying a hit equal to HIT."
  (let ((position (point-min))
        found)
    (while (and (< position (point-max)) (not found))
      (when (herdr-layout-side-window--hit-equal-p
             hit (herdr-layout-side-window-hit-at-pos position))
        (setq found position))
      (setq position (1+ position)))
    found))

(defun herdr-layout-side-window--restore-view (state)
  "Restore the point, hit and window starts in STATE."
  (let ((target (plist-get state :hit))
        (position nil))
    (when target
      (setq position (herdr-layout-side-window--find-hit-position target)))
    (goto-char
     (or position
         (min (max 1 (plist-get state :point)) (point-max))))
    (dolist (entry (plist-get state :starts))
      (let ((window (car entry))
            (start (cdr entry)))
        (when (and (window-live-p window)
                   (eq (window-buffer window) (current-buffer))
                   (integerp start)
                   (<= start (point-max)))
          (set-window-start window start))))))

(defun herdr-layout-side-window--insert-header
    (title count action icon)
  "Insert a section header TITLE with COUNT and ACTION button ICON."
  (let* ((width (herdr-layout-side-window--display-width
                 (current-buffer)))
         (icon-text (and action
                         (herdr-layout-side-window-icon icon)))
         (left (list (cons title 'herdr-layout-side-window-title-face)))
         (right (append
                 (list (cons (format "%d " count)
                             'herdr-layout-side-window-muted-face))
                 (when action
                   (list (cons (format " %s " icon-text)
                               'herdr-layout-side-window-button-face)))))
         (start (point)))
    (herdr-layout-side-window--insert-row
     left width nil right nil nil)
    (when (and action (not (string-empty-p icon-text)))
      (let ((end (1- (point)))
            (button-start nil))
        (save-excursion
          (goto-char end)
          (when (search-backward icon-text start t)
            (setq button-start (match-beginning 0))))
        (when button-start
          (herdr-layout-side-window--put-hit
           button-start end action))))))

(defun herdr-layout-side-window--remember-current-space-fold (space)
  "Persist SPACE's current expansion before it stops being current."
  (let ((key (plist-get space :space-key)))
    (when (and key
               (plist-get space :current)
               (eq (herdr-layout-side-window--explicit-fold key)
                   herdr-layout-side-window--unset))
      (puthash (copy-tree key t) t
               (herdr-layout-side-window--expanded-map)))))

(defun herdr-layout-side-window--insert-space (space width)
  "Insert SPACE using WIDTH.
The name and path share one row; the path truncates before the name and
the right-aligned + keeps a fixed slot."
  (herdr-layout-side-window--remember-current-space-fold space)
  (let* ((expanded (herdr-layout-side-window--space-expanded-p space))
         (hit (herdr-layout-side-window--space-hit space))
         (fold-hit (herdr-layout-side-window--space-hit
                    space 'space-toggle))
         (base-face (and (plist-get space :current)
                         'herdr-layout-side-window-space-current-face))
         (fold-icon (herdr-layout-side-window-icon
                     (if expanded 'fold-open 'fold-closed)))
         (tile (herdr-layout-side-window--space-tile space))
         (folder (plist-get space :folder))
         (segments
          (append
           (list (cons fold-icon
                       '(herdr-layout-side-window-muted-face
                         herdr-layout-side-window-icon-face))
                 (cons tile 'herdr-layout-side-window-space-tile-face)
                 (cons " " nil)
                 (cons (plist-get space :name)
                       'herdr-layout-side-window-space-name-face))
           (when (and (stringp folder) (not (string-empty-p folder)))
             (list (cons "  " nil)
                   (cons folder
                         'herdr-layout-side-window-muted-face)))))
         (right (and (> width 16)
                     (list
                      (cons (format " %s "
                                    (herdr-layout-side-window-icon 'new))
                            'herdr-layout-side-window-space-action-face))))
         (button (and (> width 16)
                      (herdr-layout-side-window--action-hit
                       'tab-new
                       :space-key (copy-tree
                                   (plist-get space :space-key) t))))
         (start (point))
         (fold-start start)
         (fold-stop (+ start (length fold-icon))))
    (herdr-layout-side-window--insert-row
     segments width hit right base-face t
     (and (stringp folder) (not (string-empty-p folder)) folder))
    (herdr-layout-side-window--put-hit fold-start fold-stop fold-hit)
    (when button
      (let ((end (1- (point))))
        (save-excursion
          (goto-char end)
          (when (search-backward
                 (herdr-layout-side-window-icon 'new) start t)
            (herdr-layout-side-window--put-hit
             (match-beginning 0) end button)))))
    (when expanded
      (dolist (tab (plist-get space :tabs))
        (herdr-layout-side-window--insert-tab tab width))
      (when (null (plist-get space :tabs))
        (herdr-layout-side-window--insert-row
         (append
          (herdr-layout-side-window--guide-segment
           herdr-layout-side-window--guides 2)
          (list (cons "(no tabs)"
                      'herdr-layout-side-window-muted-face)))
         width nil nil nil nil)))))

(defun herdr-layout-side-window--insert-tab (tab width)
  "Insert TAB using WIDTH."
  (let* ((space
          (herdr-layout-side-window--find-space
           herdr-layout-side-window--model
           (plist-get tab :space-key)))
         (space-expanded
          (and space
               (herdr-layout-side-window--space-expanded-p space)))
         (_
          (when (and (plist-get tab :current)
                     (eq (herdr-layout-side-window--explicit-fold
                          (plist-get tab :tab-key))
                         herdr-layout-side-window--unset))
            (puthash (copy-tree (plist-get tab :tab-key) t) t
                     (herdr-layout-side-window--expanded-map))))
         (expanded
          (herdr-layout-side-window--tab-expanded-p
           tab space-expanded))
         (hit (herdr-layout-side-window--tab-hit tab))
         (fold-hit (herdr-layout-side-window--tab-hit tab 'tab-toggle))
         (fold-icon (herdr-layout-side-window-icon
                     (if expanded 'fold-open 'fold-closed)))
         (guide
          (herdr-layout-side-window--guide-segment
           herdr-layout-side-window--guides 2))
         (guide-width
          (herdr-layout-side-window--segments-width guide))
         (segments
          (append
           guide
           (list
            (cons fold-icon
                  '(herdr-layout-side-window-muted-face
                    herdr-layout-side-window-icon-face))
            (cons (format " %s " (herdr-layout-side-window-icon 'tab))
                  '(herdr-layout-side-window-muted-face
                    herdr-layout-side-window-icon-face))
            (cons (plist-get tab :name)
                  (if (plist-get tab :current)
                      'herdr-layout-side-window-tab-current-face
                    nil)))))
         (start (point))
         (fold-start (+ start guide-width))
         (fold-stop (+ fold-start (length fold-icon))))
    (herdr-layout-side-window--insert-row
     segments width hit nil nil t)
    (herdr-layout-side-window--put-hit fold-start fold-stop fold-hit)
    (when expanded
      (dolist (pane (plist-get tab :panes))
        (herdr-layout-side-window--insert-pane pane tab width))
      (when (and (null (plist-get tab :panes))
                 (null (plist-get tab :agents)))
        (herdr-layout-side-window--insert-row
         (append
          (herdr-layout-side-window--guide-segment
           herdr-layout-side-window--guides 4)
          (list (cons "(no panes)"
                      'herdr-layout-side-window-muted-face)))
         width nil nil nil nil)))))

(defun herdr-layout-side-window--insert-pane (pane tab width)
  "Insert PANE in TAB using WIDTH."
  (let* ((agent (cl-find-if
                 (lambda (candidate)
                   (equal (plist-get candidate :pane-key)
                          (plist-get pane :pane-key)))
                 (plist-get tab :agents)))
         (status-face
          (and agent
               (herdr-layout-side-window--status-face
                (plist-get agent :status-group))))
         (right (when agent
                  (list
                   (cons (format " %s " (herdr-layout-side-window-icon 'dot))
                         (append (list status-face)
                                 '(herdr-layout-side-window-icon-face))))))
         (base-face (and (plist-get pane :focused)
                         'herdr-layout-side-window-selected-face))
         (label (or (plist-get pane :title)
                    (and agent (plist-get agent :title))
                    (plist-get pane :label))))
    (herdr-layout-side-window--insert-row
     (append
      (herdr-layout-side-window--guide-segment
       herdr-layout-side-window--guides 4)
      (list
       (cons (format "%s "
                     (herdr-layout-side-window-icon
                      (if agent 'agent 'terminal)))
             '(herdr-layout-side-window-muted-face
               herdr-layout-side-window-icon-face))
       (cons label
             (and (plist-get pane :focused)
                  'herdr-layout-side-window-tab-current-face))))
     width
     (herdr-layout-side-window--pane-hit pane)
     right base-face t)))

(defun herdr-layout-side-window--insert-spaces (model width)
  "Insert MODEL's Spaces tree using WIDTH."
  (herdr-layout-side-window--insert-header
   "Spaces" (or (plist-get model :space-count) 0)
   (herdr-layout-side-window--action-hit 'space-new)
   'new)
  (dolist (space (plist-get model :spaces))
    (herdr-layout-side-window--insert-space space width)))

(defun herdr-layout-side-window--insert-agent (agent width &optional title-only)
  "Insert AGENT using WIDTH, omitting details when TITLE-ONLY."
  (let* ((group (plist-get agent :status-group))
         (status-face (herdr-layout-side-window--status-face group))
         (base-face (and (plist-get agent :focused)
                         'herdr-layout-side-window-selected-face))
         (time (herdr-layout-side-window--agent-time agent))
         (right (and time
                     (list (cons (format "%s " time)
                                 'herdr-layout-side-window-muted-face))))
         (segments
          (append
           (list (cons "  " nil)
                 (cons (format "%s "
                               (herdr-layout-side-window-icon 'dot))
                       (append (list status-face)
                               '(herdr-layout-side-window-icon-face)))
                 (cons (if (equal (herdr-layout-side-window--agent-word agent) "error")
                           (concat "Error: " (plist-get agent :title))
                         (plist-get agent :title))
                       (and (plist-get agent :focused)
                            'herdr-layout-side-window-tab-current-face)))))
         )
    (herdr-layout-side-window--insert-row
     segments width (herdr-layout-side-window--agent-hit agent)
     right base-face t)
    (unless (or title-only herdr-layout-side-window--compact (<= width 22))
      (let ((detail
             (concat
              (or (plist-get agent :space-name) "?")
              " / "
              (or (plist-get agent :tab-name) "?")
              (let ((status (or (plist-get agent :status-label)
                                (plist-get agent :status))))
                (if (and (stringp status)
                         (not (string-empty-p status)))
                    (concat " · " status)
                  "")))))
        (herdr-layout-side-window--insert-row
         (append
          (list (cons "     " nil))
          (list (cons detail
                      'herdr-layout-side-window-muted-face)))
         width
         (herdr-layout-side-window--agent-hit agent)
         nil base-face nil)))))

(defun herdr-layout-side-window--insert-group-header (group width)
  "Insert GROUP header using WIDTH."
  (let* ((status-face
          (herdr-layout-side-window--status-face
           (plist-get group :key)))
         (segments
          (list
           (cons (format " %s "
                         (herdr-layout-side-window-icon 'dot))
                 (append (list status-face)
                         '(herdr-layout-side-window-icon-face)))
           (cons (upcase (plist-get group :label))
                 status-face)
           (cons (format "  %d"
                         (length (plist-get group :agents)))
                 'herdr-layout-side-window-muted-face))))
    (let ((start (point)))
      (herdr-layout-side-window--insert-row
       segments width nil nil nil nil)
      (put-text-property start (1+ start) 'herdr-agent-group
                         (herdr-layout-side-window--group-id group)))))

(defun herdr-layout-side-window--group-id (group)
  "Identify a GROUP header by its display key and count."
  (cons (plist-get group :key) (length (plist-get group :agents))))

(defun herdr-layout-side-window--agent-word (agent)
  "Return AGENT's reported status word, lowercased, or nil."
  (let ((word (or (plist-get agent :status-word)
                  (plist-get agent :status))))
    (cond
     ((stringp word) (downcase word))
     ((symbolp word) (downcase (symbol-name word)))
     (t nil))))

(defun herdr-layout-side-window--effective-agent (agent)
  "Return AGENT with done/idle derived from its turn and seen state.
Core reports `working', `blocked'/`error', `idle' and sometimes `done'.
A turn that finished while the person had not seen it is displayed as
Done; it becomes Idle when that turn is marked seen."
  (let* ((agent (copy-tree agent t))
         (key (plist-get agent :key))
         (turn (plist-get agent :turn))
         (word (herdr-layout-side-window--agent-word agent))
         (seen-turn (and key (gethash key
                                      herdr-layout-side-window--seen-turns)))
         (seen-done (and key
                         (gethash
                          key
                          herdr-layout-side-window--seen-done-turns)))
         (group (plist-get agent :status-group)))
    (when (and key (integerp turn))
      (puthash (copy-tree key t) turn
               herdr-layout-side-window--known-agent-turns)
      ;; A newly observed Agent starts with its current turn seen, matching
      ;; Herdr's default `seen = true' for an Agent whose completion was not
      ;; observed by this client.
      (unless seen-turn
        (puthash (copy-tree key t) turn
                 herdr-layout-side-window--seen-turns)
        (setq seen-turn turn))
      (cond
       ((member word '("working" "blocked" "error" "waiting"))
        (puthash (copy-tree key t) turn
                 herdr-layout-side-window--busy-agent-turns)
        (puthash (copy-tree key t) turn
                 herdr-layout-side-window--seen-turns)
        (remhash key herdr-layout-side-window--seen-done-turns)
        (setq group (herdr-layout-side-window--status-group word)))
       ((member word '("idle" "done"))
        (let ((busy
               (gethash key
                        herdr-layout-side-window--busy-agent-turns)))
          ;; Rendering a completion does not acknowledge it.  Keep the
          ;; busy turn until seen, including across title-only patches.
          (cond
           ((eql seen-done turn)
            (setq group
                  (herdr-layout-side-window--status-group "idle")))
           ((or (eql busy turn)
                (> turn (or seen-turn 0))
                (equal word "done"))
            (setq group
                  (herdr-layout-side-window--status-group "done")))
           (t
            (setq group
                  (herdr-layout-side-window--status-group "idle"))))))))
    (plist-put
     (plist-put agent :status-group (plist-get group :key))
     :status-label (plist-get group :label))))

(defun herdr-layout-side-window--display-agents (agents)
  "Return AGENTS with effective done/idle status for display."
  (mapcar #'herdr-layout-side-window--effective-agent agents))

(defun herdr-layout-side-window--mark-agent-seen (terminal-key
                                                  &optional turn)
  "Record TERMINAL-KEY's TERMINAL turn as seen and redraw Agents buffers."
  (when (herdr-layout-side-window--terminal-key-p terminal-key)
    (let ((turn (or turn
                    (gethash terminal-key
                             herdr-layout-side-window--known-agent-turns)
                    0)))
      (puthash (copy-tree terminal-key t)
               turn
               herdr-layout-side-window--seen-turns)
      (puthash (copy-tree terminal-key t)
               turn
               herdr-layout-side-window--seen-done-turns)
      (when (eql turn (gethash terminal-key herdr-layout-side-window--busy-agent-turns))
        (remhash terminal-key herdr-layout-side-window--busy-agent-turns)))
    (dolist (buffer (herdr-layout-side-window--side-buffers))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'alita-herdr-sidebar-mode)
                   (eq (herdr-layout-side-window-current-region buffer)
                       'agents))
          (herdr-layout-side-window-redraw buffer))))))

(defun herdr-layout-side-window--insert-agents (model width)
  "Insert MODEL's current Agents zone using WIDTH."
  (let ((agents (plist-get model :agents)))
    (herdr-layout-side-window--insert-header
     "Agents" (length agents) nil nil)
    (let ((groups
           (herdr-layout-side-window-agent-groups
            (herdr-layout-side-window--display-agents agents))))
      (if (null groups)
          (herdr-layout-side-window--insert-row
           (list (cons "  (no agents)"
                       'herdr-layout-side-window-muted-face))
           width nil nil nil nil)
        (dolist (group groups)
          (herdr-layout-side-window--insert-group-header group width)
          (dolist (agent (plist-get group :agents))
            (herdr-layout-side-window--insert-agent agent width)))))))

(defun herdr-layout-side-window--insert-settings (width)
  "Insert the settings footer row using WIDTH."
  (herdr-layout-side-window--insert-row
   (list
    (cons (format "%s " (herdr-layout-side-window-icon 'settings))
          '(herdr-layout-side-window-muted-face
            herdr-layout-side-window-icon-face))
    (cons "Settings"
          'herdr-layout-side-window-title-face))
   width
   (herdr-layout-side-window--action-hit 'settings)
   (and herdr-layout-side-window--compact
        (list (cons "compact "
                    'herdr-layout-side-window-muted-face)))
   nil nil))

;;;; Public renderers

(defun herdr-layout-side-window--update-groups (model key width)
  "Move KEY in MODEL's Agents zone, retaining other rows at WIDTH."
  (let* ((agents (plist-get model :agents))
         (old (plist-get herdr-layout-side-window--model :agents))
         (groups (herdr-layout-side-window-agent-groups
                  (herdr-layout-side-window--display-agents agents)))
         (headers (mapcar #'herdr-layout-side-window--group-id groups)))
    (goto-char (point-min))
    (if (= (length old) (length agents))
        (forward-line 1)
      (delete-region (point) (line-beginning-position 2))
      (herdr-layout-side-window--insert-header "Agents" (length agents) nil nil))
    ;; Remove only the old entry (including its optional detail), obsolete
    ;; group counts and the empty-list placeholder.
    (while (< (point) (point-max))
      (let ((hit (herdr-layout-side-window-hit-at-pos (point))))
        (if (if hit
                (equal key (plist-get hit :key))
              (not (member (get-text-property (point) 'herdr-agent-group)
                           headers)))
            (delete-region (point) (line-beginning-position 2))
          (forward-line 1))))
    (goto-char (point-min))
    (forward-line 1)
    (if (null groups)
        (herdr-layout-side-window--insert-row
         (list (cons "  (no agents)" 'herdr-layout-side-window-muted-face))
         width nil nil nil nil)
      (dolist (group groups)
        (if (equal (get-text-property (point) 'herdr-agent-group)
                   (herdr-layout-side-window--group-id group))
            (forward-line 1)
          (herdr-layout-side-window--insert-group-header group width))
        (dolist (agent (plist-get group :agents))
          (if (equal key (plist-get agent :key))
              (herdr-layout-side-window--insert-agent agent width)
            (while (and (< (point) (point-max))
                        (equal (plist-get agent :key)
                               (plist-get (herdr-layout-side-window-hit-at-pos
                                           (point)) :key)))
              (forward-line 1))))))))

(defun herdr-layout-side-window--patch-titles (payload)
  "Apply title PAYLOAD to this buffer's private display model."
  (let* ((model herdr-layout-side-window--model)
         (key (plist-get payload :terminal-key))
         (title (herdr-layout-side-window--display-string
                 (plist-get payload :title) "Untitled Agent")))
    ;; Full renders copy the model, so its Agent lists may not share cells.
    (cl-labels ((update-agents (entry)
                  (when-let* ((agent (herdr-layout-side-window--find-agent
                                      entry key)))
                    (setf (plist-get agent :title) title))))
      (update-agents model)
      (dolist (space (plist-get model :spaces))
        (update-agents space)
        (dolist (tab (plist-get space :tabs))
          (update-agents tab))))
    (dolist (source (plist-get payload :panes))
      (let* ((id (plist-get source :pane-key))
             (pane (herdr-layout-side-window--find-pane model id)))
        (when pane
          (let ((updated (herdr-layout-side-window--build-pane
                          (plist-get id :machine-id) (plist-get id :space-id)
                          (plist-get id :tab-id) source
                          (plist-get model :active-pane-key))))
            (setf (plist-get pane :title) (plist-get updated :title)
                  (plist-get pane :label) (plist-get updated :label))))))
    model))

(defun herdr-layout-side-window--patch-rows (model key width)
  "Redraw visible Pane or Agent title rows for KEY in MODEL at WIDTH."
  (goto-char (point-min))
  (while (< (point) (point-max))
    (let* ((hit (get-text-property (point) herdr-layout-side-window-hit-property))
           (pane (and (eq (plist-get hit :kind) 'pane)
                      (herdr-layout-side-window--find-pane
                       model (plist-get hit :key)))))
      (cond
       ((equal key (plist-get pane :terminal-key))
        (delete-region (point) (line-beginning-position 2))
        (herdr-layout-side-window--insert-pane
         pane (herdr-layout-side-window--find-tab
               model (plist-get pane :tab-key)) width))
       ((and (eq (plist-get hit :kind) 'agent)
             (equal key (plist-get hit :key))
             (get-text-property (point) herdr-layout-side-window-row-property))
        (delete-region (point) (line-beginning-position 2))
        (herdr-layout-side-window--insert-agent
         (herdr-layout-side-window--effective-agent
          (herdr-layout-side-window--find-agent model key))
         width t))
       (t (forward-line 1))))))

(defun herdr-layout-side-window-update-terminal (spaces agents payload model)
  "Patch SPACES and AGENTS from PAYLOAD.  MODEL is nil for titles."
  (dolist (buffer (list spaces agents))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((inhibit-read-only t)
              (key (plist-get payload :terminal-key))
              (width (herdr-layout-side-window--display-width buffer))
              (view (herdr-layout-side-window--remember-view buffer)))
          (if (and model (eq buffer agents))
              (herdr-layout-side-window--update-groups model key width)
            (herdr-layout-side-window--patch-rows
             (or model (herdr-layout-side-window--patch-titles payload))
             key width))
          (when model
            (setq-local herdr-layout-side-window--model model))
          (herdr-layout-side-window--restore-view view))))))

(defun herdr-layout-side-window-render-all-spaces (buffer model)
  "Render the all-Space MODEL into BUFFER as read-only Side Window text.
Only BUFFER is erased and redrawn; no window is selected, created or
deleted, and no other buffer's point is changed.  MODEL must be the plist
returned by `herdr-layout-side-window-model' or
`herdr-layout-side-window-projection-model'."
  (unless (buffer-live-p buffer)
    (user-error
     "Cannot render Herdr Side Window into a dead buffer"))
  (let ((state (herdr-layout-side-window--remember-view buffer))
        (dispatch
         (buffer-local-value
          'herdr-layout-side-window-dispatch-function buffer))
        (refresh
         (buffer-local-value
          'herdr-layout-side-window-refresh-function buffer)))
    (with-current-buffer buffer
      (herdr-layout-side-window-set-region 'spaces buffer)
      (unless (derived-mode-p 'alita-herdr-sidebar-mode)
        (alita-herdr-sidebar-mode))
      (herdr-layout-side-window--apply-region))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (width (herdr-layout-side-window--display-width buffer)))
        (widen)
        (erase-buffer)
        (setq-local herdr-layout-side-window--model
                    (copy-tree model t))
        (herdr-layout-side-window--insert-spaces model width)
        (setq buffer-read-only t))
      (herdr-layout-side-window--restore-view state)
      (when dispatch
        (setq-local herdr-layout-side-window-dispatch-function
                    dispatch)
        (setq-local herdr-layout-side-window-refresh-function
                    refresh)))
    buffer))

(defun herdr-layout-side-window-render-agents (buffer model)
  "Render MODEL's Agents into BUFFER as the independent lower zone."
  (unless (buffer-live-p buffer)
    (user-error
     "Cannot render Herdr Side Agents into a dead buffer"))
  (let ((state (herdr-layout-side-window--remember-view buffer))
        (dispatch
         (buffer-local-value
          'herdr-layout-side-window-dispatch-function buffer))
        (refresh
         (buffer-local-value
          'herdr-layout-side-window-refresh-function buffer)))
    (with-current-buffer buffer
      (herdr-layout-side-window-set-region 'agents buffer)
      (unless (derived-mode-p 'alita-herdr-sidebar-mode)
        (alita-herdr-sidebar-mode))
      (herdr-layout-side-window--apply-region))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (width (herdr-layout-side-window--display-width buffer)))
        (widen)
        (erase-buffer)
        (setq-local herdr-layout-side-window--model
                    (copy-tree model t))
        (herdr-layout-side-window--insert-agents model width)
        (setq buffer-read-only t))
      (herdr-layout-side-window--restore-view state)
      (when dispatch
        (setq-local herdr-layout-side-window-dispatch-function
                    dispatch)
        (setq-local herdr-layout-side-window-refresh-function
                    refresh)))
    buffer))

(defun herdr-layout-side-window-render-settings (buffer)
  "Render the fixed settings footer into BUFFER."
  (unless (buffer-live-p buffer)
    (user-error
     "Cannot render Herdr Side settings into a dead buffer"))
  (with-current-buffer buffer
    (herdr-layout-side-window-set-region 'settings buffer)
    (unless (derived-mode-p 'alita-herdr-sidebar-mode)
      (alita-herdr-sidebar-mode))
    (herdr-layout-side-window--apply-region)
    (let ((inhibit-read-only t)
          (point-before (point))
          (width (herdr-layout-side-window--display-width buffer)))
      (widen)
      (erase-buffer)
      (herdr-layout-side-window--insert-settings width)
      (setq buffer-read-only t)
      (goto-char (min point-before (point-max))))
    buffer))

(defun herdr-layout-side-window-redraw (buffer)
  "Redraw BUFFER from its stored model and local UI state."
  (with-current-buffer buffer
    (when (derived-mode-p 'alita-herdr-sidebar-mode)
      (pcase (herdr-layout-side-window-current-region buffer)
        ('spaces
         (herdr-layout-side-window-render-all-spaces
          buffer herdr-layout-side-window--model))
        ('agents
         (herdr-layout-side-window-render-agents
          buffer herdr-layout-side-window--model))
        ('settings
         (herdr-layout-side-window-render-settings buffer)))))
  buffer)

(provide 'herdr-layout-side-window-render)
;;; herdr-layout-side-window-render.el ends here
