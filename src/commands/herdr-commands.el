;;; herdr-commands.el --- Herdr user command boundary -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Commands turn explicit user intent into validated command submissions or
;; pure typed effect descriptors.  This layer owns no Session, Layout, terminal,
;; Runtime or App state, and never invokes their business functions.

;;; Code:

(require 'cl-lib)

(define-error 'herdr-commands-error "Herdr command contract error")
(define-error 'herdr-commands-unconfigured
  "Herdr command submission port is not configured"
  'herdr-commands-error)
(define-error 'herdr-commands-unknown-command
  "Command is not registered"
  'herdr-commands-error)
(define-error 'herdr-commands-invalid-argument
  "Invalid Herdr command argument"
  'herdr-commands-error)
(define-error 'herdr-commands-invalid-context
  "Invalid Herdr command context"
  'herdr-commands-error)
(define-error 'herdr-commands-no-candidates
  "No Herdr terminal candidates are available"
  'herdr-commands-error)
(define-error 'herdr-commands-not-found
  "No supported file or link was found at point"
  'herdr-commands-error)

(defvar herdr-commands-submit-function nil
  "Composition-root port used by commands to submit command intent.

The function receives (COMMAND ARGUMENTS CORRELATION-ID CONTEXT).")

(defvar herdr-commands-terminal-candidates-function nil
  "Read-only function returning registered terminal identifiers.

The function must return a list or vector.  It may inspect an owning layer's
state behind that layer's public read port, but Commands never does so itself.")

(defvar herdr-commands-space-candidates-function nil
  "Read-only function returning `(LABEL . SPACE-KEY)' candidates.")

(defvar herdr-commands-tab-candidates-function nil
  "Read-only function returning `(LABEL . TAB-KEY)' candidates.")

(defvar herdr-commands-agent-candidates-function nil
  "Read-only function returning `(LABEL . TERMINAL-KEY)' candidates.")

(defvar herdr-commands-completing-read-function #'completing-read
  "Completion function used only when more than one terminal is available.")

(defvar herdr-commands-read-string-function #'read-string
  "Function used by registered commands to prompt for free-form names.")

(defconst herdr-commands-effect-handler-ids
  '(commands/toggle-tree
    commands/follow-tree
    commands/pin-tree
    commands/select-terminal
    commands/open-file
    commands/enable-layout-mode
    commands/disable-layout-mode
    commands/space-new
    commands/tab-new
    commands/space-rename
    commands/tab-rename
    commands/space-close
    commands/space-select
    commands/space-next
    commands/space-prev
    commands/tab-select
    commands/focus-agent
    commands/side-window-toggle
    commands/pane-split
    commands/pane-close)
  "Local effect handler identifiers publicly registered by Commands.")

(defun herdr-commands--plist-p (value)
  "Return non-nil when VALUE is a proper keyword property list."
  (let ((tail value)
        (seen nil)
        (valid t))
    (while (and valid tail)
      (if (not (and (consp tail)
                    (keywordp (car tail))
                    (consp (cdr tail))
                    (not (memq (car tail) seen))))
          (setq valid nil)
        (push (car tail) seen)
        (setq tail (cddr tail))))
    (and valid (null tail))))

(defun herdr-commands--contains-function-p (value)
  "Return non-nil when VALUE contains a function designator."
  (cond
   ((functionp value) t)
   ((consp value)
    (or (herdr-commands--contains-function-p (car value))
        (herdr-commands--contains-function-p (cdr value))))
   (t nil)))

(defun herdr-commands--validate-data-plist (value label condition)
  "Validate VALUE as a proper data plist.

LABEL names the value in errors.  CONDITION is a `herdr-commands-*' error."
  (unless (or (null value) (herdr-commands--plist-p value))
    (signal condition
            (list (format "%s must be a proper keyword plist" label)
                  value)))
  (when (herdr-commands--contains-function-p value)
    (signal condition
            (list (format "%s must not contain a function" label)
                  value)))
  value)

(defun herdr-commands--validate-keys (value allowed label condition)
  "Require every key in plist VALUE to occur in ALLOWED.

LABEL and CONDITION are used to construct the command error."
  (let ((tail value))
    (while tail
      (unless (memq (car tail) allowed)
        (signal condition
                (list (format "%s contains an unknown key" label)
                      (car tail) allowed)))
      (setq tail (cddr tail)))))

(defun herdr-commands--terminal-id-p (value)
  "Return non-nil when VALUE is a usable terminal identifier."
  (or (and (stringp value) (> (length value) 0))
      (and (integerp value) (> value 0))
      (and (symbolp value)
           value
           (not (keywordp value))
           (not (eq value t)))))

(defun herdr-commands--key-plist-p (value required-keys)
  "Return non-nil when VALUE contains string REQUIRED-KEYS."
  (and (herdr-commands--plist-p value)
       (cl-every
        (lambda (key)
          (let ((item (plist-get value key)))
            (and (stringp item) (not (string-empty-p item)))))
        required-keys)))

(defun herdr-commands--space-key-p (value)
  "Return non-nil when VALUE is a usable Space key."
  (herdr-commands--key-plist-p value '(:machine-id :space-id)))

(defun herdr-commands--tab-key-p (value)
  "Return non-nil when VALUE is a usable Herdr Tab key."
  (herdr-commands--key-plist-p
   value '(:machine-id :space-id :tab-id)))

(defun herdr-commands--pane-key-p (value)
  "Return non-nil when VALUE is a usable stable Pane key."
  (herdr-commands--key-plist-p
   value '(:machine-id :space-id :tab-id :pane-id)))

(defun herdr-commands--terminal-key-p (value)
  "Return non-nil when VALUE is a usable stable Terminal key."
  (or (herdr-commands--terminal-id-p value)
      (and (listp value)
           (not (null value))
           (not (keywordp (car value))))))

(defun herdr-commands--path-p (value)
  "Return non-nil when VALUE is a non-empty local path string."
  (and (stringp value)
       (> (length value) 0)
       (not (string-match-p "\0" value))
       (not (string-match-p
             "\\`[[:alpha:]][[:alnum:]+.-]*://" value))))

(defun herdr-commands--require-key (plist key label condition)
  "Require KEY in PLIST or signal CONDITION naming LABEL."
  (unless (plist-member plist key)
    (signal condition
            (list (format "%s requires %s" label key) plist))))

(defun herdr-commands--normalize-source (source &optional command)
  "Validate and return command SOURCE for COMMAND."
  (let ((allowed
         (if (eq command 'herdr-open-file-at-point)
             '(tree file markdown)
           '(commands))))
    (unless (and (symbolp source) (memq source allowed))
      (signal 'herdr-commands-invalid-context
              (list "Context :source is not allowed"
                    source allowed)))
    source))

(defun herdr-commands--normalize-intent (command arguments context)
  "Return normalized COMMAND intent for ARGUMENTS and CONTEXT."
  (let* ((entry (herdr-commands-registry-entry command))
         (argument-keys (plist-get entry :argument-keys))
         (context-keys (plist-get entry :context-keys)))
    (herdr-commands--validate-data-plist
     arguments "Command arguments" 'herdr-commands-invalid-argument)
    (herdr-commands--validate-keys
     arguments argument-keys "Command arguments"
     'herdr-commands-invalid-argument)
    (herdr-commands--validate-data-plist
     context "Command context" 'herdr-commands-invalid-context)
    (herdr-commands--validate-keys
     context context-keys "Command context"
     'herdr-commands-invalid-context)
    (pcase command
      ('herdr-select-terminal
       (herdr-commands--require-key
        arguments :terminal-id "herdr-select-terminal"
        'herdr-commands-invalid-argument)
       (unless (herdr-commands--terminal-id-p
                (plist-get arguments :terminal-id))
         (signal 'herdr-commands-invalid-argument
                 (list "Invalid terminal id"
                       (plist-get arguments :terminal-id)))))
      ('herdr-pane-split
       (herdr-commands--require-key
        arguments :direction "herdr-pane-split"
        'herdr-commands-invalid-argument)
       (setq arguments
             (plist-put
              arguments :direction
              (herdr-commands--normalize-split-direction
               (plist-get arguments :direction))))
       (herdr-commands--normalize-pane-key arguments))
      ('herdr-pane-close
       (herdr-commands--normalize-pane-key arguments))
      ('herdr-open-file-at-point
       (herdr-commands--require-key
        arguments :path "herdr-open-file-at-point"
        'herdr-commands-invalid-argument)
       (herdr-commands--require-key
        arguments :kind "herdr-open-file-at-point"
        'herdr-commands-invalid-argument)
       (unless (herdr-commands--path-p (plist-get arguments :path))
         (signal 'herdr-commands-invalid-argument
                 (list "Invalid file path"
                       (plist-get arguments :path))))
       (unless (memq (plist-get arguments :kind) '(file directory))
         (signal 'herdr-commands-invalid-argument
                 (list "Invalid file kind"
                       (plist-get arguments :kind))))
       (herdr-commands--require-key
        context :source "herdr-open-file-at-point"
        'herdr-commands-invalid-context)
       (unless (memq (plist-get context :origin)
                     '(tree path wikilink))
         (signal 'herdr-commands-invalid-context
                 (list "Invalid file source origin"
                       (plist-get context :origin))))))
    (let ((source (or (plist-get context :source) 'commands)))
      (herdr-commands--normalize-source source command)
      (when (and (eq command 'herdr-open-file-at-point)
                 (eq source 'commands))
        (signal 'herdr-commands-invalid-context
                (list "Open-file source cannot be commands" context))))
    (list :command command
          :arguments (copy-tree (or arguments nil))
          :context
          (copy-tree
           (if (and (null context)
                    (not (eq command 'herdr-open-file-at-point)))
               '(:source commands)
             context)))))

(defun herdr-commands-normalize-toggle-file-tree (arguments context)
  "Validate and normalize toggle-file-tree ARGUMENTS and CONTEXT."
  (herdr-commands--normalize-intent
   'herdr-toggle-file-tree arguments context))

(defun herdr-commands-normalize-follow (arguments context)
  "Validate and normalize follow ARGUMENTS and CONTEXT."
  (herdr-commands--normalize-intent 'herdr-follow arguments context))

(defun herdr-commands-normalize-pin (arguments context)
  "Validate and normalize pin ARGUMENTS and CONTEXT."
  (herdr-commands--normalize-intent 'herdr-pin arguments context))

(defun herdr-commands-normalize-select-terminal (arguments context)
  "Validate and normalize select-terminal ARGUMENTS and CONTEXT."
  (herdr-commands--normalize-intent
   'herdr-select-terminal arguments context))

(defun herdr-commands-normalize-open-file-at-point (arguments context)
  "Validate and normalize open-file-at-point ARGUMENTS and CONTEXT."
  (herdr-commands--normalize-intent
   'herdr-open-file-at-point arguments context))

(defun herdr-commands-normalize-enable-layout-mode (arguments context)
  "Validate and normalize enable-layout-mode ARGUMENTS and CONTEXT."
  (herdr-commands--normalize-intent
   'herdr-enable-layout-mode arguments context))

(defun herdr-commands-normalize-disable-layout-mode (arguments context)
  "Validate and normalize disable-layout-mode ARGUMENTS and CONTEXT."
  (herdr-commands--normalize-intent
   'herdr-disable-layout-mode arguments context))

(defun herdr-commands-normalize-space-new (arguments context)
  "Validate and normalize space-new ARGUMENTS and CONTEXT.
Both arguments are optional; the composition root supplies defaults.
Commands reads no Session or Layout state."
  (let ((intent (herdr-commands--normalize-intent
                 'herdr-space-new arguments context)))
    (dolist (key '(:name :folder))
      (let ((value (plist-get (plist-get intent :arguments) key)))
        (when (and value
                   (or (not (stringp value))
                       (string-empty-p value)))
          (signal 'herdr-commands-invalid-argument
                  (list "Invalid space-new argument"
                        key value)))))
    intent))

(defun herdr-commands-normalize-tab-new (arguments context)
  "Validate and normalize tab-new ARGUMENTS and CONTEXT.
`:space-key' targets an existing Space; `:name' and `:folder' are optional."
  (let ((intent
         (herdr-commands--normalize-intent
          'herdr-tab-new arguments context)))
    (let ((arguments (plist-get intent :arguments)))
      (let ((space-key (plist-get arguments :space-key)))
        (when (and space-key
                   (not (herdr-commands--space-key-p space-key)))
          (signal 'herdr-commands-invalid-argument
                  (list "Invalid Space key for tab-new" space-key))))
      (dolist (key '(:name :folder))
        (let ((value (plist-get arguments key)))
          (when (and value
                     (or (not (stringp value))
                         (string-empty-p value)))
            (signal 'herdr-commands-invalid-argument
                    (list "Invalid tab-new argument" key value)))))
      intent)))

(defun herdr-commands-normalize-space-rename (arguments context)
  "Validate and normalize space-rename ARGUMENTS and CONTEXT."
  (let ((intent
         (herdr-commands--normalize-intent
          'herdr-space-rename arguments context)))
    (let ((arguments (plist-get intent :arguments)))
      (unless (herdr-commands--space-key-p
               (plist-get arguments :space-key))
        (signal 'herdr-commands-invalid-argument
                (list "Invalid Space key for space-rename"
                      (plist-get arguments :space-key))))
      (unless (stringp (plist-get arguments :name))
        (signal 'herdr-commands-invalid-argument
                (list "space-rename needs a string name"
                      (plist-get arguments :name))))
      intent)))

(defun herdr-commands-normalize-tab-rename (arguments context)
  "Validate and normalize tab-rename ARGUMENTS and CONTEXT."
  (let ((intent
         (herdr-commands--normalize-intent
          'herdr-tab-rename arguments context)))
    (let ((arguments (plist-get intent :arguments)))
      (unless (herdr-commands--tab-key-p
               (plist-get arguments :tab-key))
        (signal 'herdr-commands-invalid-argument
                (list "Invalid Tab key for tab-rename"
                      (plist-get arguments :tab-key))))
      (unless (stringp (plist-get arguments :name))
        (signal 'herdr-commands-invalid-argument
                (list "tab-rename needs a string name"
                      (plist-get arguments :name))))
      intent)))

(defun herdr-commands-normalize-space-close (arguments context)
  "Validate and normalize space-close ARGUMENTS and CONTEXT."
  (herdr-commands--normalize-intent
   'herdr-space-close arguments context))

(defun herdr-commands-normalize-space-select (arguments context)
  "Validate and normalize space-select ARGUMENTS and CONTEXT."
  (let ((intent
         (herdr-commands--normalize-intent
          'herdr-space-select arguments context)))
    (unless (herdr-commands--space-key-p
             (plist-get (plist-get intent :arguments) :space-key))
      (signal 'herdr-commands-invalid-argument
              (list "Invalid Space key" arguments)))
    intent))

(defun herdr-commands-normalize-space-next (arguments context)
  "Validate and normalize space-next ARGUMENTS and CONTEXT."
  (herdr-commands--normalize-intent
   'herdr-space-next arguments context))

(defun herdr-commands-normalize-space-prev (arguments context)
  "Validate and normalize space-prev ARGUMENTS and CONTEXT."
  (herdr-commands--normalize-intent
   'herdr-space-prev arguments context))

(defun herdr-commands-normalize-tab-select (arguments context)
  "Validate and normalize tab-select ARGUMENTS and CONTEXT."
  (let ((intent
         (herdr-commands--normalize-intent
          'herdr-tab-select arguments context)))
    (unless (herdr-commands--tab-key-p
             (plist-get (plist-get intent :arguments) :tab-key))
      (signal 'herdr-commands-invalid-argument
              (list "Invalid Herdr Tab key" arguments)))
    intent))

(defun herdr-commands-normalize-focus-agent (arguments context)
  "Validate and normalize focus-agent ARGUMENTS and CONTEXT."
  (let ((intent
         (herdr-commands--normalize-intent
          'herdr-focus-agent arguments context)))
    (unless (herdr-commands--terminal-key-p
             (plist-get (plist-get intent :arguments) :terminal-key))
      (signal 'herdr-commands-invalid-argument
              (list "Invalid Agent Terminal key" arguments)))
    intent))

(defun herdr-commands--normalize-pane-key (arguments)
  "Validate optional ARGUMENTS `:pane-key' and return ARGUMENTS."
  (let ((pane-key (plist-get arguments :pane-key)))
    (when (and pane-key
               (not (herdr-commands--pane-key-p pane-key)))
      (signal 'herdr-commands-invalid-argument
              (list "Invalid Pane key" pane-key))))
  arguments)

(defun herdr-commands--normalize-split-direction (value)
  "Return VALUE as an accepted split direction string."
  (let ((direction
         (cond
          ((eq value 'right) "right")
          ((eq value 'down) "down")
          (t value))))
    (unless (member direction '("right" "down"))
      (signal 'herdr-commands-invalid-argument
              (list "Split direction must be right or down" value)))
    direction))

(defun herdr-commands-normalize-pane-split (arguments context)
  "Validate and normalize pane-split ARGUMENTS and CONTEXT."
  (let ((intent
         (herdr-commands--normalize-intent
          'herdr-pane-split arguments context)))
    (let* ((arguments (plist-get intent :arguments))
           (direction (plist-get arguments :direction)))
      (unless direction
        (signal 'herdr-commands-invalid-argument
                (list "pane-split requires :direction" arguments)))
      (setq direction
            (herdr-commands--normalize-split-direction direction))
      (setq arguments
            (plist-put arguments :direction direction))
      (setq arguments (herdr-commands--normalize-pane-key arguments))
      (plist-put intent :arguments arguments))))

(defun herdr-commands-normalize-pane-close (arguments context)
  "Validate and normalize pane-close ARGUMENTS and CONTEXT."
  (let ((intent
         (herdr-commands--normalize-intent
          'herdr-pane-close arguments context)))
    (plist-put
     intent :arguments
     (herdr-commands--normalize-pane-key
      (plist-get intent :arguments)))))

(defun herdr-commands-normalize-side-window-toggle
    (arguments context)
  "Validate and normalize side-window-toggle ARGUMENTS and CONTEXT."
  (herdr-commands--normalize-intent
   'herdr-side-window-toggle arguments context))

(defconst herdr-commands-registry
  '((:command herdr-toggle-file-tree
     :interactive alita-herdr-file-tree-toggle
     :public t
     :normalizer herdr-commands-normalize-toggle-file-tree
     :argument-keys nil
     :context-keys (:source)
     :effect-handler commands/toggle-tree
     :description "Show or hide the Herdr file tree")
    (:command herdr-follow
     :interactive alita-herdr-file-tree-follow
     :public t
     :normalizer herdr-commands-normalize-follow
     :argument-keys nil
     :context-keys (:source)
     :effect-handler commands/follow-tree
     :description "Make the file tree follow the focused terminal")
    (:command herdr-pin
     :interactive alita-herdr-file-tree-pin
     :public t
     :normalizer herdr-commands-normalize-pin
     :argument-keys nil
     :context-keys (:source)
     :effect-handler commands/pin-tree
     :description "Pin the file tree at its current root")
    (:command herdr-select-terminal
     :interactive alita-herdr-select-terminal
     :public t
     :normalizer herdr-commands-normalize-select-terminal
     :argument-keys (:terminal-id)
     :context-keys (:source)
     :effect-handler commands/select-terminal
     :description "Select a Herdr terminal")
    (:command herdr-open-file-at-point
     :interactive alita-herdr-open-file-at-point
     :public t
     :normalizer herdr-commands-normalize-open-file-at-point
     :argument-keys (:path :kind)
     :context-keys (:source :origin)
     :effect-handler commands/open-file
     :description "Open a tree entry, local path or Markdown wikilink")
    (:command herdr-enable-layout-mode
     :interactive herdr-internal-layout-mode-enable
     :public nil
     :normalizer herdr-commands-normalize-enable-layout-mode
     :argument-keys nil
     :context-keys (:source)
     :effect-handler commands/enable-layout-mode
     :description "Enable Layout mode for the selected frame")
    (:command herdr-disable-layout-mode
     :interactive herdr-internal-layout-mode-disable
     :public nil
     :normalizer herdr-commands-normalize-disable-layout-mode
     :argument-keys nil
     :context-keys (:source)
     :effect-handler commands/disable-layout-mode
     :description "Disable Layout mode for the selected frame")
    (:command herdr-space-new
     :interactive alita-herdr-space-new
     :public t
     :normalizer herdr-commands-normalize-space-new
     :argument-keys (:name :folder)
     :context-keys (:source)
     :effect-handler commands/space-new
     :description "Create a new Herdr Space")
    (:command herdr-tab-new
     :interactive alita-herdr-tab-new
     :public t
     :normalizer herdr-commands-normalize-tab-new
     :argument-keys (:space-key :name :folder)
     :context-keys (:source)
     :effect-handler commands/tab-new
     :description "Create a new Herdr Tab with a Terminal in the current Space")
    (:command herdr-space-rename
     :interactive alita-herdr-space-rename
     :public t
     :normalizer herdr-commands-normalize-space-rename
     :argument-keys (:space-key :name)
     :context-keys (:source)
     :effect-handler commands/space-rename
     :description "Rename a Herdr Space")
    (:command herdr-tab-rename
     :interactive alita-herdr-tab-rename
     :public t
     :normalizer herdr-commands-normalize-tab-rename
     :argument-keys (:tab-key :name)
     :context-keys (:source)
     :effect-handler commands/tab-rename
     :description "Rename a Herdr Tab")
    (:command herdr-space-close
     :interactive alita-herdr-space-close
     :public t
     :normalizer herdr-commands-normalize-space-close
     :argument-keys nil
     :context-keys (:source)
     :effect-handler commands/space-close
     :description "Close the current Herdr Space")
    (:command herdr-space-select
     :interactive alita-herdr-space-select
     :public t
     :normalizer herdr-commands-normalize-space-select
     :argument-keys (:space-key)
     :context-keys (:source)
     :effect-handler commands/space-select
     :description "Switch to a Herdr Space")
    (:command herdr-space-next
     :interactive alita-herdr-space-next
     :public t
     :normalizer herdr-commands-normalize-space-next
     :argument-keys nil
     :context-keys (:source)
     :effect-handler commands/space-next
     :description "Switch to the next Herdr Space")
    (:command herdr-space-prev
     :interactive alita-herdr-space-prev
     :public t
     :normalizer herdr-commands-normalize-space-prev
     :argument-keys nil
     :context-keys (:source)
     :effect-handler commands/space-prev
     :description "Switch to the previous Herdr Space")
    (:command herdr-tab-select
     :interactive alita-herdr-tab-select
     :public t
     :normalizer herdr-commands-normalize-tab-select
     :argument-keys (:tab-key)
     :context-keys (:source)
     :effect-handler commands/tab-select
     :description "Switch to a Herdr Tab in the current Space")
    (:command herdr-focus-agent
     :interactive alita-herdr-focus-agent
     :public t
     :normalizer herdr-commands-normalize-focus-agent
     :argument-keys (:terminal-key)
     :context-keys (:source)
     :effect-handler commands/focus-agent
     :description "Locate and focus a Herdr Agent")
    (:command herdr-side-window-toggle
     :interactive alita-herdr-sidebar-toggle
     :public t
     :normalizer herdr-commands-normalize-side-window-toggle
     :argument-keys nil
     :context-keys (:source)
     :effect-handler commands/side-window-toggle
     :description "Show or hide the Herdr Side Window")
    (:command herdr-pane-split
     :interactive alita-herdr-pane-split
     :public t
     :normalizer herdr-commands-normalize-pane-split
     :argument-keys (:direction :pane-key)
     :context-keys (:source)
     :effect-handler commands/pane-split
     :description "Split the focused Herdr Pane")
    (:command herdr-pane-close
     :interactive alita-herdr-pane-close
     :public t
     :normalizer herdr-commands-normalize-pane-close
     :argument-keys (:pane-key)
     :context-keys (:source)
     :effect-handler commands/pane-close
     :description "Close the focused Herdr Pane"))
  "Explicit registry of Herdr business commands.")

(defconst herdr-commands-public-start-stop-specs
  '((alita-herdr-start . "Start Herdr Emacs and connect to Herdr Core")
    (alita-herdr-stop . "Stop Herdr Emacs and restore lifecycle state"))
  "Public lifecycle command specs outside the business registry.")

(defconst herdr-commands-public-tail-specs
  '((alita-herdr-sidebar-focus-spaces
     . "Focus the Spaces zone of the Herdr Side Window")
    (alita-herdr-sidebar-focus-agents
     . "Focus the Agents zone of the Herdr Side Window")
    (alita-herdr-commands
     . "Show public Herdr commands and command port status"))
  "Additional public command specs outside the business registry.")

(defun herdr-commands-public-command-specs ()
  "Return ordered (COMMAND . PURPOSE) specs for the public whitelist."
  (append
   herdr-commands-public-start-stop-specs
   (cl-loop for entry in herdr-commands-registry
            when (plist-get entry :public)
            collect (cons (plist-get entry :interactive)
                          (plist-get entry :description)))
   herdr-commands-public-tail-specs))

(defun herdr-commands-public-command-symbols ()
  "Return the symbols in the public Herdr command whitelist."
  (mapcar #'car (herdr-commands-public-command-specs)))

(defun herdr-commands-public-command-p (symbol)
  "Return non-nil when SYMBOL is on the public Herdr command whitelist."
  (and (symbolp symbol)
       (and (memq symbol (herdr-commands-public-command-symbols)) t)))

(defun herdr-commands--validate-registry ()
  "Validate the static command and effect handler registries."
  (let ((commands nil)
        (handlers nil))
    (unless (listp herdr-commands-registry)
      (error "Command registry must be a list"))
    (dolist (entry herdr-commands-registry)
      (unless (and (listp entry) (herdr-commands--plist-p entry))
        (error "Malformed command registry entry: %S" entry))
      (let ((command (plist-get entry :command))
            (interactive (plist-get entry :interactive))
            (public (plist-get entry :public))
            (normalizer (plist-get entry :normalizer))
            (argument-keys (plist-get entry :argument-keys))
            (context-keys (plist-get entry :context-keys))
            (handler (plist-get entry :effect-handler))
            (description (plist-get entry :description)))
        (unless (and (symbolp command)
                     command
                     (not (keywordp command)))
          (error "Invalid command registry symbol: %S" command))
        (when (memq command commands)
          (error "Duplicate command registry symbol: %S" command))
        (unless (and (symbolp interactive) interactive)
          (error "Invalid interactive registry symbol: %S" interactive))
        (unless (memq public '(t nil))
          (error "Invalid registry :public value: %S" public))
        (unless (string-prefix-p
                 (if public "alita-herdr-" "herdr-internal-")
                 (symbol-name interactive))
          (error "Interactive symbol has the wrong public/internal prefix: %S"
                 interactive))
        (unless (and (symbolp normalizer) normalizer (fboundp normalizer))
          (error "Invalid command normalizer: %S" normalizer))
        (unless (or (null argument-keys)
                    (and (listp argument-keys)
                         (cl-every #'keywordp argument-keys)))
          (error "Invalid argument key list: %S" argument-keys))
        (unless (and (listp context-keys)
                     (cl-every #'keywordp context-keys))
          (error "Invalid context key list: %S" context-keys))
        (unless (memq handler herdr-commands-effect-handler-ids)
          (error "Unregistered effect handler: %S" handler))
        (when (memq handler handlers)
          (error "Duplicate effect handler: %S" handler))
        (unless (and (stringp description) (> (length description) 0))
          (error "Missing command description for %S" command))
        (push command commands)
        (push handler handlers)))
    herdr-commands-registry))

(defun herdr-commands-registry-entry (command)
  "Return COMMAND's registry entry or signal `herdr-commands-unknown-command'."
  (or (cl-find command herdr-commands-registry
               :key (lambda (entry) (plist-get entry :command))
               :test #'eq)
      (signal 'herdr-commands-unknown-command
              (list "Command is not in the Herdr registry" command))))

(defun herdr-commands-effect-handler-p (handler)
  "Return non-nil when HANDLER is a public Commands effect handler."
  (and (symbolp handler)
       (memq handler herdr-commands-effect-handler-ids)))

(defun herdr-commands-configure-submit (function)
  "Configure FUNCTION as the command submission port, or nil to clear it."
  (unless (or (null function) (functionp function))
    (signal 'herdr-commands-invalid-argument
            (list "Command submit port must be a function or nil" function)))
  (setq herdr-commands-submit-function function))

(defun herdr-commands-configure-terminal-candidates (function)
  "Configure read-only terminal candidate FUNCTION, or nil to clear it.

FUNCTION must return terminal identifiers as a list or vector."
  (unless (or (null function) (functionp function))
    (signal 'herdr-commands-invalid-argument
            (list "Terminal candidate source must be a function or nil"
                  function)))
  (setq herdr-commands-terminal-candidates-function function))

(defun herdr-commands-configure-space-candidates (function)
  "Configure read-only Herdr Space candidate FUNCTION."
  (unless (or (null function) (functionp function))
    (signal 'herdr-commands-invalid-argument
            (list "Space candidate source must be a function or nil"
                  function)))
  (setq herdr-commands-space-candidates-function function))

(defun herdr-commands-configure-tab-candidates (function)
  "Configure read-only current-Space Herdr Tab candidate FUNCTION."
  (unless (or (null function) (functionp function))
    (signal 'herdr-commands-invalid-argument
            (list "Tab candidate source must be a function or nil"
                  function)))
  (setq herdr-commands-tab-candidates-function function))

(defun herdr-commands-configure-agent-candidates (function)
  "Configure read-only current-Space Agent candidate FUNCTION."
  (unless (or (null function) (functionp function))
    (signal 'herdr-commands-invalid-argument
            (list "Agent candidate source must be a function or nil"
                  function)))
  (setq herdr-commands-agent-candidates-function function))

(defun herdr-commands--correlation-id (value)
  "Return VALUE as correlation ID, generating a unique symbol when nil."
  (cond
   ((null value) (gensym "herdr-command-"))
   ((or (and (stringp value) (> (length value) 0))
        (and (integerp value) (> value 0))
        (and (symbolp value)
             value
             (not (keywordp value))
             (not (eq value t))))
    value)
   (t
    (signal 'herdr-commands-invalid-argument
            (list "Invalid correlation id" value)))))

(defun herdr-command-submit
    (command &optional arguments correlation-id context)
  "Submit COMMAND with ARGUMENTS as command intent.

CORRELATION-ID and CONTEXT are forwarded unchanged to the composition-root
port.  This narrow primitive does not inspect command implementations or
mutate Session/Layout state.  User-facing registry entries call
`herdr-commands-submit', which enforces the M1 registry."
  (unless (and (symbolp command) command (not (keywordp command)))
    (signal 'herdr-commands-invalid-argument
            (list "Command must be a non-nil non-keyword symbol" command)))
  (herdr-commands--validate-data-plist
   arguments "Command arguments" 'herdr-commands-invalid-argument)
  (herdr-commands--validate-data-plist
   context "Command context" 'herdr-commands-invalid-context)
  (let ((submit herdr-commands-submit-function))
    (unless (functionp submit)
      (signal 'herdr-commands-unconfigured nil))
    (funcall submit command arguments correlation-id context)))

(defun herdr-commands-submit
    (command &optional arguments correlation-id context)
  "Validate and submit registered COMMAND exactly once.

ARGUMENTS must be that command's registered proper plist.  Missing
CORRELATION-ID is replaced by a fresh unique symbol."
  (let* ((intent (herdr-commands--normalize-intent
                  command arguments context))
         (correlation-id (herdr-commands--correlation-id correlation-id)))
    (herdr-command-submit
     (plist-get intent :command)
     (plist-get intent :arguments)
     correlation-id
     (plist-get intent :context))))

(defun herdr-commands--effect-payload (command intent correlation-id)
  "Return typed payload for COMMAND INTENT and CORRELATION-ID."
  (let* ((arguments (plist-get intent :arguments))
         (context (plist-get intent :context))
         (context-source (or (plist-get context :source) 'commands))
         (payload
          (pcase command
            ('herdr-toggle-file-tree
             (list :target 'tree :source 'commands))
            ('herdr-follow
             (list :target 'tree :source 'commands))
            ('herdr-pin
             (list :target 'tree :source 'commands))
            ('herdr-select-terminal
             (list :target 'terminal
                   :terminal-id (plist-get arguments :terminal-id)
                   :source 'commands))
            ('herdr-open-file-at-point
             (list :target 'file
                   :path (plist-get arguments :path)
                   :kind (plist-get arguments :kind)
                   :source context-source))
            ('herdr-enable-layout-mode
             (list :target 'frame :enabled t :source 'commands))
            ('herdr-disable-layout-mode
             (list :target 'frame :enabled nil :source 'commands))
            ('herdr-space-new
             (list :target 'space
                   :name (plist-get arguments :name)
                   :folder (plist-get arguments :folder)
                   :source 'commands))
            ('herdr-space-rename
             (list :target 'space
                   :space-key
                   (copy-tree (plist-get arguments :space-key) t)
                   :name (plist-get arguments :name)
                   :source 'commands))
            ('herdr-tab-rename
             (list :target 'tab
                   :tab-key
                   (copy-tree (plist-get arguments :tab-key) t)
                   :name (plist-get arguments :name)
                   :source 'commands))
            ('herdr-space-close
             (list :target 'space :source 'commands))
            ('herdr-space-select
             (list :target 'space
                   :space-key
                   (copy-tree (plist-get arguments :space-key) t)
                   :source 'commands))
            ('herdr-space-next
             (list :target 'space :direction 'next :source 'commands))
            ('herdr-space-prev
             (list :target 'space :direction 'previous :source 'commands))
            ('herdr-tab-select
             (list :target 'tab
                   :tab-key (copy-tree (plist-get arguments :tab-key) t)
                   :source 'commands))
            ('herdr-focus-agent
             (list :target 'agent
                   :terminal-key
                   (copy-tree (plist-get arguments :terminal-key) t)
                   :source 'commands))
            ('herdr-side-window-toggle
             (list :target 'side-window :source 'commands))
            ('herdr-pane-split
             (list :target 'pane
                   :action 'split
                   :direction (plist-get arguments :direction)
                   :pane-key
                   (copy-tree (plist-get arguments :pane-key) t)
                   :source 'commands))
            ('herdr-pane-close
             (list :target 'pane
                   :action 'close
                   :pane-key
                   (copy-tree (plist-get arguments :pane-key) t)
                   :source 'commands)))))
    (append payload (list :correlation-id correlation-id))))

(defun herdr-commands-dispatch
    (command &optional arguments correlation-id context)
  "Return a validated typed local effect for COMMAND intent.

This is a pure translation step.  It neither submits an event nor executes the
effect.  The returned handler is one of
`herdr-commands-effect-handler-ids'."
  (let* ((intent (herdr-commands--normalize-intent
                  command arguments context))
         (entry (herdr-commands-registry-entry command))
         (correlation-id (herdr-commands--correlation-id correlation-id))
         (handler (plist-get entry :effect-handler))
         (effect-data (herdr-commands--effect-payload
                       command intent correlation-id)))
    (unless (herdr-commands-effect-handler-p handler)
      (signal 'herdr-commands-error
              (list "Command has an unregistered effect handler" handler)))
    (herdr-commands--validate-data-plist
     effect-data "Effect data" 'herdr-commands-invalid-argument)
    (list :kind 'local :handler handler :payload effect-data)))

(defun herdr-commands--normalize-candidates (value)
  "Validate and return unique terminal ids from candidate VALUE."
  (unless (or (listp value) (vectorp value))
    (signal 'herdr-commands-no-candidates
            (list "Terminal candidate source must return a list or vector"
                  value)))
  (let ((entries (append value nil))
        (result nil))
    (dolist (terminal-id entries)
      (unless (herdr-commands--terminal-id-p terminal-id)
        (signal 'herdr-commands-no-candidates
                (list "Invalid terminal candidate" terminal-id)))
      (unless (member terminal-id result)
        (push terminal-id result)))
    (nreverse result)))

(defun herdr-commands--terminal-candidates ()
  "Read terminal ids through the configured read-only candidate port."
  (let ((source herdr-commands-terminal-candidates-function))
    (unless (functionp source)
      (signal 'herdr-commands-no-candidates
              '("Terminal candidate port is not configured")))
    (condition-case err
        (herdr-commands--normalize-candidates (funcall source))
      (herdr-commands-no-candidates
       (signal (car err) (cdr err)))
      (error
       (signal 'herdr-commands-no-candidates
               (list "Terminal candidate source failed"
                     (error-message-string err)))))))

(defun herdr-commands--select-terminal-id ()
  "Return a terminal id selected through completing-read when necessary."
  (let ((candidates (herdr-commands--terminal-candidates)))
    (pcase candidates
      ('nil
       (signal 'herdr-commands-no-candidates
               '("No Herdr terminal is available")))
      (`(,only)
       only)
      (_
       (let* ((choices
               (mapcar
                (lambda (terminal-id)
                  (cons (format "%s" terminal-id) terminal-id))
                candidates))
              (choice
               (funcall herdr-commands-completing-read-function
                        "Herdr terminal: " choices nil t nil nil
                        (caar choices))))
         (or (cdr (assoc choice choices))
             (signal 'herdr-commands-no-candidates
                     (list "Unknown terminal selection" choice))))))))

(defun herdr-commands--select-key-candidate (function label)
  "Select a stable key from candidate FUNCTION using completion LABEL."
  (unless (functionp function)
    (signal 'herdr-commands-no-candidates
            (list "Candidate port is not configured" label)))
  (let* ((value (funcall function))
         (entries
          (cond
           ((vectorp value) (append value nil))
           ((listp value) value)
           (t
            (signal 'herdr-commands-no-candidates
                    (list "Candidate source must return a list or vector"
                          value)))))
         (choices
          (mapcar
           (lambda (entry)
             (unless (and (consp entry)
                          (stringp (car entry))
                          (not (string-empty-p (car entry)))
                          (cdr entry))
               (signal 'herdr-commands-no-candidates
                       (list "Invalid key candidate" entry)))
             (cons (car entry) (cdr entry)))
           entries)))
    (pcase choices
      ('nil
       (signal 'herdr-commands-no-candidates
               (list "No candidate is available" label)))
      (`((,_label . ,only))
       only)
      (_
       (let* ((choice
               (funcall herdr-commands-completing-read-function
                        label choices nil t nil nil
                        (caar choices)))
              (selected (assoc choice choices)))
         (or (cdr selected)
             (signal 'herdr-commands-no-candidates
                     (list "Unknown candidate selection" choice))))))))

(defun herdr-commands--buffer-directory ()
  "Return the current buffer file directory or `default-directory'."
  (or (and buffer-file-name
           (file-name-directory (expand-file-name buffer-file-name)))
      default-directory))

(defun herdr-commands--tree-entry-at-point ()
  "Return a tree-entry descriptor from the current Layout-rendered text."
  (let ((path (or (get-text-property (point) 'herdr-layout-path)
                  (and (> (point) (point-min))
                       (get-text-property
                        (1- (point)) 'herdr-layout-path)))))
    (when path
      (list :path (expand-file-name path (herdr-commands--buffer-directory))
            :kind (if (file-directory-p path) 'directory 'file)
            :source 'tree
            :origin 'tree))))

(defun herdr-commands--wikilink-at-point ()
  "Return target text for a Markdown wikilink containing point."
  (let ((position (point)))
    (save-excursion
      (goto-char (line-beginning-position))
      (let ((limit (line-end-position))
            found)
        (while (re-search-forward "\\[\\[\\([^]\n]+\\)\\]\\]" limit t)
          (when (and (<= (match-beginning 0) position)
                     (<= position (match-end 0)))
            (let ((target
                   (string-trim (match-string-no-properties 1))))
              (when (string-match "[#|]" target)
                (setq target
                      (string-trim
                       (substring target 0 (match-beginning 0)))))
              (unless (string-empty-p target)
                (setq found target)))))
        found))))

(defun herdr-commands--path-at-point ()
  "Return a non-wikilink local filename at point, if any."
  (let ((value (thing-at-point 'filename t)))
    (when value
      (let ((value
             (string-trim
              (string-trim value "[[:space:]\n\r\"']")
              "[.,:;!?]+\\'")))
        (unless (string-empty-p value)
          value)))))

(defun herdr-commands--resolve-link-path (target)
  "Resolve Obsidian link TARGET relative to the current buffer.

An extensionless link prefers TARGET.md when that existing file is present."
  (unless (herdr-commands--path-p target)
    (signal 'herdr-commands-invalid-argument
            (list "Invalid wikilink target" target)))
  (let* ((directory (herdr-commands--buffer-directory))
         (path (expand-file-name target directory))
         (extension (file-name-extension target))
         (markdown-path (concat path ".md")))
    (cond
     ((file-exists-p path) path)
     ((and (string-empty-p (or extension ""))
           (file-exists-p markdown-path))
      markdown-path)
     ((string-empty-p (or extension "")) markdown-path)
     (t path))))

(defun herdr-commands--file-at-point ()
  "Resolve the current tree entry, path or Markdown wikilink."
  (or
   (herdr-commands--tree-entry-at-point)
   (let ((link (herdr-commands--wikilink-at-point)))
     (when link
       (let ((path (herdr-commands--resolve-link-path link)))
         (list :path path
               :kind (if (file-directory-p path) 'directory 'file)
               :source 'markdown
               :origin 'wikilink))))
   (let ((path (herdr-commands--path-at-point)))
     (when path
       (let ((absolute
              (expand-file-name path (herdr-commands--buffer-directory))))
         (when (and (herdr-commands--path-p absolute)
                    (file-exists-p absolute))
           (list :path absolute
                 :kind (if (file-directory-p absolute) 'directory 'file)
                 :source 'file
                 :origin 'path)))))
   (signal 'herdr-commands-not-found
           (list "No tree entry, local path or wikilink at point"
                 (line-number-at-pos) (current-column)))))

(defun herdr-commands-help-string ()
  "Return public command discovery help including port configuration."
  (concat
   "Herdr Emacs public commands\n"
   (mapconcat
    (lambda (spec)
      (format "  %-34s %s\n" (car spec) (cdr spec)))
    (herdr-commands-public-command-specs)
    "")
   (format "\nSubmit port: %s\n"
           (if (functionp herdr-commands-submit-function)
               "configured"
             "not configured"))
   (format "Terminal candidates: %s\n"
           (if (functionp herdr-commands-terminal-candidates-function)
               "configured"
             "not configured"))
   (format "Space candidates: %s\n"
           (if (functionp herdr-commands-space-candidates-function)
               "configured"
             "not configured"))
   (format "Tab candidates: %s\n"
           (if (functionp herdr-commands-tab-candidates-function)
               "configured"
             "not configured"))
   (format "Agent candidates: %s\n"
           (if (functionp herdr-commands-agent-candidates-function)
               "configured"
             "not configured"))
   "At-point sources: tree entry, local path, Markdown wikilink\n"))

(herdr-commands--validate-registry)

(provide 'herdr-commands)

;;; herdr-commands.el ends here
