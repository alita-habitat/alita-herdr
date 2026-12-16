;;; herdr-commands-tests.el --- Command boundary tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Commands validate a narrow registry and submit intent through the configured
;; Runtime port.  Dispatch is tested as a pure typed-effect translation.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-event)
(require 'herdr-commands)

(defun herdr-test-commands-capture (function)
  "Call FUNCTION and return the command submissions it makes."
  (let (received)
    (unwind-protect
        (progn
          (herdr-commands-configure-submit
           (lambda (command arguments correlation-id context)
             (push (list command arguments correlation-id context) received)))
          (funcall function)
          (nreverse received))
      (herdr-commands-configure-submit nil)
      (herdr-commands-configure-terminal-candidates nil)
      (herdr-commands-configure-space-candidates nil)
      (herdr-commands-configure-tab-candidates nil)
      (herdr-commands-configure-agent-candidates nil))))

(defun herdr-test-commands-completion (prompt collection &rest _arguments)
  "Return a stable completion choice for PROMPT and COLLECTION."
  (pcase prompt
    ("Herdr terminal: " "t1")
    ("Herdr Space: " "Space A")
    ("Herdr Tab: " "Tab A")
    ("Herdr Agent: " "Agent A")
    ("Split pane: " "right")
    (_ (caar collection))))

(defun herdr-test-commands-property-file-buffer (path)
  "Create a temporary buffer containing tree entry PATH at point."
  (let ((buffer (generate-new-buffer " *herdr-commands-tree*")))
    (with-current-buffer buffer
      (insert (propertize path 'herdr-layout-path path))
      (goto-char (point-min)))
    buffer))

(ert-deftest herdr-test-command-submit-port ()
  "The narrow submission port validates and forwards one intent."
  (let ((received nil))
    (unwind-protect
        (progn
          (should-error (herdr-command-submit 'inspect)
                        :type 'herdr-commands-unconfigured)
          (herdr-commands-configure-submit
           (lambda (command arguments correlation-id context)
             (setq received
                   (list command arguments correlation-id context))))
          (herdr-command-submit 'inspect '(:path "x") 'corr '(:window-id 1))
          (should (equal received
                         '(inspect (:path "x") corr (:window-id 1))))
          (should-error (herdr-command-submit "inspect")
                        :type 'herdr-commands-invalid-argument)
          (should-error (herdr-command-submit 'inspect '(:path "x" :path "y"))
                        :type 'herdr-commands-invalid-argument)
          (should-error
           (herdr-command-submit
            'inspect nil nil (list :callback (lambda () nil)))
           :type 'herdr-commands-invalid-context))
      (herdr-commands-configure-submit nil))))

(ert-deftest herdr-test-command-registry-is-explicit-and-unique ()
  "Registry commands, handlers and interactive entries are unique."
  (let ((commands
         (mapcar (lambda (entry) (plist-get entry :command))
                 herdr-commands-registry))
        (handlers
         (mapcar (lambda (entry) (plist-get entry :effect-handler))
                 herdr-commands-registry)))
    (should (= (length commands) 20))
    (should (= (length commands)
               (length (delete-dups (copy-sequence commands)))))
    (should (= (length handlers)
               (length (delete-dups (copy-sequence handlers)))))
    (should (cl-every (lambda (entry)
                        (commandp (plist-get entry :interactive)))
                      herdr-commands-registry))
    (dolist (entry herdr-commands-registry)
      (let ((interactive (plist-get entry :interactive))
            (public (plist-get entry :public)))
        (should (memq public '(t nil)))
        (should (string-prefix-p
                 (if public "alita-herdr-" "herdr-internal-")
                 (symbol-name interactive)))
        (should (eq public
                    (herdr-commands-public-command-p interactive)))
        (should (commandp interactive))
        (should (fboundp (plist-get entry :normalizer)))
        (should (herdr-commands-effect-handler-p
                 (plist-get entry :effect-handler)))))))

(ert-deftest herdr-test-command-tab-new-intent ()
  "tab-new validates its target Space and optional strings."
  (let* ((space-key '(:machine-id "m" :space-id "space-a"))
         (intent
          (herdr-commands-normalize-tab-new
           (list :space-key space-key :name "Docs" :folder "/tmp")
           '(:source commands))))
    (should (eq 'herdr-tab-new (plist-get intent :command)))
    (should (equal space-key
                   (plist-get (plist-get intent :arguments) :space-key)))
    (should-error
     (herdr-commands-normalize-tab-new
      '(:space-key (:machine-id "m")) '(:source commands))
     :type 'herdr-commands-invalid-argument)
    (should-error
     (herdr-commands-normalize-tab-new
      '(:name "") '(:source commands))
     :type 'herdr-commands-invalid-argument)
    (should
     (equal 'commands/tab-new
            (plist-get
             (herdr-commands-registry-entry 'herdr-tab-new)
             :effect-handler)))))

(ert-deftest herdr-test-command-rename-intents ()
  "Space and Tab rename intents require real keys and a string name."
  (let* ((space-key '(:machine-id "m" :space-id "space-a"))
         (tab-key '(:machine-id "m" :space-id "space-a" :tab-id "tab-a"))
         (space-intent
          (herdr-commands-normalize-space-rename
           (list :space-key space-key :name "Docs")
           '(:source commands)))
         (tab-intent
          (herdr-commands-normalize-tab-rename
           (list :tab-key tab-key :name "")
           '(:source commands))))
    (should (eq 'herdr-space-rename (plist-get space-intent :command)))
    (should (eq 'herdr-tab-rename (plist-get tab-intent :command)))
    (should-error
     (herdr-commands-normalize-space-rename
      (list :space-key '(:machine-id "m") :name "x")
      '(:source commands))
     :type 'herdr-commands-invalid-argument)
    (should-error
     (herdr-commands-normalize-tab-rename
      (list :tab-key tab-key :name nil)
      '(:source commands))
     :type 'herdr-commands-invalid-argument)
    (should (eq 'commands/space-rename
                (plist-get
                 (herdr-commands-registry-entry 'herdr-space-rename)
                 :effect-handler)))
    (should (eq 'commands/tab-rename
                (plist-get
                 (herdr-commands-registry-entry 'herdr-tab-rename)
                 :effect-handler)))))

(ert-deftest herdr-test-command-each-interactive-submits-once ()
  "Each M1 interactive entry submits exactly one command intent."
  (let* ((directory (make-temp-file "herdr-commands-dir-" t))
         (file (make-temp-file "herdr-commands-file-"))
         (tree-buffer (herdr-test-commands-property-file-buffer file))
         (counts nil))
    (unwind-protect
        (let* ((herdr-commands-completing-read-function
                #'herdr-test-commands-completion)
               (received
                (herdr-test-commands-capture
                (lambda ()
                  (herdr-commands-configure-terminal-candidates
                   (lambda () '("t1")))
                  (herdr-commands-configure-space-candidates
                   (lambda ()
                     '(("Space A"
                        :machine-id "m" :space-id "space-a"))))
                  (herdr-commands-configure-tab-candidates
                   (lambda ()
                     '(("Tab A"
                        :machine-id "m" :space-id "space-a"
                        :tab-id "tab-a"))))
                  (herdr-commands-configure-agent-candidates
                   (lambda () '(("Agent A" . "t1"))))
                  (dolist (command
                           '(alita-herdr-file-tree-toggle
                             alita-herdr-file-tree-follow
                             alita-herdr-file-tree-pin
                             alita-herdr-select-terminal
                             herdr-internal-layout-mode-enable
                             herdr-internal-layout-mode-disable
                             alita-herdr-space-close
                             alita-herdr-space-select
                             alita-herdr-space-next
                             alita-herdr-space-prev
                             alita-herdr-tab-select
                             alita-herdr-focus-agent
                             alita-herdr-sidebar-toggle
                             alita-herdr-pane-split
                             alita-herdr-pane-close))
                    (funcall command))
                  (with-current-buffer tree-buffer
                    (alita-herdr-open-file-at-point))))))
          (dolist (submission received)
            (let* ((command (car submission))
                   (cell (assoc command counts)))
              (if cell
                  (setcdr cell (1+ (cdr cell)))
                (push (cons command 1) counts))))
          (should (= (length received) 16))
          (dolist (command
                   '(herdr-toggle-file-tree
                     herdr-follow
                     herdr-pin
                     herdr-select-terminal
                     herdr-open-file-at-point
                     herdr-enable-layout-mode
                     herdr-disable-layout-mode
                     herdr-space-close
                     herdr-space-select
                     herdr-space-next
                     herdr-space-prev
                     herdr-tab-select
                     herdr-focus-agent
                     herdr-side-window-toggle
                     herdr-pane-split
                     herdr-pane-close))
            (should (= (cdr (assoc command counts)) 1))))
      (when (buffer-live-p tree-buffer)
        (kill-buffer tree-buffer))
      (delete-directory directory t)
      (delete-file file))))

(ert-deftest herdr-test-command-context-and-unregistered-rejection ()
  "Unknown commands, keys and function values are rejected before submit."
  (let ((calls 0))
    (unwind-protect
        (progn
          (herdr-commands-configure-submit
           (lambda (&rest _arguments) (setq calls (1+ calls))))
          (should-error (herdr-commands-submit 'not-registered)
                        :type 'herdr-commands-unknown-command)
          (should-error
           (herdr-commands-submit 'herdr-follow nil nil '(:unknown-key t))
           :type 'herdr-commands-invalid-context)
          (should-error
           (herdr-commands-submit 'herdr-follow '(:extra t))
           :type 'herdr-commands-invalid-argument)
          (should-error
           (herdr-commands-submit
            'herdr-select-terminal
            (list :terminal-id (lambda () "t1")))
           :type 'herdr-commands-invalid-argument)
          (should-error (herdr-commands-registry-entry 'not-registered)
                        :type 'herdr-commands-unknown-command)
          (should (= calls 0)))
      (herdr-commands-configure-submit nil))))

(ert-deftest herdr-test-command-selection-errors-and-completing-read ()
  "Terminal selection has clear empty cases and prompts for two candidates."
  (unwind-protect
      (progn
        (should-error (alita-herdr-select-terminal)
                      :type 'herdr-commands-no-candidates)
        (herdr-commands-configure-terminal-candidates (lambda () nil))
        (should-error (alita-herdr-select-terminal)
                      :type 'herdr-commands-no-candidates)
        (herdr-commands-configure-terminal-candidates
         (lambda () '("only")))
        (let ((herdr-commands-completing-read-function
               (lambda (&rest _arguments)
                 (ert-fail "One candidate must not prompt"))))
          (let ((received
                 (herdr-test-commands-capture #'alita-herdr-select-terminal)))
            (should (equal (caar received) 'herdr-select-terminal))
            (should (equal (plist-get (cadar received) :terminal-id)
                           "only"))))
        (let ((prompt nil))
          (herdr-commands-configure-terminal-candidates
           (lambda () '("t1" "t2")))
          (let ((herdr-commands-completing-read-function
                 (lambda (_prompt collection &rest _arguments)
                   (setq prompt (mapcar #'car collection))
                   "t2")))
            (let ((received
                   (herdr-test-commands-capture #'alita-herdr-select-terminal)))
              (should (equal prompt '("t1" "t2")))
              (should (equal (plist-get (cadar received) :terminal-id)
                             "t2"))))))
    (herdr-commands-configure-terminal-candidates nil)
    (herdr-commands-configure-submit nil)))

(ert-deftest herdr-test-command-open-tree-file-and-directory ()
  "Tree entries distinguish existing files from directories."
  (let* ((directory (make-temp-file "herdr-commands-tree-dir-" t))
         (file (make-temp-file "herdr-commands-tree-file-"))
         (file-buffer
          (herdr-test-commands-property-file-buffer file))
         (directory-buffer
          (herdr-test-commands-property-file-buffer directory)))
    (unwind-protect
        (progn
          (let ((received
                 (herdr-test-commands-capture
                  (lambda ()
                    (with-current-buffer file-buffer
                      (alita-herdr-open-file-at-point))))))
            (should (= (length received) 1))
            (should (equal (plist-get (cadar received) :path) file))
            (should (eq (plist-get (cadar received) :kind) 'file))
            (should (eq (plist-get (cadddr (car received)) :source) 'tree))
            (should (eq (plist-get (cadddr (car received)) :origin) 'tree)))
          (let ((received
                 (herdr-test-commands-capture
                  (lambda ()
                    (with-current-buffer directory-buffer
                      (alita-herdr-open-file-at-point))))))
            (should (= (length received) 1))
            (should (equal (plist-get (cadar received) :path) directory))
            (should (eq (plist-get (cadar received) :kind) 'directory))))
      (when (buffer-live-p file-buffer)
        (kill-buffer file-buffer))
      (when (buffer-live-p directory-buffer)
        (kill-buffer directory-buffer))
      (delete-directory directory t)
      (delete-file file))))

(ert-deftest herdr-test-command-open-file-path-and-wikilink ()
  "Ordinary paths and Markdown wikilinks resolve against the source file."
  (let* ((directory (make-temp-file "herdr-commands-open-dir-" t))
         (source (expand-file-name "source.md" directory))
         (target (expand-file-name "target.md" directory))
         (plain (expand-file-name "plain.el" directory)))
    (unwind-protect
        (progn
          (write-region "" nil source nil 'silent)
          (write-region "" nil target nil 'silent)
          (write-region "" nil plain nil 'silent)
          (with-temp-buffer
            (setq buffer-file-name source
                  default-directory directory)
            (insert "Open [[target|Target heading]] here")
            (goto-char (point-min))
            (search-forward "[[target")
            (let ((received
                   (herdr-test-commands-capture
                    #'alita-herdr-open-file-at-point)))
              (should (= (length received) 1))
              (should (equal (plist-get (cadar received) :path) target))
              (should (eq (plist-get (cadar received) :kind) 'file))
              (should (eq (plist-get (cadddr (car received)) :source)
                          'markdown))
              (should (eq (plist-get (cadddr (car received)) :origin)
                          'wikilink))))
          (with-temp-buffer
            (setq buffer-file-name source
                  default-directory directory)
            (insert "Open ./plain.el here")
            (goto-char (point-min))
            (search-forward "./plain")
            (let ((received
                   (herdr-test-commands-capture
                    #'alita-herdr-open-file-at-point)))
              (should (= (length received) 1))
              (should (equal (plist-get (cadar received) :path) plain))
              (should (eq (plist-get (cadddr (car received)) :source) 'file))
              (should (eq (plist-get (cadddr (car received)) :origin) 'path)))))
      (delete-directory directory t))))

(ert-deftest herdr-test-command-open-file-without-source-errors ()
  "A command-only open request cannot claim a source without resolving one."
  (let ((calls 0))
    (unwind-protect
        (progn
          (herdr-commands-configure-submit
           (lambda (&rest _arguments) (setq calls (1+ calls))))
          (with-temp-buffer
            (insert "nothing openable here")
            (goto-char (point-min))
            (should-error (alita-herdr-open-file-at-point)
                          :type 'herdr-commands-not-found))
          (should (= calls 0)))
      (herdr-commands-configure-submit nil))))

(ert-deftest herdr-test-command-dispatch-returns-typed-effect-only ()
  "Dispatch returns whitelisted local effects without executing them."
  (let* ((submitted 0)
         (effects
          (list
           (herdr-commands-dispatch
            'herdr-toggle-file-tree nil nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-follow nil nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-pin nil nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-select-terminal '(:terminal-id 2)
            nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-open-file-at-point
            '(:path "/tmp/herdr-command.txt" :kind file)
            nil '(:source file :origin path))
           (herdr-commands-dispatch
            'herdr-enable-layout-mode nil nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-disable-layout-mode nil nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-space-select
            '(:space-key
              (:machine-id "m" :space-id "space-a"))
            nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-space-next nil nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-space-prev nil nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-tab-select
            '(:tab-key
              (:machine-id "m" :space-id "space-a"
               :tab-id "tab-a"))
            nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-focus-agent
            '(:terminal-key "t1")
            nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-side-window-toggle
            nil nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-pane-split
            '(:direction "down")
            nil '(:source commands))
           (herdr-commands-dispatch
            'herdr-pane-close nil nil '(:source commands)))))
    (unwind-protect
        (progn
          (herdr-commands-configure-submit
           (lambda (&rest _arguments) (setq submitted (1+ submitted))))
          (dolist (effect effects)
            (should (herdr-event-effect-p effect))
            (should (eq (plist-get effect :kind) 'local))
            (should (herdr-commands-effect-handler-p
                     (plist-get effect :handler)))
            (should (herdr-commands--plist-p
                     (plist-get effect :payload))))
          (should (= submitted 0)))
      (herdr-commands-configure-submit nil))))

(ert-deftest herdr-test-command-side-window-toggle-payload ()
  "Side Window toggle submits and dispatches one data-only intent."
  (let ((received
         (herdr-test-commands-capture
          #'alita-herdr-sidebar-toggle)))
    (should (= (length received) 1))
    (should (eq (caar received)
                'herdr-side-window-toggle))
    (should-not (cadar received))
    (should (equal (plist-get (cadddr (car received)) :source)
                   'commands)))
  (let ((effect
         (herdr-commands-dispatch
          'herdr-side-window-toggle
          nil 'corr-side '(:source commands))))
    (should (eq (plist-get effect :handler)
                'commands/side-window-toggle))
    (should (equal
             '(:target side-window
               :source commands
               :correlation-id corr-side)
             (plist-get effect :payload)))))

(ert-deftest herdr-test-command-pane-split-close-seam ()
  "Pane commands validate stable keys and expose typed effect payloads."
  (let* ((pane-key
          '(:machine-id "machine" :space-id "space-a"
            :tab-id "tab-a" :pane-id "pane-a"))
         (split
          (herdr-commands-dispatch
           'herdr-pane-split
           (list :direction 'down :pane-key pane-key)
           'corr-split
           '(:source commands)))
         (close
          (herdr-commands-dispatch
           'herdr-pane-close
           (list :pane-key pane-key)
           'corr-close
           '(:source commands))))
    (should (eq (plist-get split :handler) 'commands/pane-split))
    (should (eq (plist-get close :handler) 'commands/pane-close))
    (should (equal
             '(:target pane :action split :direction "down"
               :pane-key (:machine-id "machine" :space-id "space-a"
                          :tab-id "tab-a" :pane-id "pane-a")
               :source commands :correlation-id corr-split)
             (plist-get split :payload)))
    (should (equal
             '(:target pane :action close
               :pane-key (:machine-id "machine" :space-id "space-a"
                          :tab-id "tab-a" :pane-id "pane-a")
               :source commands :correlation-id corr-close)
             (plist-get close :payload)))
    (should-error
     (herdr-commands-normalize-pane-split
      '(:direction "diagonal") '(:source commands))
     :type 'herdr-commands-invalid-argument)
    (should-error
     (herdr-commands-normalize-pane-split
      nil '(:source commands))
     :type 'herdr-commands-invalid-argument)
    (should-error
     (herdr-commands-normalize-pane-close
      '(:pane-key (:machine-id "machine" :space-id "space-a"))
      '(:source commands))
     :type 'herdr-commands-invalid-argument))
  (let* ((herdr-commands-completing-read-function
          (lambda (&rest _arguments) "right"))
         (received
          (herdr-test-commands-capture #'alita-herdr-pane-split)))
    (should (= (length received) 1))
    (should (equal (cadar received) '(:direction "right"))))
  (let ((received
         (herdr-test-commands-capture #'alita-herdr-pane-close)))
    (should (= (length received) 1))
    (should-not (cadar received))))

(ert-deftest herdr-test-command-space-tab-agent-selection ()
  "Space, Tab and Agent commands preserve stable keys."
  (let ((space-key
         '(:machine-id "machine" :space-id "space-a"))
        (tab-key
         '(:machine-id "machine" :space-id "space-a"
           :tab-id "tab-a"))
        (terminal-key '(:machine-id "machine" :terminal "t1")))
    (unwind-protect
        (progn
          (herdr-commands-configure-space-candidates
           (lambda () (list (cons "Space A" space-key))))
          (herdr-commands-configure-tab-candidates
           (lambda () (list (cons "Tab A" tab-key))))
          (herdr-commands-configure-agent-candidates
           (lambda () (list (cons "Agent A" terminal-key))))
          (let ((received
                 (herdr-test-commands-capture
                  (lambda ()
                    (alita-herdr-space-select)
                    (alita-herdr-tab-select)
                    (alita-herdr-focus-agent)))))
            (should (= (length received) 3))
            (should
             (equal
              space-key
              (plist-get
               (cadr (assoc 'herdr-space-select
                            (mapcar
                             (lambda (item)
                               (list (car item) (cadr item)))
                             received)))
               :space-key)))
            (should
             (equal
              tab-key
              (plist-get
               (cadr (assoc 'herdr-tab-select
                            (mapcar
                             (lambda (item)
                               (list (car item) (cadr item)))
                             received)))
               :tab-key)))
            (should
             (equal
              terminal-key
              (plist-get
               (cadr (assoc 'herdr-focus-agent
                            (mapcar
                             (lambda (item)
                               (list (car item) (cadr item)))
                             received)))
               :terminal-key)))))
      (herdr-commands-configure-space-candidates nil)
      (herdr-commands-configure-tab-candidates nil)
      (herdr-commands-configure-agent-candidates nil))))

(ert-deftest herdr-test-command-dispatch-handlers-and-payload ()
  "Dispatch maps commands to public handlers and data-only payloads."
  (let ((open
         (herdr-commands-dispatch
          'herdr-open-file-at-point
          '(:path "/tmp/a.md" :kind file)
          'corr-open
          '(:source markdown :origin wikilink))))
    (should (eq (plist-get open :handler) 'commands/open-file))
    (should (equal (plist-get (plist-get open :payload) :path)
                   "/tmp/a.md"))
    (should (eq (plist-get (plist-get open :payload) :source) 'markdown))
    (should (equal (plist-get (plist-get open :payload) :correlation-id)
                   'corr-open))
    (should-not
     (herdr-commands--contains-function-p (plist-get open :payload))))
  (let ((first
         (plist-get
          (plist-get
           (herdr-commands-dispatch 'herdr-toggle-file-tree)
           :payload)
          :correlation-id))
        (second
         (plist-get
          (plist-get
           (herdr-commands-dispatch 'herdr-toggle-file-tree)
           :payload)
          :correlation-id)))
    (should (symbolp first))
    (should-not (eq first second))))

(ert-deftest herdr-test-command-help-covers-registry-and-status ()
  "Help names every registry command once and reports port configuration."
  (unwind-protect
      (progn
        (herdr-commands-configure-submit #'ignore)
        (herdr-commands-configure-terminal-candidates (lambda () nil))
        (let ((help (herdr-commands-help-string)))
          (dolist (spec (herdr-commands-public-command-specs))
            (let ((name (format "%s" (car spec))))
              (should (= (length
                          (delq nil
                                (mapcar
                                 (lambda (line)
                                   (and (string-match-p
                                         (regexp-quote name) line)
                                        line))
                                 (split-string help "\n"))))
                         1))))
          (should-not
           (string-match-p
            (regexp-quote "herdr-internal-layout-mode-enable") help))
          (should (string-match-p "Submit port: configured" help))
          (should (string-match-p "Terminal candidates: configured" help)))
        (should (interactive-form 'alita-herdr-commands)))
    (herdr-commands-configure-submit nil)
    (herdr-commands-configure-terminal-candidates nil)
    (herdr-commands-configure-space-candidates nil)
    (herdr-commands-configure-tab-candidates nil)
    (herdr-commands-configure-agent-candidates nil)))

(ert-deftest herdr-test-command-interactive-and-autoload-markers ()
  "Every interactive entry has a form and public commands are autoloaded."
  (dolist (entry herdr-commands-registry)
    (let ((interactive (plist-get entry :interactive)))
      (should (commandp interactive))
      (should (interactive-form interactive))))
  (let* ((root (herdr-test--project-root))
         (entry-source
          (with-temp-buffer
            (insert-file-contents
             (expand-file-name "src/herdr-emacs.el" root))
            (buffer-string))))
    (dolist (symbol (herdr-commands-public-command-symbols))
      (should (commandp symbol))
      (should (interactive-form symbol))
      (should
       (string-match-p
        (format
         ";;;###autoload\n(unless (fboundp '%s)\n  (autoload '%s \"herdr-emacs\""
         (regexp-quote (symbol-name symbol))
         (regexp-quote (symbol-name symbol)))
        entry-source)))))

;;; herdr-commands-tests.el ends here
