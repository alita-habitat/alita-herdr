;;; herdr-contract-tests.el --- Static M1 structure and loading tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Verify source layout, provide names, dependency direction and namespace
;; hygiene independently of individual runtime behavior.

;;; Code:

(require 'ert)
(require 'herdr-test-helper)

(defun herdr-contract--root ()
  "Return the project root for static contract checks."
  (herdr-test--project-root))

(defun herdr-contract--source-files ()
  "Return every source .el file in stable order."
  (sort
   (directory-files-recursively
    (expand-file-name "src" (herdr-contract--root)) "\\.el\\'")
   #'string<))

(defun herdr-contract--read (file)
  "Return the full text of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest herdr-contract-source-structure-is-exact ()
  "The source tree contains exactly the M1 entries and runtime files."
  (let* ((root (expand-file-name
                "src" (herdr-contract--root)))
         (expected
          '("herdr-emacs.el"
            "runtime/herdr-app.el"
            "runtime/herdr-runtime.el"
            "runtime/herdr-event.el"
            "commands/herdr-commands.el"
            "commands/herdr-commands-internal.el"
            "commands/herdr-commands-public.el"
            "commands/herdr-commands-visibility.el"
            "layout/herdr-layout.el"
            "layout/herdr-layout-file-tree.el"
            "layout/herdr-layout-frame-view.el"
            "layout/herdr-layout-pane-host.el"
            "layout/herdr-layout-space-state.el"
            "layout/herdr-layout-window-commands.el"
            "layout/side-window/herdr-layout-side-window.el"
            "layout/side-window/herdr-layout-side-window-commands.el"
            "layout/side-window/herdr-layout-side-window-model.el"
            "layout/side-window/herdr-layout-side-window-render.el"
            "terminal-engine/herdr-terminal-engine.el"
            "terminal-bridge/herdr-terminal-bridge.el"
            "terminal-bridge/herdr-ghostel-compat.el"
            "terminal-bridge/herdr-ghostel-display.el"
            "terminal-bridge/herdr-terminal-host.el"
            "session/herdr-session-app-document.el"
            "session/herdr-session-events.el"
            "session/herdr-session-pane-mutation.el"
            "session/herdr-session-pane-projection.el"
            "session/herdr-session-shared-model.el"
            "session/herdr-session-terminal.el"
            "session/herdr-session.el"
            "transport/herdr-transport.el"))
         (actual
          (sort
           (mapcar (lambda (file) (file-relative-name file root))
                   (herdr-contract--source-files))
           #'string<)))
    (should (equal actual (sort (copy-sequence expected) #'string<)))
    (dolist (relative expected)
      (should (file-regular-p (expand-file-name relative root))))
    (dolist (directory
             '("runtime" "commands" "layout" "layout/side-window"
               "terminal-engine" "terminal-bridge" "session"
               "transport"))
      (should (file-directory-p (expand-file-name directory root))))))

(ert-deftest herdr-contract-features-match-filenames-and-all-load ()
  "Every source file namespaces its feature by filename and loads cleanly."
  (dolist (file (herdr-contract--source-files))
    (let* ((feature (intern (file-name-base file)))
           (text (herdr-contract--read file)))
      (should (string-match-p "\\`herdr-" (symbol-name feature)))
      (should (string-match-p
               (format "(provide '%s)" (regexp-quote
                                       (symbol-name feature)))
               text))
      (require feature)
      (should (featurep feature)))))

(ert-deftest herdr-contract-no-reverse-requires-or-root-relative-loads ()
  "Six layers do not require runtime/app and all requires use features."
  (let ((root (expand-file-name "src" (herdr-contract--root))))
    (dolist (directory
             '("commands" "layout" "terminal-engine"
               "terminal-bridge" "session" "transport"))
      (dolist (file (directory-files-recursively
                     (expand-file-name directory root) "\\.el\\'"))
        (let ((text (herdr-contract--read file)))
          (should-not
           (string-match-p
            "(require[[:space:]]+'herdr-\\(?:app\\|runtime\\|event\\)"
            text)))))
    (dolist (file (herdr-contract--source-files))
      (let ((text (herdr-contract--read file)))
        (should-not
         (string-match-p "\\(require\\|load\\)[[:space:]]+\"" text))))))

(ert-deftest herdr-contract-package-load-path-is-idempotent ()
  "Package nested load paths are inserted once and derive from the file."
  (let ((before (copy-sequence load-path)))
    (herdr-emacs--setup-load-path)
    (herdr-emacs--setup-load-path)
    (dolist (directory
             '("runtime" "commands" "layout" "layout/side-window"
               "terminal-engine" "terminal-bridge" "session"
               "transport"))
      (let ((path (expand-file-name
                   directory
                   (file-name-directory
                    (locate-library "herdr-emacs")))))
        (should (= (cl-count path load-path :test #'equal) 1))))
    (let ((entry (herdr-contract--read
                  (expand-file-name
                   "src/herdr-emacs.el" (herdr-contract--root)))))
      (should-not (string-match-p "(default-directory" entry)))
    (setq load-path before)))

(ert-deftest herdr-contract-single-manifest-and-namespace ()
  "There is one manifest and source declarations use Herdr namespaces."
  (let ((manifest-count 0))
    (dolist (file (herdr-contract--source-files))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward
                "^(defconst[[:space:]]+herdr-app-binding-manifest"
                nil t)
          (setq manifest-count (1+ manifest-count)))
        (goto-char (point-min))
        (while (re-search-forward
                "^(def\\(?:un\\|var\\|const\\|custom\\|macro\\)[[:space:]]+\\([^[:space:]()]+\\)"
                nil t)
          (let ((name (match-string-no-properties 1)))
            (should (or (string-prefix-p "herdr-" name)
                        (string-prefix-p "alita-herdr-" name)))))
        (goto-char (point-min))
        (while (re-search-forward
                "^(define-error[[:space:]]+'\\([^[:space:]()]+\\)"
                nil t)
          (should (string-prefix-p "herdr-" (match-string-no-properties 1))))))
    (should (= manifest-count 1))))

(ert-deftest herdr-contract-test-tree-mirrors-source-layers ()
  "Every source layer has a directory and Session modules have mirror tests."
  (let ((test-root (expand-file-name
                    "test" (herdr-contract--root))))
    (dolist (directory
             '("runtime" "commands" "layout" "layout/side-window"
               "terminal-engine" "terminal-bridge" "session"
               "transport" "fixtures" "contract"))
      (should (file-directory-p
               (expand-file-name directory test-root))))
    (dolist (file
             '("herdr-session-tests.el"
               "herdr-session-terminal-tests.el"
               "herdr-session-events-tests.el"
               "herdr-session-app-document-tests.el"
               "herdr-session-shared-model-tests.el"))
      (should
       (file-regular-p
        (expand-file-name
         (concat "session/" file) test-root))))))

(ert-deftest herdr-contract-makefile-and-artifact-rules ()
  "Required Makefile targets and generated-artifact ignores are present."
  (let* ((root (herdr-contract--root))
         (makefile (herdr-contract--read
                    (expand-file-name "Makefile" root)))
         (gitignore (herdr-contract--read
                     (expand-file-name ".gitignore" root))))
    (dolist (target '("test" "compile" "contract-check"))
      (should (string-match-p
               (format "\n%s:" (regexp-quote target))
               (concat "\n" makefile))))
    (dolist (pattern '("*.elc" ".temp/" "evidence/"))
      (should (string-match-p
               (format "\n%s\n" (regexp-quote pattern))
               (concat "\n" gitignore "\n"))))))

(ert-deftest herdr-contract-ghostel-lifecycle-has-no-legacy-installers ()
  "Herdr sources retain no Ghostel source or native-module install entry."
  (let ((source
         (mapconcat
          #'herdr-contract--read
          (herdr-contract--source-files)
          "\n")))
    (dolist (legacy
             '("herdr-emacs-install-dependencies"
               "herdr-terminal-engine-install-ghostel"
               "herdr-terminal-engine-install-native-module"
               "herdr-terminal-engine-ghostel-package-vc-spec"
               "herdr-terminal-engine-ghostel-native-directory"
               "herdr-terminal-engine-ghostel-native-sha256"))
      (should-not (string-match-p (regexp-quote legacy) source)))
    (should
     (string-match-p
      "defun herdr-terminal-engine-ghostel-compatibility"
      source))))

(ert-deftest herdr-contract-m2-model-ownership-is-explicit ()
  "Session coordination, Terminal and event source ownership stay explicit."
  (let* ((root (expand-file-name
                "src" (herdr-contract--root)))
         (session-source
          (herdr-contract--read
           (expand-file-name
            "session/herdr-session.el" root)))
         (terminal-source
          (herdr-contract--read
           (expand-file-name
            "session/herdr-session-terminal.el" root)))
         (events-source
          (herdr-contract--read
           (expand-file-name
            "session/herdr-session-events.el" root)))
         (shared-source
          (herdr-contract--read
           (expand-file-name
            "session/herdr-session-shared-model.el" root)))
         (layout-source
          (herdr-contract--read
           (expand-file-name
            "layout/herdr-layout.el" root)))
         (app-source
          (herdr-contract--read
           (expand-file-name
            "runtime/herdr-app.el" root)))
         (runtime-source
          (herdr-contract--read
           (expand-file-name
            "runtime/herdr-runtime.el" root))))
    (should
     (string-match-p
      "herdr-session-shared-model-normalize"
      session-source))
    (should
     (string-match-p
      "herdr-session-shared-model-terminal-references"
      shared-source))
    (should
     (string-match-p
      "defun herdr-session-terminal-apply-event"
      terminal-source))
    (should
     (string-match-p
      "defun herdr-session-apply-snapshot" events-source))
    (should
     (string-match-p
      "defun herdr-session-apply-event" events-source))
    (should
     (string-match-p
      "defun herdr-session-handle-notification" events-source))
    (should
     (string-match-p
      "defun herdr-session-terminal-key" terminal-source))
    (should
     (string-match-p
      "\"machine.list\"" events-source))
    (should
     (string-match-p
      "defun herdr-session-request-resync" events-source))
    (should
     (string-match-p
      "defun herdr-session-mark-subscription-failure"
      events-source))
    (dolist (timer
             '("run-at-time" "run-with-timer" "run-with-idle-timer"))
      (should-not
       (string-match-p (regexp-quote timer) events-source)))
    (dolist (narrow
             '("session-terminal-transition"
               "session-document-state"
               "session-document-loaded"))
      (should
       (string-match-p (regexp-quote narrow) layout-source)))
    (should
     (string-match-p
      "defun herdr-app--session-resync-port" app-source))
    (should
     (string-match-p
      "defun herdr-app-lifecycle-tick" app-source))
    (should
     (string-match-p
      "defun herdr-app-subscribe-if-needed" app-source))
    (should
     (string-match-p
      "herdr-session-mark-subscription-failure" app-source))
    (should-not
     (string-match-p
      "herdr-session--mark-degraded" app-source))
    (let ((offset 0)
          (forbidden
           '(herdr-session-resync-pending
             herdr-session-subscribed
             herdr-session-event-channel)))
      (while (string-match "(setf\\_>" app-source offset)
        (let* ((read
                (read-from-string app-source (match-beginning 0)))
               (tail (cdr (car read))))
          (while tail
            (let ((target (car tail)))
              (when (and (consp target)
                         (memq (car target) forbidden))
                (ert-fail
                 (format
                  "App directly mutates Session-owned %S"
                  (car target))))
              (setq tail (cddr tail))))
          (setq offset (cdr read)))))
    (with-temp-buffer
      (insert app-source)
      (goto-char (point-min))
      (should (= 1 (count-matches "run-at-time"))))
    (dolist (legacy
             '("herdr-app-reconnect-timer"
               "herdr-app--schedule-auto-reconnect"
               "herdr-app--cancel-auto-reconnect"
               "herdr-app--auto-reconnect-attempt"))
      (should-not
       (string-match-p
        (regexp-quote legacy) app-source)))
    (dolist (business
             '("herdr-session-terminal" "herdr-session-shared-model"
               "herdr-session-app-document"))
      (should-not
       (string-match-p (regexp-quote business) runtime-source)))
    (dolist (module-source
             (list terminal-source events-source))
      (should-not
       (string-match-p
        "(require[[:space:]]+'herdr-session)[[:space:]]"
        module-source)))
    (dolist (duplicate
             '("defun herdr-session-apply-event"
               "defun herdr-session-apply-snapshot"
               "defun herdr-session-handle-notification"
               "defun herdr-session-subscribe"
               "defun herdr-session--consume-event-lines"
               "defun herdr-session--snapshot-terminal"))
      (should-not
       (string-match-p
        (regexp-quote duplicate) session-source)))
    (should
     (< (string-match-p
         "(cl-defstruct (herdr-session" session-source)
        (string-match-p
         "(require 'herdr-session-terminal)" session-source)))
    (should
     (< (string-match-p
         "(cl-defstruct (herdr-session" session-source)
        (string-match-p
         "(require 'herdr-session-events)" session-source)))
    (dolist (forbidden
             '("herdr-layout-doc-parse"
               "herdr-layout-default-doc"
               "space-main"
               "tab-main"
               "pane-main"))
      (should-not
       (string-match-p
        (regexp-quote forbidden) layout-source)))
    (dolist (placement
             '("(herdr-session--json-get raw \"space\")"
               "(herdr-session--json-get raw \"tab\")"
               "(herdr-session--json-get raw \"pane\")"
               "(herdr-session--json-get raw \"agent\")"))
      (should-not
       (string-match-p
        (regexp-quote placement) session-source)))))

(ert-deftest herdr-contract-m2-batch3-machine-and-reattach-ownership ()
  "Machine parsing, polling and attach execution stay in their owners."
  (let* ((root (expand-file-name
                "src" (herdr-contract--root)))
         (transport-source
          (herdr-contract--read
           (expand-file-name
            "transport/herdr-transport.el" root)))
         (session-source
          (herdr-contract--read
           (expand-file-name
            "session/herdr-session.el" root)))
         (events-source
          (herdr-contract--read
           (expand-file-name
            "session/herdr-session-events.el" root)))
         (layout-source
          (herdr-contract--read
           (expand-file-name
            "layout/herdr-layout.el" root)))
         (runtime-source
          (herdr-contract--read
           (expand-file-name
            "runtime/herdr-runtime.el" root)))
         (bridge-source
          (herdr-contract--read
           (expand-file-name
            "terminal-bridge/herdr-terminal-bridge.el" root)))
         (app-source
          (herdr-contract--read
           (expand-file-name
            "runtime/herdr-app.el" root))))
    (should
     (string-match-p
      "\"machine.list\"" transport-source))
    (dolist (symbol
             '("defun herdr-session-machine-list-result"
               "defun herdr-session-machine-list-failure"
               "defun herdr-session-machine-available-p"
               "since_ms"
               ":since-ms"
               ":reason"))
      (should
       (string-match-p
        (regexp-quote symbol) session-source)))
    (should
     (string-match-p
      "\"machine.list\"" events-source))
    (dolist (symbol
             '("defun herdr-app--request-machine-list"
               "herdr-transport-request-async"
               "defun herdr-app--machine-list-response"
               "defun herdr-app--queue-reattach-candidate"
               "defun herdr-app--evaluate-reattach-candidates"))
      (should
       (string-match-p
        (regexp-quote symbol) app-source)))
    (should
     (string-match-p
      "(mod (herdr-app-supervisor-tick-count app) 5)"
      app-source))
    (dolist (source (list layout-source runtime-source bridge-source))
      (dolist (forbidden
               '("machine.list" "since_ms" "\"terminal.attach\""))
        (should-not
         (string-match-p
          (regexp-quote forbidden) source))))
    (with-temp-buffer
      (insert app-source)
      (goto-char (point-min))
      (should (= 1 (count-matches "\"terminal.attach\"")))
      (should (= 1 (count-matches "run-at-time"))))))

(ert-deftest herdr-contract-m3a-frame-view-and-tab-boundaries ()
  "M3-A keeps the frame-view model, tab marker and layer edges explicit."
  (let* ((root (expand-file-name
                "src" (herdr-contract--root)))
         (layout-source
          (herdr-contract--read
           (expand-file-name "layout/herdr-layout.el" root)))
         (frame-view-source
          (herdr-contract--read
           (expand-file-name
            "layout/herdr-layout-frame-view.el" root)))
         (commands-source
          (mapconcat
           #'herdr-contract--read
           (sort
            (directory-files-recursively
             (expand-file-name "commands" root) "\\.el\\'")
            #'string<)
           "\n"))
         (source
          (concat
           layout-source frame-view-source commands-source)))
    ;; No global active-Space singleton and no bare space-id keys.
    (should-not
     (string-match-p
      "defvar[[:space:]]+herdr-layout-active-space\\_>"
      source))
    (should
     (string-match-p
      "herdr-layout-space-tab-marker" frame-view-source))
    (should
     (string-match-p
      "herdr-space-id" frame-view-source))
    (should
     (string-match-p
      "frame-views" layout-source))
    ;; Commands owns no Session/Layout reads and only the explicit command
    ;; creates Space tabs.
    (should-not
     (string-match-p
      "(require[[:space:]]+'herdr-\\(?:layout\\|session\\)"
      commands-source))
    (should
     (string-match-p
      "defun alita-herdr-space-new" commands-source))
    (should
     (string-match-p
      "defun alita-herdr-space-close" commands-source))
    (should-not
     (string-match-p
      "herdr-layout-tab-set-space-key" commands-source))
    ;; Only one active Layout frame is the v1 behavior.
    (should
     (string-match-p
      "Only one Herdr Layout frame may be active"
      layout-source))
    ;; The create/close transactions flow through the document port.
    (should
     (string-match-p
      "layout/space-intent" layout-source))
    (should
     (string-match-p
      "herdr-session-request-document-set"
      (herdr-contract--read
       (expand-file-name "runtime/herdr-app.el" root))))))

(ert-deftest herdr-contract-m3c2-terminal-assembly-has-one-path ()
  "Production Terminal assembly converges on the one Terminal Host.

The App answers whether a Terminal should be attached; the Host owns the
Bridge lifecycle.  Bridge construction therefore has exactly one
production site and the App contains no direct attach or lifecycle
mutation."
  (let* ((root (expand-file-name "src" (herdr-contract--root)))
         (app-source
          (herdr-contract--read
           (expand-file-name "runtime/herdr-app.el" root)))
         (host-source
          (herdr-contract--read
           (expand-file-name "terminal-bridge/herdr-terminal-host.el"
                             root)))
         (all-source
          (mapconcat #'herdr-contract--read
                     (herdr-contract--source-files) "\n")))
    ;; No Bridge construction and no direct Bridge mutation in the App.
    (should-not
     (string-match-p
      (regexp-quote "(herdr-terminal-bridge-create") app-source))
    (dolist (operation
             '("attach" "detach" "lost" "ended" "restarted" "feed" "send"
               "resize" "attached"))
      (should-not
       (string-match-p
        (concat "(herdr-terminal-bridge-"
                (regexp-quote operation) "\\_>")
        app-source)))
    ;; Bridge construction has exactly one production site: the Host.
    (with-temp-buffer
      (insert all-source)
      (goto-char (point-min))
      (should (= 1 (count-matches
                    (regexp-quote "(herdr-terminal-bridge-create")))))
    (should
     (string-match-p
      (regexp-quote "(herdr-terminal-bridge-create") host-source))
    ;; The App builds exactly one Terminal Host and calls only its API.
    (with-temp-buffer
      (insert app-source)
      (goto-char (point-min))
      (should (= 1 (count-matches
                    (regexp-quote "(herdr-terminal-host-create")))))
    (should (string-match-p
             "(require 'herdr-terminal-host)" app-source))
    (dolist (operation
             '("register-view" "reattach" "attached" "attach-failed"
               "detach-terminal" "ended" "lost" "restarted" "feed" "send"
               "resize" "request-resize" "stop"))
      (should
       (string-match-p
        (concat "herdr-terminal-host-" (regexp-quote operation))
        app-source)))
    ;; The Host forwards every Bridge lifecycle descriptor.
    (should (string-match-p
             "herdr-terminal-host-bridge-lifecycle-port" host-source))
    (should (string-match-p
             "bridge-lifecycle-port" app-source))))

(defun herdr-contract--forms (file)
  "Return all top-level forms read from FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t
            (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun herdr-contract--contains-interactive-in-list-p (forms)
  "Return non-nil when any form in list FORMS is interactive."
  (let ((result nil)
        (tail forms))
    (while (and (not result) (consp tail))
      (setq result (herdr-contract--contains-interactive-p (car tail))
            tail (cdr tail)))
    result))

(defun herdr-contract--contains-interactive-p (form)
  "Return non-nil when FORM contains an `interactive' form.
Function argument lists are ignored so a parameter named `interactive'
does not count as a hand-written command entry."
  (cond
   ((and (consp form)
         (eq (car form) 'interactive))
    t)
   ((and (consp form)
         (memq (car form) '(defun defmacro)))
    (herdr-contract--contains-interactive-in-list-p (cdddr form)))
   ((and (consp form)
         (eq (car form) 'lambda))
    (herdr-contract--contains-interactive-in-list-p (cddr form)))
   ((consp form)
    (or (herdr-contract--contains-interactive-p (car form))
        (herdr-contract--contains-interactive-in-list-p (cdr form))))
   (t nil)))

(ert-deftest herdr-contract-interactive-entries-live-in-commands ()
  "Hand-written interactive entries are centralized under src/commands/.
Auto-generated mode commands may remain in their owning module."
  (let* ((root (expand-file-name "src" (herdr-contract--root)))
         (commands-root
          (file-name-as-directory
           (expand-file-name "commands" root))))
    (dolist (file (herdr-contract--source-files))
      (let ((in-commands (string-prefix-p commands-root file)))
        (dolist (form (herdr-contract--forms file))
          (when (herdr-contract--contains-interactive-p form)
            (let ((name (and (consp form)
                             (memq (car form) '(defun defmacro))
                             (nth 1 form))))
              (unless in-commands
                (should (and (symbolp name)
                             (string-suffix-p "-mode"
                                              (symbol-name name))))))))))
    ;; Public interactive names use alita-herdr-, internal wrappers
    ;; herdr-internal-; the registry keeps business IDs separate.
    (dolist (form (herdr-contract--forms
                   (expand-file-name
                    "commands/herdr-commands-public.el" root)))
      (when (and (consp form) (eq (car form) 'defun))
        (should (string-prefix-p "alita-herdr-"
                                 (symbol-name (nth 1 form))))))
    (dolist (form (herdr-contract--forms
                   (expand-file-name
                    "commands/herdr-commands-internal.el" root)))
      (when (and (consp form) (eq (car form) 'defun)
                 (herdr-contract--contains-interactive-p form))
        (should (string-prefix-p "herdr-internal-"
                                 (symbol-name (nth 1 form))))))))

(ert-deftest herdr-contract-package-has-no-personal-emacs-d-dependencies ()
  "Herdr sources do not reference personal emacs.d helpers or cache vars."
  (let ((source
         (mapconcat #'herdr-contract--read
                    (herdr-contract--source-files) "\n")))
    (dolist (forbidden
             '("alita-ghostel-ensure"
               "emacs-cache-directory"
               "herdr-config-start"
               "herdr-config-stop"
               "herdr-emacs-start-function"
               "herdr-emacs-stop-function"))
      (should-not
       (string-match-p (regexp-quote forbidden) source)))))

;;; herdr-contract-tests.el ends here
