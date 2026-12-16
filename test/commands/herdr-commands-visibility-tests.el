;;; herdr-commands-visibility-tests.el --- M-x visibility tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Verify the public command whitelist, package ownership detection, M-x
;; candidate filtering, composition with existing predicates, lazy loading
;; and unload/reload behavior.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-commands-public)
(require 'herdr-commands-visibility)

(defconst herdr-test-visibility--expected-public
  '(alita-herdr-start
    alita-herdr-stop
    alita-herdr-space-new
    alita-herdr-space-close
    alita-herdr-space-rename
    alita-herdr-space-select
    alita-herdr-space-next
    alita-herdr-space-prev
    alita-herdr-tab-new
    alita-herdr-tab-rename
    alita-herdr-tab-select
    alita-herdr-pane-split
    alita-herdr-pane-close
    alita-herdr-select-terminal
    alita-herdr-focus-agent
    alita-herdr-file-tree-toggle
    alita-herdr-file-tree-follow
    alita-herdr-file-tree-pin
    alita-herdr-open-file-at-point
    alita-herdr-sidebar-toggle
    alita-herdr-sidebar-focus-spaces
    alita-herdr-sidebar-focus-agents
    alita-herdr-commands)
  "The 23 commands allowed in M-x.")

(defun herdr-test-visibility--visible-command-p (symbol buffer)
  "Evaluate the installed predicate for SYMBOL in BUFFER."
  (if (functionp read-extended-command-predicate)
      (funcall read-extended-command-predicate symbol buffer)
    t))

(defun herdr-test-visibility--owned-visible-commands (buffer)
  "Return every visible package-owned command for BUFFER."
  (let (commands)
    (mapatoms
     (lambda (symbol)
       (when (and (commandp symbol)
                  (herdr-commands-visibility--owned-command-p symbol)
                  (herdr-test-visibility--visible-command-p
                   symbol buffer))
         (push symbol commands))))
    (sort commands #'string<)))

(defun herdr-test-visibility--with-clean-filter (function)
  "Call FUNCTION with a fresh installed filter and nil user predicate."
  (let ((original read-extended-command-predicate))
    (unwind-protect
        (progn
          (herdr-commands-visibility-uninstall)
          (setq read-extended-command-predicate nil)
          (herdr-commands-visibility-install)
          (funcall function))
      (herdr-commands-visibility-uninstall)
      (setq read-extended-command-predicate original)
      (unless (herdr-commands-visibility-installed-p)
        (herdr-commands-visibility-install)))))

(defun herdr-test-visibility--with-saved-filter (function)
  "Call FUNCTION and restore the exact previous predicate state."
  (let ((original read-extended-command-predicate))
    (unwind-protect
        (funcall function)
      (herdr-commands-visibility-uninstall)
      (setq read-extended-command-predicate original)
      (unless (herdr-commands-visibility-installed-p)
        (herdr-commands-visibility-install)))))

(defun herdr-test-visibility--other-wrapper (original symbol buffer)
  "Simulate another package hiding `alita-herdr-start' from M-x."
  (and (not (eq symbol 'alita-herdr-start))
       (or (null original)
           (funcall original symbol buffer))))

(ert-deftest herdr-test-visibility-public-whitelist-is-exact ()
  "The public whitelist contains exactly the 23 documented commands."
  (let ((actual (herdr-commands-public-command-symbols)))
    (should (= 23 (length actual)))
    (should (= (length actual) (length (delete-dups (copy-sequence actual)))))
    (should (equal (sort (copy-sequence actual) #'string<)
                   (sort (copy-sequence
                          herdr-test-visibility--expected-public)
                         #'string<)))
    (dolist (symbol actual)
      (should (string-prefix-p "alita-herdr-" (symbol-name symbol)))
      (should (commandp symbol))
      (should (interactive-form symbol))
      (should (herdr-commands-public-command-p symbol)))
    (dolist (entry herdr-commands-registry)
      (let ((interactive (plist-get entry :interactive))
            (public (plist-get entry :public)))
        (if public
            (should (memq interactive actual))
          (should (string-prefix-p "herdr-internal-"
                                   (symbol-name interactive)))
          (should-not (memq interactive actual)))))))

(ert-deftest herdr-test-visibility-default-filter-hides-internals ()
  "With no user predicate, only package-owned public commands pass."
  (herdr-test-visibility--with-clean-filter
    (lambda ()
      (let ((buffer (current-buffer)))
        (should (herdr-commands-visibility-installed-p))
        (should-not (eq read-extended-command-predicate
                        #'command-completion-default-include-p))
        (should (equal
                (herdr-test-visibility--owned-visible-commands buffer)
                (sort (copy-sequence
                       herdr-test-visibility--expected-public)
                      #'string<)))
        (dolist (symbol herdr-test-visibility--expected-public)
          (should (herdr-test-visibility--visible-command-p symbol buffer)))
        (dolist (symbol '(herdr-internal-layout-mode-enable
                          herdr-internal-layout-mode-disable
                          herdr-internal-file-tree-toggle
                          herdr-internal-side-window-help
                          herdr-internal-side-window-spaces-ret
                          herdr-internal-ghostel-copy-or-send
                          alita-herdr-layout-mode
                          herdr-file-tree-mode
                          alita-herdr-sidebar-mode))
          (should (commandp symbol))
          (should-not
           (herdr-test-visibility--visible-command-p symbol buffer)))
        ;; Non-Herdr commands keep the original nil-predicate behavior.
        (should (herdr-test-visibility--visible-command-p
                 'find-file buffer))))))

(ert-deftest herdr-test-visibility-ownership-is-not-prefix-based ()
  "An external command with a Herdr-looking prefix is not owned."
  (let ((directory (make-temp-file "herdr-visibility-ext-" t)))
    (unwind-protect
        (let ((file (expand-file-name "external.el" directory)))
          (with-temp-file file
            (insert ";;; external.el --- test -*- lexical-binding: t; -*-\n"
                    "(defun herdr-external-command () (interactive))\n"
                    "(defun herdr-external-mode () (interactive))\n"
                    "(provide 'herdr-visibility-external)\n"))
          (load file nil t)
          (should-not (herdr-commands-visibility--owned-command-p
                       'herdr-external-command))
          (herdr-test-visibility--with-clean-filter
            (lambda ()
              (let ((buffer (current-buffer)))
                (should (herdr-test-visibility--visible-command-p
                         'herdr-external-command buffer))
                (should (herdr-test-visibility--visible-command-p
                         'herdr-external-mode buffer))))))
      (delete-directory directory t))))

(ert-deftest herdr-test-visibility-respects-existing-predicate ()
  "Existing user predicates still decide non-Herdr and public commands."
  (herdr-test-visibility--with-saved-filter
    (lambda ()
      (herdr-commands-visibility-uninstall)
      (let ((buffer (current-buffer))
            (custom
             (lambda (symbol _buffer)
               (not (memq symbol
                          '(alita-herdr-space-new
                            find-file
                            herdr-external-command))))))
        (setq read-extended-command-predicate custom)
        (herdr-commands-visibility-install)
        ;; Public command still must pass the original predicate.
        (should-not (herdr-test-visibility--visible-command-p
                     'alita-herdr-space-new buffer))
        (should (herdr-test-visibility--visible-command-p
                 'alita-herdr-tab-select buffer))
        ;; Non-Herdr commands are delegated unchanged.
        (should-not (herdr-test-visibility--visible-command-p
                     'find-file buffer))
        (should-not (herdr-test-visibility--visible-command-p
                     'herdr-external-command buffer))
        (should (herdr-test-visibility--visible-command-p
                 'other-window buffer))
        ;; Internal commands remain hidden even when the original allows them.
        (should-not (herdr-test-visibility--visible-command-p
                     'herdr-internal-layout-mode-enable buffer))
        ;; Removing only Herdr's filter restores the user's exact predicate.
        (herdr-commands-visibility-uninstall)
        (should (eq read-extended-command-predicate custom))
        (should-not (herdr-test-visibility--visible-command-p
                     'alita-herdr-space-new buffer))
        (should (herdr-test-visibility--visible-command-p
                 'alita-herdr-tab-select buffer))))))

(ert-deftest herdr-test-visibility-composes-with-other-wrappers ()
  "Install/uninstall only add or remove Herdr's piece of the predicate."
  (herdr-test-visibility--with-saved-filter
    (lambda ()
      (herdr-commands-visibility-uninstall)
      (let ((buffer (current-buffer))
            (base (lambda (_symbol _buffer) t))
            (hidden 'alita-herdr-start))
        (setq read-extended-command-predicate base)
        (add-function :around (var read-extended-command-predicate)
                      #'herdr-test-visibility--other-wrapper)
        (herdr-commands-visibility-install)
        (herdr-commands-visibility-install)
        (should (herdr-commands-visibility-installed-p))
        (should-not (herdr-test-visibility--visible-command-p hidden buffer))
        (should (herdr-test-visibility--visible-command-p
                 'alita-herdr-stop buffer))
        (should (herdr-test-visibility--visible-command-p
                 'other-window buffer))
        (herdr-commands-visibility-uninstall)
        (should-not (herdr-commands-visibility-installed-p))
        ;; The other package's wrapper remains active and the base survives.
        (should-not (herdr-test-visibility--visible-command-p hidden buffer))
        (should (herdr-test-visibility--visible-command-p
                 'alita-herdr-stop buffer))
        (remove-function (var read-extended-command-predicate)
                         #'herdr-test-visibility--other-wrapper)
        (should (eq read-extended-command-predicate base))))))

(ert-deftest herdr-test-visibility-unload-and-reload ()
  "Unloading the visibility feature restores the predicate; reloading works."
  (let* ((root (herdr-test--project-root))
         (emacs (expand-file-name invocation-name invocation-directory))
         (output (generate-new-buffer " *Herdr visibility child*"))
         (script
          (format
           "(progn
              (setq read-extended-command-predicate nil)
              (require 'herdr-commands-public)
              (unless (and (= (length (herdr-commands-public-command-symbols)) 23)
                           (not (featurep 'herdr-emacs))
                           (not (featurep 'herdr-app))
                           (not (featurep 'ghostel))
                           (not (featurep 'herdr-terminal-engine))
                           (not (fboundp 'herdr-internal-layout-mode-enable)))
                (error \"Unexpected before-frontend state\"))
              (let ((buffer (current-buffer)))
                (dolist (symbol (herdr-commands-public-command-symbols))
                  (unless (and (commandp symbol)
                               (funcall read-extended-command-predicate
                                        symbol buffer))
                    (error \"Public command hidden before frontend: %%S\"
                           symbol)))
                (unless (funcall read-extended-command-predicate
                                 'find-file buffer)
                  (error \"Non-Herdr command was filtered\")))
              (require 'herdr-emacs)
              (unless (and (featurep 'herdr-emacs)
                           (featurep 'herdr-commands-internal)
                           (fboundp 'herdr-internal-layout-mode-enable))
                (error \"Frontend/internal commands did not load\"))
              (let ((buffer (current-buffer))
                    (visible nil))
                (mapatoms
                 (lambda (symbol)
                   (when (and (commandp symbol)
                              (herdr-commands-visibility--owned-command-p
                               symbol)
                              (funcall read-extended-command-predicate
                                       symbol buffer))
                     (push symbol visible))))
                (unless (equal (sort visible #'string<)
                               (sort (herdr-commands-public-command-symbols)
                                     #'string<))
                  (error \"After-load M-x set differs: %%S\" visible))
                (dolist (symbol '(herdr-internal-layout-mode-enable
                                  herdr-internal-side-window-help
                                  alita-herdr-layout-mode
                                  herdr-file-tree-mode))
                  (when (funcall read-extended-command-predicate
                                 symbol buffer)
                    (error \"Internal command visible: %%S\" symbol))))
              (unload-feature 'herdr-commands-visibility t)
              (unless (null read-extended-command-predicate)
                (error \"Unload did not restore the predicate: %%S\"
                       read-extended-command-predicate))
              (load (locate-library \"herdr-commands-visibility\") nil t)
              (unless (herdr-commands-visibility-installed-p)
                (error \"Reload did not reinstall the filter\"))
              (princ \"VISIBILITY CHILD PASS\\n\"))")))
    (unwind-protect
        (progn
          (unless (zerop
                   (call-process
                    emacs nil output nil
                    "-Q" "--batch"
                    "-L" (expand-file-name "src" root)
                    "-L" (expand-file-name "src/commands" root)
                    "--eval" script))
            (ert-fail
             (format "Visibility child failed:\n%s"
                     (with-current-buffer output
                       (buffer-string)))))
          (with-current-buffer output
            (goto-char (point-min))
            (should (search-forward "VISIBILITY CHILD PASS" nil t))))
      (when (buffer-live-p output)
        (kill-buffer output)))))

;;; herdr-commands-visibility-tests.el ends here
