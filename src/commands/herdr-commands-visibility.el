;;; herdr-commands-visibility.el --- M-x visibility for Herdr commands -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Herdr owns the M-x visibility policy for commands defined by this
;; package.  It composes with the user's `read-extended-command-predicate'
;; through nadvice on the variable, never by replacing the predicate or by
;; enabling `command-completion-default-include-p' globally.
;;
;; A command belongs to Herdr when its function definition (including an
;; autoload target) lives inside this package's source tree.  Name prefixes
;; are deliberately not used: an unrelated package may define a command
;; named `herdr-something', and an internal Herdr command must stay hidden
;; even when a future name does not follow the current prefix convention.
;; Every package-owned command is hidden by default.  Only the public
;; whitelist from the Commands registry (plus the small set of public
;; lifecycle/help commands) is visible, and those must still pass the
;; user's original predicate.

;;; Code:

(require 'cl-lib)
(require 'herdr-commands)

(defvar herdr-commands-visibility--source-roots nil
  "Canonical directories containing the loaded Herdr package sources.")

(defvar herdr-commands-visibility--ownership-cache
  (make-hash-table :test #'eq)
  "Cache mapping command symbols to (SYMBOL-FILE . OWNED-P).")

(defun herdr-commands-visibility--discover-source-roots ()
  "Return canonical directories that contain the loaded Herdr package."
  (let (roots)
    (dolist (feature '("herdr-commands" "herdr-emacs"))
      (when-let* ((library (locate-library feature)))
        (let* ((file (file-truename library))
               (directory (file-name-directory file)))
          (push directory roots)
          (when (equal (file-name-nondirectory
                        (directory-file-name directory))
                       "commands")
            (push (file-name-directory
                   (directory-file-name directory))
                  roots)))))
    (delete-dups
     (mapcar (lambda (root)
               (file-name-as-directory (file-truename root)))
             (cl-remove-if-not #'file-directory-p roots)))))

(defun herdr-commands-visibility--owned-command-p (symbol)
  "Return non-nil when SYMBOL is defined by the Herdr Emacs package.
The namespace prefix is only a fast necessary condition; ownership is
always decided by the definition file so external commands with a
Herdr-looking prefix stay unaffected."
  (and (string-match-p "\\`\\(?:alita-\\)?herdr-" (symbol-name symbol))
       (let* ((file (symbol-file symbol 'defun))
              (cached (gethash symbol
                               herdr-commands-visibility--ownership-cache)))
         (if (and cached (equal (car cached) file))
             (cdr cached)
           (let ((owned
                  (and file
                       (let ((true-file
                              (file-truename (expand-file-name file))))
                         (cl-some
                          (lambda (root)
                            (string-prefix-p root true-file))
                          herdr-commands-visibility--source-roots)))))
             (puthash symbol (cons file owned)
                      herdr-commands-visibility--ownership-cache)
             owned)))))

(defun herdr-commands-visibility--predicate (original symbol buffer)
  "Filter SYMBOL for M-x in BUFFER while preserving ORIGINAL.
Non-Herdr commands are decided solely by ORIGINAL.  Package-owned
commands are visible only when listed by the public Commands whitelist,
and a public command must also pass ORIGINAL."
  (if (herdr-commands-visibility--owned-command-p symbol)
      (and (herdr-commands-public-command-p symbol)
           (or (null original)
               (funcall original symbol buffer)))
    (if (functionp original)
        (funcall original symbol buffer)
      t)))

;;;###autoload
(defun herdr-commands-visibility-install ()
  "Install Herdr's composed M-x filter on `read-extended-command-predicate'."
  (setq herdr-commands-visibility--source-roots
        (herdr-commands-visibility--discover-source-roots))
  (clrhash herdr-commands-visibility--ownership-cache)
  (add-function :around (var read-extended-command-predicate)
                #'herdr-commands-visibility--predicate)
  t)

(defun herdr-commands-visibility-uninstall ()
  "Remove only Herdr's piece of `read-extended-command-predicate'."
  (remove-function (var read-extended-command-predicate)
                   #'herdr-commands-visibility--predicate)
  t)

(defun herdr-commands-visibility-installed-p ()
  "Return non-nil when Herdr's M-x filter is installed."
  (and (boundp 'read-extended-command-predicate)
       (advice-function-member-p
        #'herdr-commands-visibility--predicate
        read-extended-command-predicate)))

(defun herdr-commands-visibility-unload-function ()
  "Remove Herdr's M-x filter when this feature is unloaded."
  (herdr-commands-visibility-uninstall)
  nil)

(herdr-commands-visibility-install)

(provide 'herdr-commands-visibility)
;;; herdr-commands-visibility.el ends here
