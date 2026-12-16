;;; herdr-ghostel-display-tests.el --- Herdr Ghostel display tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise the standalone Herdr Ghostel display module with real Ghostel
;; major-mode buffers.  The module owns terminal grid spacing only; concrete
;; fonts must continue to come from the user's default face and fontset.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-ghostel-display)
(require 'herdr-ghostel-test-env)

(defvar ghostel-line-spacing)
(declare-function ghostel-mode "ghostel" ())

(defun herdr-ghostel-display-test--load-ghostel ()
  "Load the pinned Ghostel checkout without shadowing built-in `compile'."
  (herdr-ghostel-test-add-load-path)
  (let ((load-path
         (cl-remove-if
          (lambda (path)
            (equal (file-name-as-directory (expand-file-name path))
                   herdr-ghostel-test-test-directory))
          load-path)))
    (require 'ghostel)))

(defun herdr-ghostel-display-test--ghostel-buffer (name)
  "Return a buffer named NAME in `ghostel-mode'."
  (herdr-ghostel-display-test--load-ghostel)
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (ghostel-mode))
    buffer))

(defun herdr-ghostel-display-test--kill (buffers)
  "Unconfigure and kill BUFFERS."
  (dolist (buffer buffers)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (herdr-ghostel-display-unconfigure-buffer))
      (kill-buffer buffer))))

(ert-deftest herdr-test-ghostel-display-configures-spacing-only ()
  "A Herdr Ghostel buffer gets zero line spacing and no face override."
  (let ((buffer (herdr-ghostel-display-test--ghostel-buffer
                 " *Herdr Terminal display-test*"))
        default-family-before
        remapping-before)
    (unwind-protect
        (with-current-buffer buffer
          (setq default-family-before
                (face-attribute 'default :family nil 'default)
                remapping-before (copy-tree face-remapping-alist))
          (should (herdr-ghostel-display-herdr-buffer-p))
          (should-not (herdr-ghostel-display-configured-p))
          (setq-local line-spacing 9)
          (should (herdr-ghostel-display-configure-buffer))
          (should (herdr-ghostel-display-configured-p))
          (should (eql 0 line-spacing))
          (should (eql 0 (herdr-ghostel-display-buffer-line-spacing)))
          ;; The module neither changes the default face nor adds a face remap.
          (should (equal (face-attribute 'default :family nil 'default)
                         default-family-before))
          (should (equal face-remapping-alist remapping-before))
          (let ((state (herdr-ghostel-display-buffer-state)))
            (should (eq buffer (plist-get state :buffer)))
            (should (eq t (plist-get state :configured)))
            (should (eql 0 (plist-get state :line-spacing)))
            (should-not (plist-member state :family))
            (should-not (plist-member state :face)))
          (should (herdr-ghostel-display-unconfigure-buffer))
          (should-not (herdr-ghostel-display-configured-p))
          (should (eql 9 line-spacing))
          (should-not (herdr-ghostel-display-unconfigure-buffer)))
      (herdr-ghostel-display-test--kill (list buffer)))))

(ert-deftest herdr-test-ghostel-display-buffer-local-policy-is-isolated ()
  "Spacing policy in one Herdr buffer cannot leak into another."
  (let ((configured (herdr-ghostel-display-test--ghostel-buffer
                     " *Herdr Terminal configured*"))
        (unconfigured (herdr-ghostel-display-test--ghostel-buffer
                       " *Herdr terminal unconfigured*")))
    (unwind-protect
        (progn
          (with-current-buffer configured
            (setq-local line-spacing 8)
            (should (herdr-ghostel-display-configure-buffer)))
          (with-current-buffer unconfigured
            (should-not (herdr-ghostel-display-configured-p))
            (should (eql 0 line-spacing))))
      (herdr-ghostel-display-test--kill
       (list configured unconfigured)))))

(ert-deftest herdr-test-ghostel-display-non-herdr-buffers-untouched ()
  "Ordinary, File Tree and non-Herdr Ghostel buffers stay unchanged."
  (let ((ordinary (generate-new-buffer "herdr-ghostel-display-ordinary"))
        (file-tree (generate-new-buffer "*File Tree*"))
        (ghostel (herdr-ghostel-display-test--ghostel-buffer
                  "*ghostel display test*")))
    (unwind-protect
        (progn
          (with-current-buffer ordinary
            (setq-local line-spacing 4)
            (should-not (herdr-ghostel-display-herdr-buffer-p))
            (should-not (herdr-ghostel-display-configure-buffer))
            (should (eql 4 line-spacing)))
          (with-current-buffer file-tree
            (setq-local line-spacing 3)
            (should-not (herdr-ghostel-display-herdr-buffer-p))
            (should-not (herdr-ghostel-display-configure-buffer))
            (should (eql 3 line-spacing)))
          (with-current-buffer ghostel
            (should (derived-mode-p 'ghostel-mode))
            (should-not (herdr-ghostel-display-herdr-buffer-p))
            (setq-local line-spacing 5)
            (should-not (herdr-ghostel-display-configure-buffer))
            (should (eql 5 line-spacing))
            (should-not (herdr-ghostel-display-configured-p))))
      (herdr-ghostel-display-test--kill
       (list ordinary file-tree ghostel)))))

(ert-deftest herdr-test-ghostel-display-lifecycle-is-idempotent ()
  "Repeated configure/unconfigure changes spacing once and restores it."
  (let ((ghostel-line-spacing 6))
    (let ((buffer (herdr-ghostel-display-test--ghostel-buffer
                   " *Herdr terminal idempotent*")))
      (unwind-protect
          (with-current-buffer buffer
            (should (eql 6 line-spacing))
            (should (herdr-ghostel-display-configure-buffer))
            (should (herdr-ghostel-display-configure-buffer))
            (should (eql 0 line-spacing))
            (should (= 6 ghostel-line-spacing))
            (should (herdr-ghostel-display-unconfigure-buffer))
            (should-not (herdr-ghostel-display-unconfigure-buffer))
            (should (eql 6 line-spacing))
            (should (= 6 ghostel-line-spacing)))
        (herdr-ghostel-display-test--kill (list buffer))))))

(ert-deftest herdr-test-ghostel-display-follows-user-font-policy ()
  "The module owns no concrete font face, family or fontset mapping."
  (herdr-ghostel-display-test--load-ghostel)
  (should-not (boundp 'herdr-ghostel-display-font-family))
  (should-not (boundp 'herdr-ghostel-display-latin-font-family))
  (should-not (boundp 'herdr-ghostel-display-cjk-font-family))
  (should-not (boundp 'herdr-ghostel-display-face))
  (should-not (fboundp 'herdr-ghostel-display-face-family))
  (should-not (fboundp 'herdr-ghostel-display-buffer-face-family))
  (should-error (herdr-ghostel-display-configure-buffer "no-such-buffer")
                :type 'herdr-ghostel-display-error))

;;; herdr-ghostel-display-tests.el ends here
