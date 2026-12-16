;;; herdr-cache-benchmark.el --- Measure loaded frontend code -*- lexical-binding: t; -*-

;; Load in a fresh Emacs with the desired load path and call
;; `herdr-cache-benchmark'.  This never connects to Herdr Core.
(require 'benchmark)
(defun herdr-cache-benchmark ()
  "Report the first load, function implementation types and five hot timings."
  (let ((start (float-time)))
    (require 'herdr-emacs)
    (princ (format "FIRST %.6f\n" (- (float-time) start))))
  (require 'alita-file-tree nil t)
  (require 'ghostel)
  (princ (format "EMACS %s %S\n" emacs-version
                 (when (boundp 'native-comp-eln-load-path)
                   (car native-comp-eln-load-path))))
  (dolist (sym '(herdr-emacs--setup-load-path herdr-layout-ui-p
                 herdr-layout-side-window-format-age herdr-transport-p
                 alita-file-tree-mode ghostel-mode))
    (let ((fn (symbol-function sym)))
      (princ (format "%S %S native=%S byte=%S\n"
                     sym (symbol-file sym 'defun)
                     (and (fboundp 'native-comp-function-p)
                          (native-comp-function-p fn))
                     (byte-code-function-p fn)))))
  (dotimes (_ 5)
    (garbage-collect)
    (princ (format "HOT %S\n"
                   (benchmark-run 200000
                     (herdr-layout-side-window-format-age 1700000000000 1700000010000))))))
