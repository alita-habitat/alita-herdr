;;; herdr-layout-side-window.el --- Herdr Side Window -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Commentary:

;; Unified entry for the Herdr Side Window module.
;;
;; The module is split by responsibility:
;;
;;   herdr-layout-side-window-model     pure model and stable hits
;;   herdr-layout-side-window-render    faces, optional icons and renderers
;;   herdr-layout-side-window-commands  modes, keyboard, mouse and UI actions
;;
;; Callers require only this entry.  The Side Window owns no Layout,
;; Session, Runtime or Terminal state and never moves focus on refresh.

;;; Code:

(require 'herdr-layout-side-window-model)
(require 'herdr-layout-side-window-render)
(require 'herdr-layout-side-window-commands)

(provide 'herdr-layout-side-window)
;;; herdr-layout-side-window.el ends here
