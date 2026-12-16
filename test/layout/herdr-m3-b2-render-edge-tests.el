;;; herdr-m3-b2-render-edge-tests.el --- M3-B2 render edge tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Supplement the frozen M3-B2 rendering contract with safe fallback text
;; and Terminal-only Agent matching.

;;; Code:

(require 'ert)
(require 'herdr-layout)

(defun herdr-m3-b2-render--agent (address title status-word)
  "Return an Agent at ADDRESS with TITLE and STATUS-WORD."
  (list :key address
        :terminal-address address
        :title title
        :status-word status-word))

(defun herdr-m3-b2-render--space (name tabs)
  "Return a Space entry named NAME containing TABS."
  (list :machine-id "core-edge"
        :space-id "space-edge"
        :name name
        :tabs tabs))

(defun herdr-m3-b2-render--render-string (model)
  "Return MODEL's rendered buffer contents."
  (let ((buffer (generate-new-buffer " *herdr-b2-edge-render*")))
    (unwind-protect
        (progn
          (herdr-layout-side-window-render buffer model)
          (with-current-buffer buffer
            (buffer-substring-no-properties (point-min) (point-max))))
      (kill-buffer buffer))))

(ert-deftest herdr-m3-b2-edge-empty-space-name-falls-back ()
  "An empty Space name has a safe first-line fallback."
  (let* ((space-key
          (herdr-layout-space-key "core-edge" "space-edge"))
         (model
          (herdr-layout-side-window-view-model
           space-key
           (herdr-m3-b2-render--space "" nil)
           nil
           nil)))
    (should (equal "Unnamed Space" (plist-get model :space-name)))
    (should
     (string-prefix-p
      "Unnamed Space\n"
      (herdr-m3-b2-render--render-string model)))))

(ert-deftest herdr-m3-b2-edge-empty-agent-title-and-status-fall-back ()
  "Empty Agent title and status words render safe fallback text."
  (let* ((model
          (list :space-key
                (herdr-layout-space-key "core-edge" "space-edge")
                :space-name "Edge"
                :active-tab-key nil
                :tabs nil
                :agents
                (list
                 (herdr-m3-b2-render--agent
                  "term-edge" "" ""))))
         (text (herdr-m3-b2-render--render-string model)))
    (should (string-match-p "Untitled Agent" text))
    (should (string-match-p "unknown" text))))

(ert-deftest herdr-m3-b2-edge-non-terminal-panes-never-match-agents ()
  "Only Terminal Pane references admit Agents into the model."
  (let* ((space-key
          (herdr-layout-space-key "core-edge" "space-edge"))
         (entry
          (herdr-m3-b2-render--space
           "Edge"
           (list
            (list
             :tab-id "tab-edge"
             :name "main"
             :panes
             (list
              (list :key "terminal-pane"
                    :content
                    (list :type 'terminal
                          :terminal "term-terminal"))
              (list :key "mod-pane"
                    :content
                    (list :type 'mod
                          :terminal "term-mod")))))))
         (agents
          (list
           (herdr-m3-b2-render--agent "term-mod" "Mod" "idle")
           (herdr-m3-b2-render--agent "term-terminal" "Terminal" "working")
           (herdr-m3-b2-render--agent "term-absent" "Absent" "idle")))
         (model
          (herdr-layout-side-window-view-model
           space-key entry nil agents)))
    (should
     (equal '("term-terminal")
            (mapcar
             (lambda (agent) (plist-get agent :terminal-address))
             (plist-get model :agents))))))

(provide 'herdr-m3-b2-render-edge-tests)
;;; herdr-m3-b2-render-edge-tests.el ends here
