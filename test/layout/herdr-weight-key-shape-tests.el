;;; herdr-weight-key-shape-tests.el --- document weight key shape tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Coverage for the shape of a document `size.weight' entry as it reaches
;; the Pane Host.  A JSON object parses into an alist with symbol keys, so
;; the weight lookup must accept a symbol key (`weight'), a string key
;; ("weight") and a plist (`:weight').  Anything else - no size, `px' only,
;; a non-numeric share, zero or a negative share - counts as the default
;; weight 1.
;;
;; The end-to-end case goes through the real document path (JSON text ->
;; shared model -> Pane projection -> Pane Host render) with the shared
;; document shape row[block 146, column 59[block 1, block 5]] and asserts
;; the measured geometry follows those shares.  Rendering the same node a
;; second time leaves sizes and Window objects untouched.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-layout)
(require 'herdr-layout-pane-host)
(require 'herdr-session-shared-model)
(require 'herdr-session-pane-projection)

(defconst herdr-weight-key--json
  (concat
   "{\"version\":1,\"spaces\":[{\"id\":\"space1\",\"name\":\"Space 1\","
   "\"folder\":\"/tmp\",\"tabs\":[{\"id\":\"tab1\",\"name\":\"main\","
   "\"root\":{\"id\":\"row-root\",\"type\":\"row\",\"children\":["
   "{\"id\":\"pane-a\",\"type\":\"block\",\"size\":{\"weight\":146},"
   "\"content\":{\"terminal\":\"term-a\"}},"
   "{\"id\":\"column-root\",\"type\":\"column\",\"size\":{\"weight\":59},"
   "\"children\":["
   "{\"id\":\"pane-b\",\"type\":\"block\",\"size\":{\"weight\":1},"
   "\"content\":{\"terminal\":\"term-b\"}},"
   "{\"id\":\"pane-c\",\"type\":\"block\",\"size\":{\"weight\":5},"
   "\"content\":{\"terminal\":\"term-c\"}}]}]}}]}]}")
  "Herdr App document text with the row[146, column 59[1, 5]] shape.")

(defun herdr-weight-key--document (json)
  "Return a Session document plist wrapping normalized JSON."
  (list :machine-id "core-weight-key-test"
        :name "herdr-app"
        :status 'ready
        :version 1
        :shared-model (herdr-session-shared-model-normalize json)))

(defun herdr-weight-key--root (json)
  "Return JSON's projected Tab root node."
  (let* ((projection
          (herdr-session-pane-projection-build
           (list (herdr-weight-key--document json)) nil nil))
         (space (car (plist-get projection :spaces)))
         (tab (car (plist-get space :tabs))))
    (plist-get tab :root)))

(defun herdr-weight-key--with-frame (width height function)
  "Call FUNCTION with a clean frame sized WIDTH by HEIGHT, then restore it."
  (let* ((frame (selected-frame))
         (configuration (current-window-configuration))
         (original-width (frame-width frame))
         (original-height (frame-height frame)))
    (unwind-protect
        (progn
          (delete-other-windows)
          (set-frame-size frame width height)
          (funcall function frame))
      (herdr-layout-pane-host-forget-applied-weights frame)
      (herdr-layout-pane-host-forget-applied-geometry frame)
      (when (frame-live-p frame)
        (set-frame-size frame original-width original-height))
      (set-window-configuration configuration)
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (eq herdr-layout-pane-host-placeholder-role 'placeholder)
            (kill-buffer buffer)))))))

(defun herdr-weight-key--render (frame node)
  "Render NODE into FRAME without Terminal buffers."
  (herdr-layout-pane-host-render
   frame node
   :terminal-buffer-function (lambda (_terminal-key) nil)))

(defun herdr-weight-key--leaves (frame)
  "Return FRAME's measured Pane Host geometry leaves in structural order."
  (let (leaves)
    (cl-labels ((walk (node)
                  (if (plist-get node :type)
                      (mapc #'walk (plist-get node :children))
                    (push node leaves))))
      (when-let* ((geometry
                   (herdr-layout-pane-host-frame-geometry frame)))
        (walk geometry)))
    (nreverse leaves)))

(defun herdr-weight-key--sizes (frame)
  "Return FRAME's leaf (WIDTH . HEIGHT) pairs in structural order."
  (mapcar (lambda (leaf)
            (cons (plist-get leaf :width)
                  (plist-get leaf :height)))
          (herdr-weight-key--leaves frame)))

(defun herdr-weight-key--close-p (actual expected tolerance)
  "Return non-nil when ACTUAL is within TOLERANCE of EXPECTED."
  (<= (abs (- (float actual) (float expected))) tolerance))

;;;; The weight lookup accepts every documented key shape

(ert-deftest herdr-weight-key-symbol-string-and-plist-share ()
  "A symbol, string or plist `weight' key all read the same share."
  (should (= 146
             (herdr-layout-pane-host--node-weight
              (list :id "a" :size '((weight . 146))))))
  (should (= 146
             (herdr-layout-pane-host--node-weight
              (list :id "a" :size '(("weight" . 146))))))
  (should (= 146
             (herdr-layout-pane-host--node-weight
              (list :id "a" :size '(:weight 146))))))

(ert-deftest herdr-weight-key-unusable-share-falls-back-to-default ()
  "Everything but a positive numeric `weight' counts as the default share."
  (let ((default herdr-layout-pane-host-default-weight))
    (should (= default
               (herdr-layout-pane-host--node-weight (list :id "a"))))
    (should (= default
               (herdr-layout-pane-host--node-weight
                (list :id "a" :size '((px . 120))))))
    (should (= default
               (herdr-layout-pane-host--node-weight
                (list :id "a" :size '(("weight" . "146"))))))
    (should (= default
               (herdr-layout-pane-host--node-weight
                (list :id "a" :size '((weight . 0))))))
    (should (= default
               (herdr-layout-pane-host--node-weight
                (list :id "a" :size '(("weight" . -3))))))))

;;;; JSON document text reaches the Window tree

(ert-deftest herdr-weight-key-json-document-ratio-reaches-windows ()
  "A parsed JSON document applies 146:59 across and 1:5 down."
  (herdr-weight-key--with-frame
    200 40
    (lambda (frame)
      (herdr-weight-key--render frame (herdr-weight-key--root
                                       herdr-weight-key--json))
      (should (= 3 (length (herdr-layout-pane-host-windows frame))))
      (let* ((sizes (herdr-weight-key--sizes frame))
             (leaf-a (nth 0 sizes))
             (leaf-b (nth 1 sizes))
             (leaf-c (nth 2 sizes))
             (w-a (car leaf-a))
             (w-b (car leaf-b))
             (h-b (cdr leaf-b))
             (h-c (cdr leaf-c))
             (total-width (+ w-a w-b))
             (total-height (+ h-b h-c))
             (expected-a (round (/ (* total-width 146.0) 205.0)))
             (expected-b (round (/ (* total-height 1.0) 6.0))))
        ;; The row splits 146:59 of the measured total width.
        (should (herdr-weight-key--close-p
                 w-a expected-a 1))
        (should (herdr-weight-key--close-p
                 (/ (float w-a) total-width) (/ 146.0 205.0) 0.02))
        (should (herdr-weight-key--close-p
                 (/ (float w-b) total-width) (/ 59.0 205.0) 0.02))
        ;; The inner column splits 1:5 of its measured total height.
        (should (herdr-weight-key--close-p
                 h-b expected-b 1))
        (should (herdr-weight-key--close-p
                 (/ (float h-b) total-height) (/ 1.0 6.0) 0.05))
        (should (herdr-weight-key--close-p
                 (/ (float h-c) total-height) (/ 5.0 6.0) 0.05))))))

(ert-deftest herdr-weight-key-repeat-render-keeps-windows-and-sizes ()
  "Rendering the same node again changes no size and no Window object."
  (herdr-weight-key--with-frame
    200 40
    (lambda (frame)
      (let* ((node (herdr-weight-key--root herdr-weight-key--json))
             (frame-size (cons (frame-width frame) (frame-height frame))))
        (herdr-weight-key--render frame node)
        (let ((windows (herdr-layout-pane-host-windows frame))
              (geometry (herdr-layout-pane-host-frame-geometry frame))
              (sizes (herdr-weight-key--sizes frame)))
          (herdr-weight-key--render frame node)
          (should (equal windows
                         (herdr-layout-pane-host-windows frame)))
          (should (equal geometry
                         (herdr-layout-pane-host-frame-geometry frame)))
          (should (equal sizes (herdr-weight-key--sizes frame)))
          (should (equal frame-size
                         (cons (frame-width frame)
                               (frame-height frame)))))))))

;;; herdr-weight-key-shape-tests.el ends here
