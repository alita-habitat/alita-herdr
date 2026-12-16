;;; herdr-session-shared-model-tests.el --- Shared document model tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Verify the pure Herdr App document parser, Node representation, content
;; preservation, ordering and Terminal reference collection.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'herdr-session-shared-model)
(require 'herdr-test-helper)

(defun herdr-test-shared-model--fixture (name)
  "Return fixture NAME from test/fixtures."
  (expand-file-name
   (concat "test/fixtures/herdr-app-" name ".json")
   (herdr-test--project-root)))

(defun herdr-test-shared-model--read (name)
  "Return fixture NAME's text."
  (with-temp-buffer
    (insert-file-contents
     (herdr-test-shared-model--fixture name))
    (buffer-substring-no-properties
     (point-min) (point-max))))

(ert-deftest herdr-test-shared-model-empty-documents-have-no-defaults ()
  "Null and explicit empty documents normalize to empty spaces."
  (dolist (value (list nil "{}" "{\"spaces\":[]}"))
    (let ((model
           (herdr-session-shared-model-normalize value)))
      (should (eq (plist-get model :schema)
                  'herdr-app-document))
      (should-not (plist-get model :spaces))
      (should
       (equal []
              (cdr
               (assoc-string
                "spaces"
                (herdr-session-shared-model-parse
                 (herdr-session-shared-model-serialize
                  model))))))
      (should-not
       (herdr-session-shared-model-terminal-references model)))))

(ert-deftest herdr-test-shared-model-single-and-multi-tab-order ()
  "Space, Tab, child order and Node identity survive normalization."
  (let* ((single
          (herdr-session-shared-model-normalize
           (herdr-test-shared-model--read
            "single-terminal")))
         (space (car (plist-get single :spaces)))
         (tab (car (plist-get space :tabs)))
         (root (plist-get tab :root))
         (pane (car (plist-get root :children)))
         (multi
          (herdr-session-shared-model-normalize
           (herdr-test-shared-model--read "multi-tab")))
         (tabs
          (plist-get
           (car (plist-get multi :spaces)) :tabs)))
    (should (equal "space-main" (plist-get space :id)))
    (should (equal "tab-main" (plist-get tab :id)))
    (should (eq (plist-get root :type) 'row))
    (should (eq (plist-get pane :type) 'block))
    (should (plist-get pane :pane-p))
    (should (eq (plist-get
                 (plist-get pane :content) :type)
                'terminal))
    (should (equal '("tab-one" "tab-two")
                   (mapcar (lambda (item)
                             (plist-get item :id))
                           tabs)))
    (should (equal '("pane-two" "pane-three")
                   (mapcar
                    (lambda (item) (plist-get item :id))
                    (plist-get
                     (plist-get (cadr tabs) :root)
                     :children))))))

(ert-deftest herdr-test-shared-model-mod-is-a-node-not-terminal ()
  "Mod Pane keeps props and contributes no Terminal reference."
  (let* ((model
          (herdr-session-shared-model-normalize
           (herdr-test-shared-model--read "mod")))
         (pane
          (car
           (plist-get
            (plist-get
             (car
              (plist-get
               (car (plist-get model :spaces)) :tabs))
             :root)
            :children)))
         (content (plist-get pane :content)))
    (should (eq (plist-get pane :type) 'block))
    (should (eq (plist-get content :type) 'mod))
    (should (equal "notes" (plist-get content :mod)))
    (should (equal "not-a-reference"
                   (cdr
                    (assoc-string
                     "terminal"
                     (plist-get content :props)))))
    (should (equal "dark"
                   (cdr
                    (assoc-string
                     "theme"
                     (plist-get content :props)))))
    (should-not
     (herdr-session-shared-model-terminal-references model))))

(ert-deftest herdr-test-shared-model-unknown-fields-roundtrip ()
  "All unknown fields survive normalize/serialize at each schema level."
  (let* ((text
          (herdr-test-shared-model--read "unknown"))
         (model
          (herdr-session-shared-model-normalize text))
         (serialized
          (herdr-session-shared-model-serialize model))
         (parsed
          (herdr-session-shared-model-parse serialized))
         (space
          (car (plist-get model :spaces)))
         (tab
          (car (plist-get space :tabs)))
         (root (plist-get tab :root))
         (pane (car (plist-get root :children)))
         (content (plist-get pane :content)))
    (should (equal (herdr-session-shared-model-parse text)
                   parsed))
    (should (equal 3
                   (cdr
                    (assoc-string
                     "revision"
                     (cdr
                      (assoc-string
                       "document_future" parsed))))))
    (should (plist-get space :unknown))
    (should (plist-get tab :unknown))
    (should (plist-get root :unknown))
    (should (plist-get pane :unknown))
    (should (plist-get content :unknown))))

(ert-deftest herdr-test-shared-model-terminal-references-are-ordered ()
  "Terminal references follow Space, Tab and depth-first Node order."
  (let* ((model
          (herdr-session-shared-model-normalize
           (herdr-test-shared-model--read "multi-tab")))
         (references
          (herdr-session-shared-model-terminal-references
           model)))
    (should
     (equal '((:space-id "space-work" :tab-id "tab-one"
               :pane-id "pane-one" :node-id "pane-one"
               :terminal "t1")
              (:space-id "space-work" :tab-id "tab-two"
               :pane-id "pane-two" :node-id "pane-two"
               :terminal "t2")
              (:space-id "space-work" :tab-id "tab-two"
               :pane-id "pane-three" :node-id "pane-three"
               :terminal "t3"))
            references))))

(ert-deftest herdr-test-shared-model-missing-fields-use-rust-defaults ()
  "A Tab without root gets an empty row and no invented Pane."
  (let* ((model
          (herdr-session-shared-model-normalize
           "{\"spaces\":[{\"id\":\"s\",\"tabs\":[{\"id\":\"t\"}]}]}"))
         (root
          (plist-get
           (car
            (plist-get
             (car (plist-get model :spaces)) :tabs))
           :root)))
    (should (equal "" (plist-get root :id)))
    (should (eq (plist-get root :type) 'row))
    (should-not (plist-get root :children))))

(ert-deftest herdr-test-shared-model-layout-node-fields-and-floating ()
  "Stack active, hidden, size, title and floating blocks are normalized."
  (let* ((model
          (herdr-session-shared-model-normalize
           (concat
            "{\"spaces\":[{\"id\":\"s\",\"tabs\":[{\"id\":\"t\","
            "\"root\":{\"id\":\"root\",\"type\":\"stack\","
            "\"active\":\"p2\",\"hidden\":false,"
            "\"size\":{\"weight\":2},\"min\":10,\"max\":80,"
            "\"title\":\"stack\",\"children\":["
            "{\"id\":\"p1\",\"type\":\"block\",\"hidden\":true,"
            "\"size\":{\"weight\":1},\"content\":"
            "{\"terminal\":\"t1\"}},"
            "{\"id\":\"p2\",\"type\":\"block\",\"title\":\"main\","
            "\"content\":{\"terminal\":\"t2\"}}],"
            "\"floating\":[{\"id\":\"f1\",\"content\":"
            "{\"terminal\":\"t3\"},\"edge\":\"left\","
            "\"align\":\"center\",\"peek\":52,"
            "\"future_float\":\"keep\"}]}}]}]}")))
         (tab
          (car (plist-get
                (car (plist-get model :spaces)) :tabs)))
         (root (plist-get tab :root))
         (first (car (plist-get root :children)))
         (second (cadr (plist-get root :children)))
         (floating (car (plist-get root :floating))))
    (should (eq (plist-get root :type) 'stack))
    (should (equal "p2" (plist-get root :active)))
    (should-not (plist-get root :hidden))
    (should (= 2 (cdr (assoc-string "weight"
                                    (plist-get root :size)))))
    (should (= 10 (plist-get root :min)))
    (should (= 80 (plist-get root :max)))
    (should (equal "stack" (plist-get root :title)))
    (should (plist-get first :hidden))
    (should (equal "main" (plist-get second :title)))
    (should (= 1 (length (plist-get root :floating))))
    (should (equal "f1" (plist-get floating :id)))
    (should (equal "left" (plist-get floating :edge)))
    (should (equal "center" (plist-get floating :align)))
    (should (= 52 (plist-get floating :peek)))
    (should (assoc-string "future_float"
                          (plist-get floating :unknown)))))

(ert-deftest herdr-test-shared-model-floating-terminal-references ()
  "Floating blocks contribute Terminal references after tree order."
  (let* ((model
          (herdr-session-shared-model-normalize
           (concat
            "{\"spaces\":[{\"id\":\"s\",\"tabs\":[{\"id\":\"t\","
            "\"root\":{\"id\":\"root\",\"type\":\"row\","
            "\"children\":[{\"id\":\"p1\",\"type\":\"block\","
            "\"content\":{\"terminal\":\"t1\"}}],"
            "\"floating\":[{\"id\":\"f1\",\"content\":"
            "{\"terminal\":\"t2\"}},{\"id\":\"f2\",\"content\":"
            "{\"terminal\":\"t3\"}}]}}]}]}")))
         (references
          (herdr-session-shared-model-terminal-references model)))
    (should (equal '("p1" "f1" "f2")
                   (mapcar (lambda (reference)
                             (plist-get reference :pane-id))
                           references)))
    (should (equal '("t1" "t2" "t3")
                   (mapcar (lambda (reference)
                             (plist-get reference :terminal))
                           references)))))

;;; herdr-session-shared-model-tests.el ends here
