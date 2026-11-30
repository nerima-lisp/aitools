;;;; Org --heading-path e2e selection cases and generated metamorphic properties.
;;;;
;;;; 6 trials; at most 3 aitools processes each (dry-run, write, undo); the e2e suite must fit the Darwin target.
(in-package #:aitools.e2e.test)

(eval-when (:load-toplevel :execute)
  ;; IT and IT-EACH bypass DEFINE-ORG-CASE: resolve the executable at load time.
  (ensure-binary-resolved))

(defparameter +hp-lines+
  '("#+TODO: TODO | DONE"
    "* Uno: 開発"
    "** TODO 要件を確認する"
    "** TODO 実装する"
    "* Tres: 監視(Sentry)"
    "** TODO 要件を確認する"
    "** TODO 実装する"
    "** TODO 要件を確認する"
    "* Cuatro: 運用"
    "** TODO 要件を確認する"))

(defun hp-text (lines) (format nil "~{~A~%~}" lines))

(defun hp-json (&rest segments)
  "A heading_path JSON text built from alternating title and index values."
  (format nil "[~{~A~^,~}]"
          (loop for (title index) on segments by #'cddr
                collect (format nil "{\"title\":~A,\"index\":~A}"
                                (json-kit:stringify title) index))))

(defun hp-todo-args (file selector &optional (state "DONE"))
  (org-write-time-args (append (list "org" "todo" "set" file) selector
                               (list "--state" state))))

(defun hp-heading-path (json)
  (list "--heading-path" json))

(defun hp-replace-line (source line-number replacement)
  "SOURCE with its one-based LINE-NUMBER replaced by REPLACEMENT."
  (hp-text (loop for line in (org-line-strings source)
                 for number from 1
                 collect (if (= number line-number) replacement line))))

(defun hp-sibling-specs (parent-a parent-b child-a child-b tag-sets)
  "Seven TODO specs: independent parent and child titles, a repeated child, and both children under a second parent, each with tags."
  (loop for (level title) in
        `((1 ,parent-a) (2 ,child-a) (2 ,child-a) (2 ,child-b)
          (1 ,parent-b) (2 ,child-a) (2 ,child-b))
        for tags in tag-sets
        collect (list :level level :title title :todo "TODO" :tags tags)))

(defmacro with-hp-workspace ((label ws) &body body)
  "Run BODY with WS a fresh workspace under LABEL, after resolving the executable."
  `(with-progress (,label)
     (let ((*current-case* (list 0 ,label)))
       (aitools-binary)
       (call-with-workspace (lambda (,ws) (declare (ignorable ,ws)) ,@body)))))

(describe "aitools e2e org --heading-path selection"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-test-count* 6)) (funcall next)))

  (cl-weave:it-property "org todo set --heading-path changes only the addressed duplicate title"
      ((parent-a (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (parent-b (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (child-a (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (child-b (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (tag-sets (cl-weave:gen-list
                  (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 4
                                                          :alphabet "abcXYZ")
                                     :min-length 0 :max-length 2)
                  :min-length 7 :max-length 7))
       (target (cl-weave:gen-integer :min 1 :max 5)))
    (multiple-value-bind (source nodes)
        (org-make-tree (hp-sibling-specs parent-a parent-b child-a child-b tag-sets)
                       :preamble (list "#+TODO: TODO | DONE"))
      (let* ((leaves (remove-if (lambda (candidate) (find candidate nodes :key #'node-parent)) nodes))
             (node (nth (1- target) leaves))
             (original (octets source))
             (expected (hp-replace-line
                        source (node-line node)
                        (org-heading-line-text (node-level node) (node-title node)
                                               :todo "DONE" :tags (node-tags node)))))
        (call-with-workspace
         (lambda (ws)
           (put ws "tree.org" source)
           (let ((result (org-ok ws
                                 (hp-todo-args "tree.org"
                                               (hp-heading-path (org-path-json node)))
                                 "org todo set")))
             (expect (jget result "previous_state") :to-equal "TODO")
             (expect (jget result "new_state") :to-equal "DONE")
             (expect (jget result "changed") :to-be t)
             (expect (file-text ws "tree.org") :to-equal expected)
             (org-assert-only-line-changed node source (file-text ws "tree.org"))
             (org-assert-undo-restores ws "tree.org" result original)))))))

  (cl-weave:it-property "org todo set --heading-path dry-run agrees with the real write"
      ((parent-a (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (parent-b (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (child-a (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (child-b (cl-weave:gen-string :min-length 1 :max-length 8 :alphabet "abcXYZ"))
       (tag-sets (cl-weave:gen-list
                  (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 4
                                                          :alphabet "abcXYZ")
                                     :min-length 0 :max-length 2)
                  :min-length 7 :max-length 7))
       (target (cl-weave:gen-integer :min 1 :max 5)))
    (multiple-value-bind (source nodes)
        (org-make-tree (hp-sibling-specs parent-a parent-b child-a child-b tag-sets)
                       :preamble (list "#+TODO: TODO | DONE"))
      (let* ((leaves (remove-if (lambda (candidate) (find candidate nodes :key #'node-parent)) nodes))
             (node (nth (1- target) leaves))
             (original (octets source))
             (arguments (hp-todo-args "tree.org"
                                      (hp-heading-path (org-path-json node)))))
        (call-with-workspace
         (lambda (ws)
           (put ws "tree.org" source)
           (let ((dry (org-ok ws (append arguments '("--dry-run")) "org todo set")))
             (expect (jget dry "dry_run") :to-be t)
             (expect (nth-value 1 (gethash "op_id" dry)) :to-be nil)
             (expect (file-octets ws "tree.org") :to-equalp original)
             (let ((real (org-ok ws arguments "org todo set")))
               (expect (jget dry "changes" 0 "diff") :to-be-truthy)
               (expect (jget real "changes" 0 "diff")
                       :to-equal (jget dry "changes" 0 "diff"))
               (dolist (key '("previous_state" "new_state" "changed"))
                 (expect (jget real key) :to-equal (jget dry key)))
               (org-assert-undo-restores ws "tree.org" real original))))))))

  (cl-weave:it-each (("an absent title" ("Tres: 監視(Sentry)" 1 "存在しない" 1))
                      ("an absent parent" ("Dos" 1 "要件を確認する" 1))
                      ("a child index out of range"
                       ("Tres: 監視(Sentry)" 1 "要件を確認する" 3))
                      ("a top index out of range" ("Tres: 監視(Sentry)" 2 "要件を確認する" 1))
                      ("a single segment" ("要件を確認する" 1))
                      ("an over-long path"
                       ("Tres: 監視(Sentry)" 1 "要件を確認する" 1 "実装する" 1)))
      "org todo set --heading-path reports selection.no-match for ~A"
      (label segments)
    (with-hp-workspace (label ws)
      (put ws "hp.org" (hp-text +hp-lines+))
      (let ((before (file-octets ws "hp.org")))
        (org-error ws (hp-todo-args "hp.org"
                                    (hp-heading-path (apply #'hp-json segments)))
                   "org todo set" "selection.no-match")
        (expect (file-octets ws "hp.org") :to-equalp before))))

  (cl-weave:it-each (("index zero" :index 0)
                      ("a negative index" :index -1)
                      ("a fractional index" :index "1.5")
                      ("a string index" :index "\"1\"")
                      ("a null index" :index "null")
                      ("truncated JSON" :literal "[{")
                      ("text that is not JSON" :literal "not json")
                      ("empty text" :literal "")
                      ("a JSON object"
                       :literal "{\"title\":\"Tres: 監視(Sentry)\",\"index\":1}")
                      ("an empty JSON array" :literal "[]")
                      ("an extra member"
                       :literal "[{\"title\":\"Tres: 監視(Sentry)\",\"index\":1,\"extra\":true}]")
                      ("a missing index"
                       :literal "[{\"title\":\"Tres: 監視(Sentry)\"}]")
                      ("a missing title" :literal "[{\"index\":1}]")
                      ("a duplicate title member"
                       :literal "[{\"title\":\"Tres: 監視(Sentry)\",\"title\":\"x\",\"index\":1}]")
                      ("a non-object element" :literal "[\"Tres: 監視(Sentry)\"]")
                      ("both selectors" :both nil)
                      ("no selector" :none nil))
      "org todo set rejects ~A with argument.invalid"
      (label kind value)
    (with-hp-workspace (label ws)
      (put ws "hp.org" (hp-text +hp-lines+))
      (let ((before (file-octets ws "hp.org"))
            (selector (ecase kind
                        (:index (hp-heading-path
                                 (hp-json "Tres: 監視(Sentry)" 1 "要件を確認する" value)))
                        (:literal (hp-heading-path value))
                        (:both (append (list "--match" "/TODO")
                                       (hp-heading-path (hp-json "Tres: 監視(Sentry)" 1))))
                        (:none '()))))
        (org-error ws (hp-todo-args "hp.org" selector) "org todo set" "argument.invalid")
        (expect (file-octets ws "hp.org") :to-equalp before))))

  (cl-weave:it-each (("--heading-path empty, write" :heading-path nil)
                      ("--heading-path empty, dry-run" :heading-path t)
                      ("--match empty, write" :match nil)
                      ("--match empty, dry-run" :match t)
                      ("both empty, write" :both nil)
                      ("both empty, dry-run" :both t)
                      ("--match /TODO beside empty --heading-path, write" :match-path nil)
                      ("--match /TODO beside empty --heading-path, dry-run" :match-path t)
                      ("--match empty beside a real --heading-path, write" :match-real nil)
                      ("--match empty beside a real --heading-path, dry-run" :match-real t))
      "org todo set counts an empty selector option as given: ~A"
      (label which dry-run)
    (with-hp-workspace (label ws)
      (put ws "hp.org" (hp-text +hp-lines+))
      (let* ((before (file-octets ws "hp.org"))
             (selector (ecase which
                         (:heading-path (hp-heading-path ""))
                         (:match (list "--match" ""))
                         (:both (append (list "--match" "") (hp-heading-path "")))
                         (:match-path (append (list "--match" "/TODO") (hp-heading-path "")))
                         (:match-real (append (list "--match" "")
                                              (hp-heading-path
                                               (hp-json "Tres: 監視(Sentry)" 1))))))
             (arguments (hp-todo-args "hp.org" selector)))
        (org-error ws (if dry-run (append arguments '("--dry-run")) arguments)
                   "org todo set" "argument.invalid")
        (expect (file-octets ws "hp.org") :to-equalp before))))

  (cl-weave:it-property "org todo set --match reports the generated /TODO selection count"
      ;; 0, 1, and the ambiguous 2/3 boundary; the assertions follow this count.
      ((todos (cl-weave:gen-integer :min 0 :max 3))
       (titles (cl-weave:gen-list (cl-weave:gen-string :min-length 1 :max-length 8
                                                       :alphabet "abcXYZ")
                                  :min-length 4 :max-length 4))
       (done-flags (cl-weave:gen-list (cl-weave:gen-boolean)
                                      :min-length 4 :max-length 4)))
    (let ((specs (loop for title in titles
                       for index from 0
                       collect (list :level 1 :title title
                                     :todo (cond ((< index todos) "TODO")
                                                 ((nth index done-flags) "DONE"))))))
      (multiple-value-bind (source nodes) (org-make-tree specs :preamble (list "#+TODO: TODO | DONE"))
        (let* ((todo-node (find-if (lambda (node) (equal (node-todo node) "TODO")) nodes))
               (original (octets source)))
          (call-with-workspace
           (lambda (ws)
             (put ws "match.org" source)
             (cond ((zerop todos)
                    (org-error ws (hp-todo-args "match.org" '("--match" "/TODO"))
                               "org todo set" "selection.no-match")
                    (expect (file-octets ws "match.org") :to-equalp original))
                   ((= todos 1)
                    (let ((result (org-ok ws (hp-todo-args "match.org" '("--match" "/TODO"))
                                          "org todo set")))
                      (expect (jget result "changed") :to-be t)
                      (expect (file-text ws "match.org")
                              :to-equal (hp-replace-line
                                         source (node-line todo-node)
                                         (org-heading-line-text 1 (node-title todo-node)
                                                                :todo "DONE")))
                      (org-assert-undo-restores ws "match.org" result original)))
                   (t
                    (org-error ws (hp-todo-args "match.org" '("--match" "/TODO"))
                               "org todo set" "selection.ambiguous")
                    (expect (file-octets ws "match.org") :to-equalp original))))))))))
