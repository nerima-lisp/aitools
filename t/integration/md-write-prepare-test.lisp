(in-package #:aitools.integration.md-write-test)

(defun %md-prepare-code (boundaries view section &optional (replacement #()))
  (nth 2 (multiple-value-list
          (aitools.md.application::%md-prepare-write
           boundaries
           (aitools.edit.application::make-write-context :view view :paths (list "notes.md"))
           section replacement))))

(defun %md-prepare-values (boundaries view section replacement)
  (multiple-value-list
   (aitools.md.application::%md-prepare-write
    boundaries
    (aitools.edit.application::make-write-context :view view :paths (list "notes.md"))
    section replacement)))

(defmacro %with-md-write-view ((root boundaries view) &body body)
  `(aitools.test.support:with-workspace (,root state :chdir t)
     (declare (ignore state))
     (let* ((,boundaries (%md-write-boundaries ""))
            (,view (aitools.store.application:disk-view
                    (funcall (cl-boundary-kit:boundary-context-require ,boundaries :open-store) ,root))))
       ,@body)))

(describe "Markdown replacement write targets"
  (it "classifies a missing path, a directory and an oversized file"
    (%with-md-write-view (root boundaries view)
      (labels ((code-for (path)
                 (nth 2 (multiple-value-list
                         (aitools.md.application::%md-prepare-write
                          boundaries
                          (aitools.edit.application::make-write-context :view view :paths (list path))
                          1 #())))))
        (expect (code-for "missing.md") :to-equal "input.not-found")
        (sb-posix:mkdir (format nil "~A/folder" root) #o755)
        (expect (code-for "folder") :to-equal "refusal.not-a-file")
        (aitools.test.support:write-text (format nil "~A/file.md" root) (format nil "# A~%body~%"))
        (cl-weave:with-mocked-functions
            (((symbol-function (find-symbol "VIEW-READ-FILE" "AITOOLS.STORE.APPLICATION"))
              (lambda (&rest arguments) (declare (ignore arguments))
                (error (make-condition (find-class (find-symbol "STORE-BYTE-LIMIT-ERROR" "AITOOLS.STORE.APPLICATION"))
                                       :operation "read" :path "file.md")))))
          (expect (code-for "file.md") :to-equal "refusal.too-large")))))

  (it "maps read failures, invalid targets, unknown sections and syntax errors from prepare-write"
    (%with-md-write-view (root boundaries view)
      (let ((path (concatenate 'string root "/notes.md"))
            (source (format nil "# A~%body~%")))
        (aitools.test.support:write-text path source)
        (cl-weave:with-mocked-functions
            (((symbol-function (find-symbol "VIEW-READ-FILE" "AITOOLS.STORE.APPLICATION"))
              (lambda (&rest arguments) (declare (ignore arguments)) nil)))
          (expect (%md-prepare-code boundaries view 1) :to-equal "input.not-found"))
        (cl-weave:with-mocked-functions
            (((symbol-function (find-symbol "VIEW-READ-FILE" "AITOOLS.STORE.APPLICATION"))
              (lambda (&rest arguments) (declare (ignore arguments))
                (error 'aitools.store.application:store-io-error :operation "read" :path "notes.md"))))
          (let ((outcome (%md-prepare-values boundaries view 1 #())))
            (expect (nth 2 outcome) :to-equal "environment.io")
            (expect (nth 3 outcome)
                    :to-equal (princ-to-string (make-condition 'aitools.store.application:store-io-error
                                                               :operation "read" :path "notes.md")))))
        (aitools.test.support:write-bytes path (%md-octets 255))
        (let ((outcome (%md-prepare-values boundaries view 1 #())))
          (expect (nth 2 outcome) :to-equal "input.not-utf8")
          (expect (length (fifth outcome)) :to-be 1))
        (aitools.test.support:write-text path source)
        (expect (%md-prepare-code boundaries view 2) :to-equal "selection.no-match")
        (let* ((syntax-boundaries (%make-md-test-boundaries :parse-markdown
                                   (lambda (source octets) (declare (ignore source octets))
                                     (values nil "input.syntax-error" "invalid markdown" 3))))
               (outcome (%md-prepare-values syntax-boundaries view 1 #())))
          (expect (nth 2 outcome) :to-equal "input.syntax-error")
          (expect (length (fifth outcome)) :to-be 1)))))

  (flet ((plan-p (heading body alter)
         (%with-md-write-view (root boundaries view)
           (aitools.test.support:write-text (concatenate 'string root "/notes.md")
                                            (format nil "# ~A~%~A~%" heading body))
           (let ((outcome (funcall alter
                            (%md-prepare-values boundaries view 1
                              (sb-ext:string-to-octets (format nil "# ~A~%new~%" heading)
                                                       :external-format :utf-8)))))
             (and (null (nth 2 outcome))
                  (= (length (first outcome)) 1)
                  (eql (cdr (assoc "section" (second outcome) :test #'string=)) 1)
                  (equal (cdr (assoc "heading" (second outcome) :test #'string=)) heading))))))
  (cl-weave:it-property "returns a plan carrying the generated heading and body"
      ((heading (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdef123"))
       (body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz18 é漢")))
    (expect (plan-p heading body #'identity) :to-be-truthy))
  (it "returns a plan carrying the generated heading and body broken drops heading"
    (let ((broken (plan-p "Alpha" "body"
                    (lambda (outcome)
                      (list (first outcome) (remove "heading" (second outcome) :key #'car :test #'equal)
                            (third outcome))))))
      (expect broken :to-be-falsy)))))
