(in-package #:cl-user)

(defpackage #:aitools.integration.md-write-test
            (:use #:cl)
            (:shadowing-import-from #:cl-weave #:describe)
            (:import-from #:cl-weave #:it #:expect))

(in-package #:aitools.integration.md-write-test)

(defun %md-write-boundaries (replacement &optional read-stdin)
  (let ((replacement-octets (sb-ext:string-to-octets replacement :external-format :utf-8)))
    (%make-md-test-boundaries :workspace-host
                                          (aitools.workspace.infrastructure:make-host-workspace-boundaries)
                                          :text-context
                                          (aitools.text.infrastructure:make-host-text-source)
                                          :open-store
                                          #'aitools.store.infrastructure:make-posix-store
                                          :read-stdin-octets
                                          (or read-stdin
                                              (lambda (limit)
                                                (if (> (length replacement-octets) limit)
                                                    (list :too-large)
                                                    (list :octets replacement-octets))))
                                          :parse-markdown
                                          #'aitools.md.infrastructure:parse-md-source
                                          :splice-section
                                          #'aitools.md.infrastructure::splice-section-bytes)))

(defun %md-flow-result (flow &rest arguments)
  (let ((edit-write (symbol-function 'aitools.edit.application:run-write-command/k)))
    (cl-weave:with-mocked-functions
        (((symbol-function 'aitools.edit.application:run-write-command/k)
          (lambda (boundaries plan &rest write-arguments)
            (expect (cl-boundary-kit:boundary-context-require boundaries :edit-workspace-host)
                    :to-be-truthy)
            (expect (cl-boundary-kit:boundary-context-require boundaries :edit-open-store)
                    :to-be-truthy)
            (apply edit-write boundaries plan write-arguments))))
      (aitools.protocol.application:call-with-command-result/k
       (lambda (&rest continuations)
         (apply flow (append arguments continuations)))))))
(defun %make-md-test-boundaries (&key workspace-host text-context open-store
                                            read-stdin-octets parse-markdown splice-section)
  (let ((boundaries (cl-boundary-kit:make-boundary-context)))
    (dolist (capability
             (list (cons :md-workspace-host workspace-host)
                   (cons :md-text-context text-context)
                   (cons :md-open-store open-store)
                   (cons :md-read-stdin-octets read-stdin-octets)
                   (cons :md-parse-markdown parse-markdown)
                   (cons :md-splice-section splice-section)))
      (setf boundaries
            (cl-boundary-kit:boundary-context-with
             boundaries (car capability) (cdr capability))))
    boundaries))

(defun %field (fields name)
  (cdr (assoc name fields :test #'string=)))

(defun %md-check-journaled-replacement (body replacement-body newline)
  "Replace section 1 of a document built from BODY and check the exact bytes, then undo."
  (aitools.test.support:with-workspace (root state :chdir t)
    (declare (ignore state))
    (let* ((prefix (concatenate 'string "before" newline))
           (section (concatenate 'string "# A" newline body newline "## Child" newline "inside" newline))
           (suffix (concatenate 'string "# Next" newline "tail" newline))
           (replacement (concatenate 'string "# A revised" newline replacement-body newline))
           (source (concatenate 'string prefix section suffix))
           (path (concatenate 'string root "/notes.md")))
      (aitools.test.support:write-text path source)
      (let* ((original (aitools.test.support:read-bytes path))
             (hash (aitools.kernel.domain:content-hash original))
             (result (%md-flow-result #'aitools.md.application:md-replace/k
                                      (%md-write-boundaries replacement) "notes.md" 1
                                      :root root :expect-hash hash :stdin t))
             (fields (aitools.protocol.application:command-result-fields result))
             (op-id (%field fields "op_id")))
        (expect (aitools.protocol.application:command-result-kind result) :to-be :ok)
        (expect (%field fields "section") :to-be 1)
        (expect (%field fields "heading") :to-equal "A")
        (expect (%field fields "level") :to-be 1)
        (expect (%field fields "line") :to-be 2)
        (expect (stringp op-id) :to-be t)
        (expect (aitools.test.support:read-bytes path) :to-equalp
                (sb-ext:string-to-octets (concatenate 'string prefix replacement suffix)
                                         :external-format :utf-8))
        (multiple-value-bind (undo-code undo-envelope stream)
            (aitools.test.support:run-aitools root (list "undo" op-id))
          (expect undo-code :to-be 0)
          (expect stream :to-be :stdout)
          (expect (aitools.test.support:envelope-value undo-envelope "status") :to-equal "ok")
          (expect (aitools.test.support:read-bytes path) :to-equalp original))))))

(describe "Markdown replacement flow"
  (cl-weave:it-property "journals a generated section replacement and undo restores the bytes"
      ((body (cl-weave:gen-string :min-length 0 :max-length 24
                                  :alphabet aitools.md.test::*md-utf8-width-alphabet*))
       (replacement-body (cl-weave:gen-string :min-length 0 :max-length 24 :alphabet "xyz18 é漢"))
       (newline-kind (cl-weave:gen-integer :min 0 :max 2)))
    (%md-check-journaled-replacement
     body replacement-body
     (if (= newline-kind 0) (format nil "~C~C" #\Return #\Newline) (string #\Newline))))

  (it "journals the empty body and each UTF-8 width-boundary character in LF and CRLF"
    (dolist (body (cons "" (mapcar (lambda (code) (string (code-char code)))
                                   '(#x7f #x80 #x7ff #x800 #xffff #x10000 #x10ffff))))
      (dolist (newline (list (string #\Newline) (format nil "~C~C" #\Return #\Newline)))
        (%md-check-journaled-replacement body "xyz" newline))))

  (cl-weave:it-property "preserves surrounding bytes for generated first and EOF sections"
      ((body (cl-weave:gen-string :min-length 0 :max-length 24
                                  :alphabet aitools.md.test::*md-utf8-width-alphabet*))
       (replacement-body (cl-weave:gen-string :min-length 0 :max-length 24 :alphabet "xyz18 ✓"))
       (position (cl-weave:gen-integer :min 0 :max 2)))
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let* ((first-p (= position 0))
             (preface (format nil "---~%title: demo~%# Hidden metadata heading~%---~%# Before~%keep before~%~
                                   ~~~~~~lisp~%# Hidden fence~%~~~~~~~~~%Setext~%===~%keep setext~%~
                                   # Same~%first duplicate~%"))
             (prefix (if first-p "" (concatenate 'string (string (code-char #xFEFF)) preface)))
             (heading (if first-p "First" "Same"))
             (suffix (if first-p (format nil "# Last~%keep last~%") ""))
             (source (concatenate 'string prefix "# " heading (string #\Newline) body
                                  (if first-p (string #\Newline) "") suffix))
             (replacement (concatenate 'string "# " heading (string #\Newline) replacement-body
                                       (if first-p (string #\Newline) "")))
             (section (if first-p 1 4))
             (path (concatenate 'string root "/notes.md")))
        (aitools.test.support:write-text path source)
        (let* ((original (aitools.test.support:read-bytes path))
               (hash (aitools.kernel.domain:content-hash original))
               (result (%md-flow-result #'aitools.md.application:md-replace/k
                                        (%md-write-boundaries replacement) "notes.md" section
                                        :root root :expect-hash hash :stdin t))
               (fields (aitools.protocol.application:command-result-fields result)))
          (expect (aitools.protocol.application:command-result-kind result) :to-be :ok)
          (expect (%field fields "section") :to-be section)
          (expect (%field fields "heading") :to-equal heading)
          (expect (aitools.test.support:read-bytes path) :to-equalp
                  (sb-ext:string-to-octets (concatenate 'string prefix replacement suffix)
                                           :external-format :utf-8)))))))
