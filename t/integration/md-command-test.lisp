(in-package #:cl-user)

(defpackage #:aitools.integration.md-command-test
            (:use #:cl)
            (:shadowing-import-from #:cl-weave #:describe)
            (:import-from #:cl-weave #:it #:expect))

(in-package #:aitools.integration.md-command-test)

(defun %md-ok (root arguments command)
  (multiple-value-bind (code envelope stream) (aitools.test.support:run-aitools root arguments)
    (expect code :to-be 0)
    (expect stream :to-be :stdout)
    (expect envelope :to-match-envelope "command" command "status" "ok")
    envelope))

(defun %md-error (root arguments command error-code)
  (multiple-value-bind (code envelope stream) (aitools.test.support:run-aitools root arguments)
    (expect code :to-be (aitools.protocol.domain:error-code-exit-code error-code))
    (expect stream :to-be :stderr)
    (expect envelope :to-match-envelope "command" command "status" "error")
    (expect (aitools.test.support:envelope-value envelope "error" "code") :to-equal error-code)
    envelope))
(defun %md-flow-result (flow &rest arguments)
  (aitools.protocol.application:call-with-command-result/k
   (lambda (&rest continuations)
     (apply flow (append arguments continuations)))))
(defun %make-md-test-boundaries (&key workspace-host text-context open-store
                                            read-stdin-octets parse-markdown splice-section)
  (let ((boundaries (cl-boundary-kit:make-boundary-context)))
    (dolist (capability
             (list (cons :workspace-host workspace-host)
                   (cons :md-text-context text-context)
                   (cons :open-store open-store)
                   (cons :md-read-stdin-octets read-stdin-octets)
                   (cons :md-parse-markdown parse-markdown)
                   (cons :md-splice-section splice-section)))
      (setf boundaries
            (cl-boundary-kit:boundary-context-with
             boundaries (car capability) (cdr capability))))
    boundaries))
(defun %md-read-boundaries (root &key (outcome :text) parser
                                   (markdown (format nil "# One~%body~%## Two~%nested~%")))
  (let* ((bytes (if (eq outcome :binary)
                    (make-array 1 :element-type '(unsigned-byte 8) :initial-element 0)
                    (sb-ext:string-to-octets markdown :external-format :utf-8))))
    (flet ((read-sniffed (path count continue-p &key max-bytes)
             (declare (ignore path))
             (case outcome
               (:missing (values nil nil))
               (:unreadable (values nil :unreadable))
               (otherwise
                (let* ((size (if (eq outcome :too-large)
                                 (1+ aitools.md.application::+md-max-input-bytes+)
                                 (length bytes)))
                       (read-count (if max-bytes (min count (1+ max-bytes)) count))
                       (prefix (subseq bytes 0 (min read-count (length bytes))))
                       (continue (funcall continue-p prefix size)))
                  (cond ((not continue) (values prefix))
                        ((and max-bytes (> (length bytes) max-bytes))
                         (values nil :too-large))
                        (t (values bytes))))))))
      (%make-md-test-boundaries
       :workspace-host
       (aitools.workspace.infrastructure:make-host-workspace-boundaries
        :current-directory (lambda () root))
       :text-context
       (cl-boundary-kit:make-boundary-context
        :text-read-sniffed (function read-sniffed))
       :parse-markdown
       (or parser (function aitools.md.domain:parse-md-source))))))

(describe "Markdown commands through the loaded dispatcher"
  (progn
    (flet ((selects-last-p (root last-section select-section)
             (equal (aitools.test.support:envelope-value
                     (%md-ok root (list "md" "read" "guide.md" (funcall select-section)) "md read")
                     "content")
                    last-section)))
      (cl-weave:it-property "lists duplicate headings and reads each selected section completely"
          ((heading (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet aitools.md.test::*md-text-alphabet*))
           (child (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet aitools.md.test::*md-text-alphabet*))
           (body (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet aitools.md.test::*md-text-alphabet*))
           (missing (cl-weave:gen-integer :min 4 :max 104)))
        (aitools.test.support:with-workspace (root state :chdir t)
          (declare (ignore state))
          (let* ((first-section (format nil "# ~A~%~A~%## ~A~%nested~%" heading body child))
                 (last-section (format nil "# ~A~%second~%" heading))
                 (source (format nil "---~%title: demo~%---~%~A~A" first-section last-section)))
            (aitools.test.support:write-text (concatenate 'string root "/guide.md") source)
            (let* ((listed (%md-ok root '("md" "headings" "guide.md") "md headings"))
                   (entries (coerce (aitools.test.support:envelope-value listed "headings") 'list)))
              (expect (mapcar (lambda (entry)
                                (mapcar (lambda (key) (aitools.test.support:envelope-value entry key))
                                        '("section" "heading" "level" "line")))
                              entries)
                      :to-equal (list (list 1 heading 1 4) (list 2 child 2 6) (list 3 heading 1 8)))
              (expect (aitools.test.support:envelope-value
                       (%md-ok root '("md" "read" "guide.md" "1") "md read") "content")
                      :to-equal first-section)
              (expect (selects-last-p root last-section (lambda () "3")) :to-be-truthy))
            (%md-error root (list "md" "read" "guide.md" (write-to-string missing))
                       "md read" "selection.no-match"))))
      (it "lists duplicate headings and reads each selected section completely broken picks first duplicate"
        (aitools.test.support:with-workspace (root state :chdir t)
          (declare (ignore state))
          (let ((first (format nil "# Same~%first~%")) (last (format nil "# Same~%second~%")))
            (aitools.test.support:write-text (concatenate 'string root "/guide.md")
                                             (concatenate 'string first last))
            (let ((broken (selects-last-p root last (lambda () "1"))))
              (expect broken :to-be-falsy)))))))
  ;; The alphabet has no digits at all: the cl-cli integer positional accepts
  ;; non-ASCII digits as ordinals (ledger item), so only digit-free text is
  ;; guaranteed to be refused here.
  (progn
    (flet ((rejects-section-p (section dispatch)
             (aitools.test.support:with-workspace (root state :chdir t)
               (declare (ignore state))
               (aitools.test.support:write-text (concatenate 'string root "/guide.md")
                                                (format nil "# One~%body~%"))
               (multiple-value-bind (code envelope stream) (funcall dispatch root section)
                 (and (= code (aitools.protocol.domain:error-code-exit-code "argument.invalid"))
                      (eq stream :stderr)
                      (equal (aitools.test.support:envelope-value envelope "command") "md read")
                      (equal (aitools.test.support:envelope-value envelope "status") "error")
                      (equal (aitools.test.support:envelope-value envelope "error" "code") "argument.invalid"))))))
      (cl-weave:it-property "rejects non-numeric sections through the dispatcher"
          ((section (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abcxyz+- é日本!")))
        (expect (rejects-section-p section
                   (lambda (root value)
                     (aitools.test.support:run-aitools root (list "md" "read" "guide.md" value))))
                :to-be-truthy))
      (it "rejects non-numeric sections through the dispatcher broken selects first section"
        (let ((broken (rejects-section-p "abc"
                        (lambda (root value)
                          (declare (ignore value))
                          (aitools.test.support:run-aitools root (list "md" "read" "guide.md" "1"))))))
          (expect broken :to-be-falsy))))))
(describe "md replace without --expect-hash through the parser"
  (it "fails with the command that prints the hash and leaves the file unchanged"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let ((path (concatenate 'string root "/guide.md"))
            (source (format nil "# One~%body~%")))
        (aitools.test.support:write-text path source)
        (let* ((envelope (%md-error root '("md" "replace" "guide.md" "1" "--stdin")
                                    "md replace" "argument.invalid"))
               (repair (elt (aitools.test.support:envelope-value envelope "error" "repairs") 0)))
          (expect (search "info guide.md --fields hash"
                          (aitools.test.support:envelope-value repair "command"))
                  :to-be-truthy))
        (expect (uiop:read-file-string path :external-format :utf-8) :to-equal source)))))
(describe "md replace without --expect-hash or --stdin"
  (it "names md replace, asks for --stdin and leaves the file unchanged"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (let ((path (concatenate 'string root "/guide.md"))
            (source (format nil "# One~%body~%")))
        (aitools.test.support:write-text path source)
        (let* ((envelope (%md-error root '("md" "replace" "guide.md" "1")
                                    "md replace" "argument.invalid"))
               (repair (elt (aitools.test.support:envelope-value envelope "error" "repairs") 0)))
          (expect (aitools.test.support:envelope-value envelope "error" "message")
                  :to-equal "md replace requires --stdin")
          (expect (aitools.test.support:envelope-value repair "command")
                  :to-equal "aitools schema md replace"))
        (expect (uiop:read-file-string path :external-format :utf-8) :to-equal source)))))
