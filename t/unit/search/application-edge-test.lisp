(in-package #:aitools.search.test)

(describe "aitools.search.application edge paths"
  (it "forwards a missing boundary through each code flow"
    (let ((boundaries
            (cl-boundary-kit:make-boundary-context
             :search-workspace-host nil
             :search-text-context nil
             :search-open-store nil
             :search-universal-now nil
             :search-read-stdin-octets nil)))
      (dolist (flow (list #'code-outline/k #'code-defs/k #'code-refs/k))
        (multiple-value-bind (kind fields) (run-flow flow boundaries)
          (expect kind :to-be :error)
          (expect (getf fields :code) :to-equal "internal.unexpected")
          (expect (getf fields :message) :to-contain "missing a required capability")))))

  (cl-weave:it-property
   "turns an expired code scan regex budget into no definitions"
   ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "hiddenabc")))
   (let ((boundaries
           (make-fake-search-boundaries
            :files (list (list "/w/a.lisp" (format nil "(defun ~A ())" name))))))
     (multiple-value-bind (kind fields)
         (run-flow #'code-defs/k boundaries :name name)
       (expect kind :to-be :ok)
       (expect (jfield (first (field fields "defs")) "name") :to-equal name))
     (let ((aitools.search.domain::*regex-run-deadline* 0))
       (multiple-value-bind (kind fields)
           (run-flow #'code-defs/k boundaries :name name)
         (expect kind :to-be :ok)
         (expect (field fields "total") :to-be 0)))))

  (cl-weave:it-property
   "forwards an unsupported language from find's scan options"
   ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "xyz")))
   (let ((language (format nil "cobol~A" suffix)))
     (multiple-value-bind (kind fields)
         (run-flow #'find/k
                   (make-fake-search-boundaries :directories '("/w"))
                   :lang language)
       (expect kind :to-be :error)
       (expect (getf fields :code) :to-equal "argument.invalid")
       (expect (getf fields :message) :to-contain language))))

  (cl-weave:it-property
   "keeps an unreadable source out of overview language totals"
   ((content (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc")))
   (let ((files (list (list "/w/a.lisp" content))))
     (multiple-value-bind (kind fields)
         (run-flow #'overview/k (make-fake-search-boundaries :files files))
       (expect kind :to-be :ok)
       (expect (jfield (first (field fields "languages")) "bytes") :to-be (length content)))
     (multiple-value-bind (kind fields)
         (run-flow #'overview/k
                   (make-fake-search-boundaries :files files :unreadable '("/w/a.lisp")))
       (expect kind :to-be :ok)
       (expect (field fields "languages") :to-equal '()))))

  (cl-weave:it-property
   "uses an empty standard-input pattern when the reader returns no octets"
   ((lines (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc")))
   (let ((content (with-output-to-string (out)
                    (loop for char across lines do (format out "~A~%" char)))))
     (multiple-value-bind (kind fields)
         (run-flow #'search/k
                   (make-fake-search-boundaries
                    :files (list (list "/w/a.txt" content)) :stdin "")
                   :stdin t :output :count)
       (expect kind :to-be :ok)
       (expect (field fields "total_matches") :to-be (length lines)))))

  (cl-weave:it-property "merges staged directories and deletions into the workspace overlay"
    ((suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "new")))
    (let* ((name (format nil "new-~A" suffix))
           (staged (make-hash-table :test 'equal))
           (disk-root
             (list (aitools.workspace.application:make-workspace-entry
                    :name "existing" :kind :directory :size 0 :mtime 10 :mode #o755)
                   (aitools.workspace.application:make-workspace-entry
                    :name "gone" :kind :file :size 1 :mtime 10 :mode #o644)))
           (disk-existing
             (list (aitools.workspace.application:make-workspace-entry
                    :name "mode" :kind :directory :size 0 :mtime 20 :mode #o711))))
      (setf (gethash "gone" staged) (aitools.store.domain::absent-state)
            (gethash (format nil "~A/deep" name) staged) (aitools.store.domain::directory-state)
            (gethash "existing/deep" staged) (aitools.store.domain::directory-state)
            (gethash "existing/mode" staged) (aitools.store.domain::directory-state))
      (let* ((overlay (aitools.search.application::%make-overlay nil staged 100))
             (list-directory
               (aitools.workspace.application::workspace-overlay-list-directory overlay))
             (root-entries (funcall list-directory "" disk-root))
             (existing-entries (funcall list-directory "existing" disk-existing))
             (read-octets
               (aitools.workspace.application::workspace-overlay-read-octets overlay)))
        (expect (find "gone" root-entries
                      :key #'aitools.workspace.application:workspace-entry-name
                      :test #'string=)
                :to-be nil)
        (expect (aitools.workspace.application:workspace-entry-kind
                 (find name root-entries
                       :key #'aitools.workspace.application:workspace-entry-name
                       :test #'string=))
                :to-be :directory)
        (expect (aitools.workspace.application:workspace-entry-mode
                 (find "mode" existing-entries
                       :key #'aitools.workspace.application:workspace-entry-name
                       :test #'string=))
                :to-be #o711)
        (multiple-value-bind (override octets) (funcall read-octets "existing/deep")
          (expect override :to-be t)
          (expect octets :to-be nil)))))

  (cl-weave:it-property "reports a transaction removed between status and view reads"
    ((request-id (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "vanished")))
    (let ((boundaries
            (make-fake-search-boundaries
             :directories '("/w")
             :open-store (lambda (root) (declare (ignore root)) :store))))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.store.application:tx-status/k)
            (lambda (store tx-id &key on-status on-not-found)
              (declare (ignore store tx-id on-not-found))
              (funcall on-status
                       (aitools.store.application::make-tx-status
                        :id request-id :created ""))))
           ((symbol-function 'aitools.store.application:call-with-tx-view/k)
            (lambda (store tx-id &key on-view on-not-found)
              (declare (ignore store tx-id on-view))
              (funcall on-not-found))))
        (let ((result nil))
          (aitools.search.application::call-with-session/k
           boundaries "search" :tx request-id
           :on-session
           (lambda (session)
             (declare (ignore session))
             (setf result :session))
           :on-error
           (lambda (code message &key repairs)
             (declare (ignore repairs))
             (setf result (list code message))))
          (expect (first result) :to-equal "input.not-found")
          (expect (second result) :to-equal (format nil "tx ~A does not exist" request-id))))))
  (it "uses the default result limits for outline, defs, and refs"
    (dolist (count '(49 50 51 199 200 201))
      (let* ((content
               (with-output-to-string (out)
                 (loop for index from 1 to count
                       do (format out "(defun parse () ~D)~%" index))))
             (boundaries
               (make-fake-search-boundaries
                :files (list (list "/w/a.lisp" content)))))
        (flet ((check-result (kind fields key limit)
                 (expect kind :to-be (if (> count limit) :partial :ok))
                 (expect (field fields "total") :to-be count)
                 (expect (length (field fields key)) :to-be (min count limit))))
          (multiple-value-bind (kind fields)
              (run-flow #'code-outline/k boundaries :path "a.lisp")
            (check-result kind fields "symbols" 200))
          (multiple-value-bind (kind fields)
              (run-flow #'code-defs/k boundaries :name "parse")
            (check-result kind fields "defs" 50))
          (multiple-value-bind (kind fields)
              (run-flow #'code-refs/k boundaries :name "parse")
            (check-result kind fields "refs" 50))))))
  (cl-weave:it-property
   "reports code reference scan paths outside the workspace"
   ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
   (let ((path (format nil "/outside~A" suffix)))
     (multiple-value-bind (kind fields)
         (run-flow #'code-refs/k
                   (make-fake-search-boundaries :directories '("/w"))
                   :name "parse" :path path)
       (expect kind :to-be :error)
       (expect (getf fields :code) :to-equal "argument.invalid")
       (expect (getf fields :message)
               :to-equal (format nil "~A is outside the workspace root" path)))))
  (it "uses find's default sorting, output, and limit"
    (dolist (count '(49 50 51))
      (let ((files
              (loop for index from 1 to count
                    for name = (if (< index 10)
                                   (format nil "0~D" index)
                                   (princ-to-string index))
                    collect
                    (list (format nil "/w/file~A.txt" name)
                          (make-string index :initial-element #\x)
                          :mtime index))))
        (multiple-value-bind (kind fields)
            (run-flow #'find/k (make-fake-search-boundaries :files files))
          (let ((items (field fields "items")))
            (expect kind :to-be (if (> count 50) :partial :ok))
            (expect (field fields "mode") :to-equal "flat")
            (expect (field fields "total") :to-be count)
            (expect (length items) :to-be (min count 50))
            (expect (jfield (first items) "path") :to-equal "file01.txt")
            (expect (jfield (car (last items)) "path")
                    :to-equal (format nil "file~D.txt" (min count 50))))))))
  (it "returns all supported languages under the overview default limit"
    (multiple-value-bind (kind fields)
        (run-flow
         (function overview/k)
         (make-fake-search-boundaries
          :files
          (quote
           (("/w/common.lisp" "x")
            ("/w/emacs.el" "x")
            ("/w/scheme.scm" "x")
            ("/w/clojure.clj" "x")
            ("/w/rust.rs" "x")
            ("/w/go.go" "x")
            ("/w/python.py" "x")
            ("/w/javascript.js" "x")
            ("/w/typescript.ts" "x")
            ("/w/nix.nix" "x")
            ("/w/shell.sh" "x")
            ("/w/markdown.md" "x")))))
      (expect kind :to-be :ok)
      (expect (field fields "root") :to-equal "/w")
      (expect (field fields "path") :to-equal "")
      (expect (field fields "languages_total") :to-be 12)
      (expect (length (field fields "languages")) :to-be 12)))
  (it "uses the default search context and fifteen-line limit"
    (dolist (count '(14 15 16))
      (let ((files
              (loop for index from 1 to count
                    collect
                    (list (format nil "/w/file~D.txt" index)
                          (format nil "zero~%one~%two~%hit~%four~%five~%six~%")))))
        (multiple-value-bind (kind fields)
            (run-flow #'search/k (make-fake-search-boundaries :files files)
                      :patterns '("hit"))
          (expect kind :to-be (if (> count 15) :partial :ok))
          (expect (field fields "total_matches") :to-be count)
          (let ((blocks (field fields "blocks")))
            (expect (length blocks) :to-be (min count 15))
            (let ((block (first blocks)))
              (expect (jfield block "start_line") :to-be 2)
              (expect (jfield block "lines")
                      :to-equal '("one" "two" "hit" "four" "five"))
              (expect (jfield block "match_lines") :to-equal '(4)))))))))

