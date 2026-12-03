;;;;
;;;; The search context's commands through cl-cli parsing and the
;;;; composition root's dispatch, against the in-memory filesystem: argv in,
;;;; one JSON envelope and an exit code out.
(in-package #:aitools.search.test)

(defun dispatch-search (boundaries &rest argv)
  "(VALUES EXIT-CODE STDOUT STDERR) for `aitools ARGV...`."
  (let ((registry (aitools.protocol.application:make-command-registry)))
    (aitools.search.presentation:register-search-commands registry boundaries)
    (let ((app (cl-cli:make-app :name "aitools" :version "0.0.0" :require-command t
                                :global-options (list (cl-cli:make-option :name "root" :kind :value))
                                :commands (aitools/cli:finalize-app-commands registry)))
          (stdout (make-string-output-stream))
          (stderr (make-string-output-stream)))
      (values (aitools/cli:dispatch app registry (cons "aitools" argv) :stdout stdout :stderr stderr)
              (get-output-stream-string stdout)
              (get-output-stream-string stderr)))))

(defun json-get (text &rest keys)
  (let ((value (json-kit:parse text)))
    (dolist (key keys value)
      (setf value (if (integerp key) (elt value key) (gethash key value))))))

(defparameter *command-files*
  (list (list "/w/src/a.lisp" (format nil "(defun hit ())~%(hit)~%"))
        (list "/w/b.txt" (format nil "hit~%"))))

(describe "aitools.search.presentation commands"
  (it "registers search, find, overview, and the code group with schemas"
    (let ((registry (aitools.protocol.application:make-command-registry)))
      (aitools.search.presentation:register-search-commands registry (make-fake-search-boundaries))
      (expect (mapcar #'aitools.protocol.domain:command-schema-name
                      (aitools.protocol.application:all-command-schemas registry))
              :to-equal '("search" "find" "overview" "code.outline" "code.defs" "code.refs"))))

  (cl-weave:it-property
   "treats the first positional as a path when --pattern is present"
   ((directory (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abc"))
    (pattern (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "hit")))
   (let* ((relative (format nil "~A/a.lisp" directory))
          (files (list (list (format nil "/w/~A" relative) pattern)
                       (list "/w/outside.txt" pattern))))
     (multiple-value-bind (code stdout)
         (dispatch-search (make-fake-search-boundaries :files files)
                          "search" "--pattern" pattern directory "--output" "files")
       (expect code :to-be 0)
       (expect (json-get stdout "mode") :to-equal "files")
       (expect (coerce (json-get stdout "paths") 'list) :to-equal (list relative)))))

  (cl-weave:it-property
   "accepts options after several paths and returns a version 2 envelope"
   ((pattern (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "hitabc")))
   (let ((files (list (list "/w/src/a.lisp" (format nil "~A~%~A~%" pattern pattern))
                      (list "/w/b.txt" (format nil "~A~%" pattern))
                      (list "/w/outside.txt" (format nil "~A~%" pattern)))))
     (multiple-value-bind (code stdout)
         (dispatch-search (make-fake-search-boundaries :files files)
                          "search" pattern "src" "b.txt" "--output" "count")
       (expect code :to-be 0)
       (expect (json-kit:parse stdout)
               :to-match-envelope
               "command" "search"
               "status" "ok"
               "mode" "count"
               "total_matches" 3))))

  (it "reports partial only when the result limit cuts matching lines"
    (dolist (case '((1 3 "partial") (2 3 "partial") (3 0 "ok") (4 0 "ok")))
      (destructuring-bind (limit expected-code expected-status) case
        (multiple-value-bind (code stdout)
            (dispatch-search (make-fake-search-boundaries :files *command-files*)
                             "search" "hit" "--limit" (princ-to-string limit) "--context" "0")
          (expect code :to-be expected-code)
          (expect (json-get stdout "status") :to-equal expected-status)
          (expect (json-get stdout "total_matches") :to-be 3)))))

  (cl-weave:it-property
   "exits 1 with input.syntax-error for an unclosed regex group"
   ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
   (let ((pattern (format nil "a(~A" suffix)))
     (multiple-value-bind (code stdout stderr)
         (dispatch-search (make-fake-search-boundaries :files *command-files*) "search" pattern)
       (expect code :to-be 1)
       (expect stdout :to-equal "")
       (expect (json-get stderr "error" "code") :to-equal "input.syntax-error")
       (expect (json-get stderr "error" "message") :to-contain pattern)
       (expect (json-get stderr "error" "repairs" 0 "command") :to-contain "--fixed"))))

  (cl-weave:it-property
   "maps find's --type dir and --output tree for generated directories"
   ((directory (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "srcabc")))
   (let ((files (list (list (format nil "/w/~A/a.lisp" directory) "x")
                      (list "/w/b.txt" "x"))))
     (multiple-value-bind (code stdout)
         (dispatch-search (make-fake-search-boundaries :files files)
                          "find" "--type" "dir" "--output" "tree")
       (expect code :to-be 0)
       (expect (json-get stdout "mode") :to-equal "tree")
       (expect (json-get stdout "tree" "children" 0 "name") :to-equal directory))))

  (cl-weave:it-property
   "runs code subcommands and overview for generated names"
   ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "hitabc")))
   (let ((boundaries
           (make-fake-search-boundaries
            :files (list (list "/w/src/a.lisp"
                               (format nil "(defun ~A ())~%(~A)~%" name name))))))
     (expect (json-get (nth-value 1 (dispatch-search boundaries "code" "outline" "src/a.lisp"))
                       "symbols" 0 "name")
             :to-equal name)
     (expect (json-get (nth-value 1 (dispatch-search boundaries "code" "defs" name))
                       "defs" 0 "path")
             :to-equal "src/a.lisp")
     (expect (json-get (nth-value 1 (dispatch-search boundaries "code" "refs" name)) "total")
             :to-be 2)
     (expect (json-get (nth-value 1 (dispatch-search boundaries "overview"))
                       "languages" 0 "lang")
             :to-equal "common-lisp")))

  (cl-weave:it-property
   "resolves generated paths from the global --root"
   ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abc")))
   (let ((path (format nil "~A.txt" name)))
     (multiple-value-bind (code stdout)
         (dispatch-search
          (make-fake-search-boundaries
           :files (list (list (format nil "/w/~A" path) "x")) :cwd "/")
          "--root" "/w" "find" path)
       (expect code :to-be 0)
       (expect (json-get stdout "items" 0 "path") :to-equal path))))

  (cl-weave:it-property
   "reports a missing --root directory as input.not-found"
   ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
   (let ((root (format nil "/nope~A" suffix)))
     (multiple-value-bind (code stdout stderr)
         (dispatch-search (make-fake-search-boundaries :files *command-files*)
                          "--root" root "overview")
       (declare (ignore stdout))
       (expect code :to-be 1)
       (expect (json-get stderr "error" "code") :to-equal "input.not-found")
       (expect (json-get stderr "error" "message")
               :to-equal (format nil "workspace root ~A does not exist" root))))))

(describe "aitools.search.presentation commands pass their flags to the flows"
  (cl-weave:it-property
   "maps search's boolean flags into the next command"
   ((pattern (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "xyz")))
   (multiple-value-bind (code stdout)
       (dispatch-search
        (make-fake-search-boundaries :files (list (list "/w/a.txt" (format nil "a~%b~%c~%"))))
        "search" "--pattern" pattern "--fixed" "--ignore-case" "--word" "--line-regexp" "--invert"
        "--multiline" "--no-ignore" "--limit" "1" "--context" "0")
     (expect code :to-be 3)
     (expect (json-get stdout "next_commands" 0)
             :to-equal (format nil "aitools search --pattern ~A --fixed --ignore-case --word --line-regexp --invert ~
                                    --multiline --before 0 --after 0 --limit 3 --no-ignore"
                               pattern))))

  (cl-weave:it-property
   "reads generated search patterns from standard input"
   ((pattern (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abchit")))
   (let ((contents (format nil "~A~%~A~%~A~%" pattern pattern pattern)))
     (multiple-value-bind (code stdout)
         (dispatch-search
          (make-fake-search-boundaries
           :files (list (list "/w/a.txt" contents))
           :stdin (format nil "~A~%" pattern))
          "search" "--stdin" "--output" "count")
       (expect code :to-be 0)
       (expect (json-get stdout "total_matches") :to-be 3))))

  (cl-weave:it-property
   "maps find's --executable, --empty, and --sizes"
   ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abc")))
   (let* ((path (format nil "~A.sh" name))
          (boundaries
            (make-fake-search-boundaries
             :files (list (list (format nil "/w/~A" path) "#!" :mode #o755)
                          (list "/w/b.txt" "b"))
             :directories (list (format nil "/w/~A" name)))))
     (expect (json-get (nth-value 1 (dispatch-search boundaries "find" "--executable"))
                       "items" 0 "path")
             :to-equal path)
     (multiple-value-bind (code stdout)
         (dispatch-search boundaries "find" "--empty" "--sizes" "--type" "dir")
       (expect code :to-be 0)
       (expect (json-get stdout "items" 0 "path") :to-equal name)
       (expect (json-get stdout "items" 0 "size") :to-be 0))))

  (cl-weave:it-property
   "maps code defs --prefix for generated names"
   ((suffix (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "itabc")))
   (let* ((name (concatenate 'string "hi" suffix))
          (boundaries
            (make-fake-search-boundaries
             :files (list (list "/w/a.lisp" (format nil "(defun ~A ())" name))))))
     (expect (json-get (nth-value 1 (dispatch-search boundaries "code" "defs" "hi" "--prefix"))
                       "defs" 0 "name")
             :to-equal name)))
  (cl-weave:it-property
   "maps overview --no-ignore for generated paths"
   ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abc")))
   (let* ((path (format nil "~A.txt" name))
          (boundaries
            (make-fake-search-boundaries :files (list (list (format nil "/w/~A" path) "x"))))
          (stdout (nth-value 1 (dispatch-search boundaries "overview" "--no-ignore"))))
     (expect (json-get stdout "ignore_source") :to-equal "none")
     (expect (json-get stdout "entries" 0 "name") :to-equal path))))
