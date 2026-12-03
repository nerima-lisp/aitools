;;;;
;;;; The search context's commands through cl-cli parsing and the
;;;; composition root's dispatch, against the in-memory filesystem: argv in,
;;;; one JSON envelope and an exit code out.
(in-package #:aitools.search.test)

(defun dispatch-search (boundaries &rest argv)
  "(VALUES EXIT-CODE STDOUT STDERR) for `aitools ARGV...`."
  (let ((registry (aitools.protocol.application:make-command-registry)))
    (aitools.search.presentation:register-search-commands registry boundaries)
    (let ((app
           (cl-cli:make-app :name
                            "aitools"
                            :version
                            "0.0.0"
                            :require-command
                            t
                            :global-options
                            (list (cl-cli:make-option :name "root" :kind :value))
                            :commands
                            (aitools/cli:finalize-app-commands registry)))
          (stdout (make-string-output-stream))
          (stderr (make-string-output-stream)))
      (values (aitools/cli:dispatch app registry (cons "aitools" argv) :stdout stdout :stderr stderr)
              (get-output-stream-string stdout)
              (get-output-stream-string stderr)))))

(defun json-get (text &rest keys)
  (let ((value (json-kit:parse text)))
    (dolist (key keys value)
      (setf value (if (integerp key)
                      (elt value key)
                      (gethash key value))))))

(defparameter *command-files*
  (list (list "/w/src/a.lisp" (format nil "(defun hit ())~%(hit)~%")) (list "/w/b.txt" (format nil "hit~%"))))

(describe "aitools.search.presentation commands"
  (it "registers search, find, overview, and the code group with schemas"
      (let ((registry (aitools.protocol.application:make-command-registry)))
        (aitools.search.presentation:register-search-commands registry (make-fake-search-boundaries))
        (expect
         (mapcar #'aitools.protocol.domain:command-schema-name
                 (aitools.protocol.application:all-command-schemas registry))
         :to-equal
         '("search" "find" "overview" "code.outline" "code.defs" "code.refs"))))
  (it "treats the first positional as a path when --pattern is present"
      (let ((files (list (list "/w/src/a.lisp" "hit") (list "/w/outside.txt" "hit"))))
        (multiple-value-bind (code stdout)
            (dispatch-search (make-fake-search-boundaries :files files)
                             "search"
                             "--pattern"
                             "hit"
                             "src"
                             "--output"
                             "files")
          (expect code :to-be 0)
          (expect (json-get stdout "mode") :to-equal "files")
          (expect (coerce (json-get stdout "paths") 'list) :to-equal (list "src/a.lisp")))))
  (it "accepts options after several paths and returns a version 2 envelope"
      (let ((files
             (list (list "/w/src/a.lisp" (format nil "hit~%hit~%"))
                   (list "/w/b.txt" (format nil "hit~%"))
                   (list "/w/outside.txt" (format nil "hit~%")))))
        (multiple-value-bind (code stdout)
            (dispatch-search (make-fake-search-boundaries :files files)
                             "search"
                             "hit"
                             "src"
                             "b.txt"
                             "--output"
                             "count")
          (expect code :to-be 0)
          (expect (json-kit:parse stdout)
                  :to-match-envelope
                  "command"
                  "search"
                  "status"
                  "ok"
                  "mode"
                  "count"
                  "total_matches"
                  3))))
  (it "reports partial only when the result limit cuts matching lines"
      (dolist
          (case '((1 3 "partial") (2 3 "partial") (3 0 "ok") (4 0 "ok")))
        (destructuring-bind (limit expected-code expected-status) case
          (multiple-value-bind (code stdout)
              (dispatch-search (make-fake-search-boundaries :files *command-files*)
                               "search"
                               "hit"
                               "--limit"
                               (princ-to-string limit)
                               "--context"
                               "0")
            (expect code :to-be expected-code)
            (expect (json-get stdout "status") :to-equal expected-status)
            (expect (json-get stdout "total_matches") :to-be 3)))))
  (it "exits 1 with input.syntax-error for an unclosed regex group"
      (multiple-value-bind (code stdout stderr)
          (dispatch-search (make-fake-search-boundaries :files *command-files*) "search" "a(")
        (expect code :to-be 1)
        (expect stdout :to-equal "")
        (expect (json-get stderr "error" "code") :to-equal "input.syntax-error")
        (expect (json-get stderr "error" "message") :to-contain "a(")
        (expect (json-get stderr "error" "repairs" 0 "command") :to-contain "--fixed")))
  (it "maps find's --type dir and --output tree for a directory"
      (let ((files (list (list "/w/src/a.lisp" "x") (list "/w/b.txt" "x"))))
        (multiple-value-bind (code stdout)
            (dispatch-search (make-fake-search-boundaries :files files) "find" "--type" "dir" "--output" "tree")
          (expect code :to-be 0)
          (expect (json-get stdout "mode") :to-equal "tree")
          (expect (json-get stdout "tree" "children" 0 "name") :to-equal "src"))))
  (it "runs code subcommands and overview for a name"
      (let ((boundaries
             (make-fake-search-boundaries :files
                                          (append *command-files* (list (list "/w/src/b.py" "print(1)"))))))
        (expect
         (json-get (nth-value 1 (dispatch-search boundaries "code" "outline" "src/a.lisp")) "symbols" 0 "name")
         :to-equal
         "hit")
        (expect (json-get (nth-value 1 (dispatch-search boundaries "code" "defs" "hit")) "defs" 0 "path")
                :to-equal
                "src/a.lisp")
        (expect (json-get (nth-value 1 (dispatch-search boundaries "code" "refs" "hit")) "total") :to-be 2)
        (expect (json-get (nth-value 1 (dispatch-search boundaries "overview")) "languages" 0 "lang")
                :to-equal
                "common-lisp")
        (expect (json-get (nth-value 1 (dispatch-search boundaries "overview")) "languages" 1 "lang")
                :to-equal
                "python")))
  (it "resolves a path from the global --root"
      (multiple-value-bind (code stdout)
          (dispatch-search (make-fake-search-boundaries :files (list (list "/w/abc.txt" "x")) :cwd "/")
                           "--root"
                           "/w"
                           "find"
                           "abc.txt")
        (expect code :to-be 0)
        (expect (json-get stdout "items" 0 "path") :to-equal "abc.txt")))
  (it "reports a missing --root directory as input.not-found"
      (multiple-value-bind (code stdout stderr)
          (dispatch-search (make-fake-search-boundaries :files *command-files*) "--root" "/nope" "overview")
        (declare (ignore stdout))
        (expect code :to-be 1)
        (expect (json-get stderr "error" "code") :to-equal "input.not-found")
        (expect (json-get stderr "error" "message") :to-equal "workspace root /nope does not exist"))))

(describe "aitools.search.presentation commands pass their flags to the flows"
  (it "maps search's boolean flags into the next command"
      (multiple-value-bind (code stdout)
          (dispatch-search
           (make-fake-search-boundaries :files (list (list "/w/a.txt" (format nil "a~%b~%c~%"))))
           "search"
           "--pattern"
           "xyz"
           "--fixed"
           "--ignore-case"
           "--word"
           "--line-regexp"
           "--invert"
           "--multiline"
           "--no-ignore"
           "--limit"
           "1"
           "--context"
           "0")
        (expect code :to-be 3)
        (expect (json-get stdout "next_commands" 0)
                :to-equal
                "aitools search --pattern xyz --fixed --ignore-case --word --line-regexp --invert --multiline --before 0 --after 0 --limit 3 --no-ignore")))
  (cl-weave:it-property
   "counts generated matching lines using a standard-input pattern"
   ((count (cl-weave:gen-integer :min 1 :max 12)))
   (let ((contents (with-output-to-string (out)
                     (loop repeat count do (format out "hit~%z~%")))))
     (multiple-value-bind (code stdout)
         (dispatch-search
          (make-fake-search-boundaries :files (list (list "/w/a.txt" contents))
                                       :stdin (format nil "hit~%"))
          "search" "--stdin" "--output" "count")
       (expect code :to-be 0)
       (expect (json-get stdout "total_matches") :to-be count))))
  (it "maps find's --executable, --empty, and --sizes"
      (let ((boundaries
             (make-fake-search-boundaries :files
                                          (list (list "/w/abc.sh" "#!" :mode #o755) (list "/w/b.txt" "b"))
                                          :directories
                                          (list "/w/abc"))))
        (expect (json-get (nth-value 1 (dispatch-search boundaries "find" "--executable")) "items" 0 "path")
                :to-equal
                "abc.sh")
        (multiple-value-bind (code stdout)
            (dispatch-search boundaries "find" "--empty" "--sizes" "--type" "dir")
          (expect code :to-be 0)
          (expect (json-get stdout "items" 0 "path") :to-equal "abc")
          (expect (json-get stdout "items" 0 "size") :to-be 0))))
  (it "maps code defs --prefix for a name"
      (let ((boundaries (make-fake-search-boundaries :files (list (list "/w/a.lisp" "(defun hiit ())")))))
        (expect
         (json-get (nth-value 1 (dispatch-search boundaries "code" "defs" "hi" "--prefix")) "defs" 0 "name")
         :to-equal
         "hiit")))
  (it "maps overview --no-ignore for a path"
      (let* ((boundaries (make-fake-search-boundaries :files (list (list "/w/abc.txt" "x"))))
             (stdout (nth-value 1 (dispatch-search boundaries "overview" "--no-ignore"))))
        (expect (json-get stdout "ignore_source") :to-equal "none")
        (expect (json-get stdout "entries" 0 "name") :to-equal "abc.txt"))))
