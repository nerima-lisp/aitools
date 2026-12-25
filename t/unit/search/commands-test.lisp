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

  (it "describes a truncated search as continued with --offset"
    (let* ((registry (aitools.protocol.application:make-command-registry))
           (schema (progn
                     (aitools.search.presentation:register-search-commands registry (make-fake-search-boundaries))
                     (find "search" (aitools.protocol.application:all-command-schemas registry)
                           :key #'aitools.protocol.domain:command-schema-name :test #'string=)))
           (truncated (find "truncated" (aitools.protocol.domain:command-schema-output-fields schema)
                            :key (lambda (field) (getf field :name)) :test #'equal)))
      (expect (getf truncated :description) :to-contain "--offset")))

  (it "treats the first positional as a path once --pattern supplies the pattern"
    (multiple-value-bind (code stdout)
        (dispatch-search (make-fake-search-boundaries :files *command-files*) "search" "--pattern" "hit" "src" "--output" "files")
      (expect code :to-be 0)
      (expect (json-get stdout "mode") :to-equal "files")
      (expect (coerce (json-get stdout "paths") 'list) :to-equal '("src/a.lisp"))))

  (it "accepts options after several paths and returns a version 2 envelope"
    (multiple-value-bind (code stdout)
        (dispatch-search
         (make-fake-search-boundaries :files *command-files*)
         "search" "hit" "src" "b.txt" "--output" "count")
      (expect code :to-be 0)
      (expect (json-kit:parse stdout)
              :to-match-envelope
              "command" "search"
              "status" "ok"
              "mode" "count"
              "total_matches" 3)))

  (it "exits 3 with status partial when --limit cuts the result"
    (multiple-value-bind (code stdout)
        (dispatch-search (make-fake-search-boundaries :files *command-files*) "search" "hit" "--limit" "1" "--context" "0")
      (expect code :to-be 3)
      (expect (json-get stdout "status") :to-equal "partial")
      (expect (json-get stdout "total_matches") :to-be 3)))

  (it "exits 1 with input.syntax-error on stderr for an invalid regex"
    (multiple-value-bind (code stdout stderr) (dispatch-search (make-fake-search-boundaries :files *command-files*) "search" "a(")
      (expect code :to-be 1)
      (expect stdout :to-equal "")
      (expect (json-get stderr "error" "code") :to-equal "input.syntax-error")
      (expect (json-get stderr "error" "repairs" 0 "command") :to-contain "--fixed")))

  (it "maps find's --type dir and --output tree"
    (multiple-value-bind (code stdout)
        (dispatch-search (make-fake-search-boundaries :files *command-files*) "find" "--type" "dir" "--output" "tree")
      (expect code :to-be 0)
      (expect (json-get stdout "mode") :to-equal "tree")
      (expect (json-get stdout "tree" "children" 0 "name") :to-equal "src")))

  (it "runs the code subcommands and overview"
    (let ((boundaries (make-fake-search-boundaries :files *command-files*)))
      (expect (json-get (nth-value 1 (dispatch-search boundaries "code" "outline" "src/a.lisp")) "symbols" 0 "name")
              :to-equal "hit")
      (expect (json-get (nth-value 1 (dispatch-search boundaries "code" "defs" "hit")) "defs" 0 "path") :to-equal "src/a.lisp")
      (expect (json-get (nth-value 1 (dispatch-search boundaries "code" "refs" "hit")) "total") :to-be 2)
      (expect (json-get (nth-value 1 (dispatch-search boundaries "overview")) "languages" 0 "lang") :to-equal "common-lisp")))

  (it "resolves the workspace from the global --root"
    (multiple-value-bind (code stdout)
        (dispatch-search (make-fake-search-boundaries :files *command-files* :cwd "/") "--root" "/w" "find" "b.txt")
      (expect code :to-be 0)
      (expect (json-get stdout "items" 0 "path") :to-equal "b.txt")))

  (it "reports a missing --root directory as input.not-found"
    (multiple-value-bind (code stdout stderr)
        (dispatch-search (make-fake-search-boundaries :files *command-files*) "--root" "/nope" "overview")
      (declare (ignore stdout))
      (expect code :to-be 1)
      (expect (json-get stderr "error" "code") :to-equal "input.not-found")))
  (labels ((selected-ranges (path content name)
             (aitools.inspect.application:resolve-selector/k
              (aitools.text.domain:split-text-lines content)
              (aitools.kernel.domain:make-symbol-selector name)
              :path path :on-selected #'identity
              :on-no-match (lambda (candidates) (declare (ignore candidates)) nil)
              :on-ambiguous (lambda (candidates) (declare (ignore candidates)) nil)
              :on-invalid (lambda (code message) (declare (ignore code message)) nil)))
           (consistent (path content name &optional broken)
             (let ((outline (find name (outline-of path content) :key #'fourth :test #'equal))
                   (ranges (selected-ranges path content name)))
               (and outline
                  (equal ranges (list (cons (first outline)
                                            (+ (second outline) (if broken 1 0)))))))))
    (aitools.test.support:with-reached-classes ((reach :empty :multibyte :crlf :error))
      (cl-weave:it-property
          "inspect symbol and code outline agree"
          ((seed (gen-integer :min 0 :max 100))
           (stem (cl-weave:gen-member (list "probe" "調べ")))
           (ending (cl-weave:gen-member (list (string #\Newline) (format nil "~C~%" #\Return))))
           (body (cl-weave:gen-member (list "" "x" "日本"))))
        (let ((name (format nil "~A~D" stem seed)))
          (reach (aitools.test.support:text-classes (concatenate 'string name ending)))
          (when (string= body "") (reach '(:empty)))
          (loop for (path control) in '(("/w/probe.lisp" "(defun ~A ()~A  \"~A)\")~A")
                                        ("/w/probe.rs" "fn ~A() {~A  let s = \"~A}\";~A}")
                                        ("/w/probe.md" "# ~A~Abody ~A~A"))
                for content = (format nil control name ending body ending)
                ;; The Rust outline reads ASCII identifiers only.
                unless (and (string= path "/w/probe.rs") (find :multibyte (aitools.test.support:text-classes name)))
                do (expect (consistent path content name) :to-be-truthy)
                   (expect (selected-ranges path content (concatenate 'string name "-absent")) :to-be nil)
                   (reach '(:error))))))
    (it "inspect symbol and code outline agree broken end range is detected"
      (let ((broken (consistent "/w/probe.lisp" (lines "(defun probe ()" "  1)") "probe" t)))
        (expect broken :to-be-falsy)))))

(describe "aitools.search.presentation commands pass their flags to the flows"
  (it "maps search's boolean flags, as the partial result's next command shows"
    (multiple-value-bind (code stdout)
        (dispatch-search (make-fake-search-boundaries :files (list (list "/w/a.txt" (format nil "a~%b~%c~%"))))
                         "search" "--pattern" "x" "--fixed" "--ignore-case" "--word" "--line-regexp" "--invert"
                         "--multiline" "--no-ignore" "--limit" "1" "--context" "0")
      (expect code :to-be 3)
      (expect (json-get stdout "next_commands" 0)
              :to-equal (format nil "aitools search --pattern x --fixed --ignore-case --word --line-regexp --invert ~
                                     --multiline --before 0 --after 0 --limit 1 --offset 1 --no-ignore"))))

  (it "reads the search pattern from standard input with --stdin"
    (multiple-value-bind (code stdout)
        (dispatch-search (make-fake-search-boundaries :files *command-files* :stdin (format nil "hit~%")) "search" "--stdin" "--output" "count")
      (expect code :to-be 0)
      (expect (json-get stdout "total_matches") :to-be 3)))

  (it "maps find's --executable, --empty, and --sizes"
    (let ((boundaries (make-fake-search-boundaries :files '(("/w/run.sh" "#!" :mode #o755) ("/w/b.txt" "b")) :directories '("/w/empty"))))
      (expect (json-get (nth-value 1 (dispatch-search boundaries "find" "--executable")) "items" 0 "path") :to-equal "run.sh")
      (multiple-value-bind (code stdout) (dispatch-search boundaries "find" "--empty" "--sizes" "--type" "dir")
        (expect code :to-be 0)
        (expect (json-get stdout "items" 0 "path") :to-equal "empty")
        (expect (json-get stdout "items" 0 "size") :to-be 0))))

  (it "maps code defs --prefix and overview --no-ignore"
    (let ((boundaries (make-fake-search-boundaries :files *command-files*)))
      (expect (json-get (nth-value 1 (dispatch-search boundaries "code" "defs" "hi" "--prefix")) "defs" 0 "name") :to-equal "hit")
      (expect (json-get (nth-value 1 (dispatch-search boundaries "overview" "--no-ignore")) "ignore_source") :to-equal "none"))))
