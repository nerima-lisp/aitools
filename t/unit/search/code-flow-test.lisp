(in-package #:aitools.search.test)

(defun lines (&rest lines)
  (format nil "~{~A~%~}" lines))

(defparameter *language-fixtures*
  `(("common-lisp" "/w/a.lisp"
     ,(lines "(defpackage #:demo (:use #:cl))" "" "(defun add (a b)" "  \"Add; (not a paren)\"" "  (+ a b))"
             "(defmacro with-x ((x) &body body)" "  `(let ((,x 1)) ,@body))" "(defstruct (point (:copier nil)) x y)")
     ((1 1 "package" "#:demo") (3 5 "function" "add") (6 7 "macro" "with-x") (8 8 "struct" "point")))
    ("emacs-lisp" "/w/a.el"
     ,(lines "(defvar my-count 0)" "(defun my-inc ()" "  (setq my-count (1+ my-count)))")
     ((1 1 "variable" "my-count") (2 3 "function" "my-inc")))
    ("scheme" "/w/a.scm"
     ,(lines "(define (square x)" "  (* x x))" "(define limit 10)")
     ((1 2 "function" "square") (3 3 "variable" "limit")))
    ("clojure" "/w/a.clj"
     ,(lines "(ns demo.core)" "(defn greet [name]" "  (str \"hi \" name))")
     ((1 1 "namespace" "demo.core") (2 3 "function" "greet")))
    ("rust" "/w/a.rs"
     ,(lines "pub struct Point {" "    x: i32," "}" "" "pub fn len(p: &Point) -> i32 {" "    p.x" "}" "const MAX: u32 = 3;")
     ((1 3 "struct" "Point") (5 7 "function" "len") (8 8 "constant" "MAX")))
    ("go" "/w/a.go"
     ,(lines "type Server struct {" "	port int" "}" "" "func (s *Server) Start() {" "	run()" "}" "func main() {" "}")
     ((1 3 "struct" "Server") (5 7 "method" "Start") (8 9 "function" "main")))
    ("python" "/w/a.py"
     ,(lines "class Greeter:" "    def hello(self):" "        return 1" "" "    def bye(self):" "        pass" "def top():" "    pass")
     ((1 6 "class" "Greeter") (2 3 "function" "hello") (5 6 "function" "bye") (7 8 "function" "top")))
    ("javascript" "/w/a.js"
     ,(lines "export function load(x) {" "  return x;" "}" "const run = async () => {" "  await load(1);" "};")
     ((1 3 "function" "load") (4 6 "function" "run")))
    ("typescript" "/w/a.ts"
     ,(lines "export interface Shape {" "  area(): number;" "}" "type Id = string;")
     ((1 3 "interface" "Shape") (4 4 "type" "Id")))
    ("nix" "/w/a.nix"
     ,(lines "{" "  name = \"demo\";" "  build = {" "    enable = true;" "  };" "}")
     ((2 2 "attribute" "name") (3 5 "attribute" "build") (4 4 "attribute" "enable")))
    ("shell" "/w/a.sh"
     ,(lines "greet() {" "  echo hi" "}" "function bye {" "  echo bye" "}")
     ((1 3 "function" "greet") (4 6 "function" "bye")))
    ("markdown" "/w/a.md"
     ,(lines "# Title" "text" "## Part" "```" "# not a heading" "```" "## Next" "end")
     ((1 8 "heading" "Title") (3 6 "heading" "Part") (7 8 "heading" "Next")))))

(defun outline-of (path content)
  (multiple-value-bind (kind fields)
      (run-flow #'code-outline/k (make-fake-search-boundaries :files (list (list path content))) :path path)
    (expect kind :to-be :ok)
    (mapcar (lambda (symbol)
              (list (jfield symbol "line") (jfield symbol "end_line") (jfield symbol "kind") (jfield symbol "name")))
            (field fields "symbols"))))

(describe "aitools.search.application code-outline/k per language"
  (it-each (("common-lisp") ("emacs-lisp") ("scheme") ("clojure") ("rust") ("go") ("python")
            ("javascript") ("typescript") ("nix") ("shell") ("markdown"))
      "outlines ~A definitions with estimated end lines"
      (language)
    (destructuring-bind (path content expected) (rest (assoc language *language-fixtures* :test #'string=))
      (expect (outline-of path content) :to-equal expected)))

  (describe "Rust impl blocks"
    (it-property "outlines an inherent impl"
        ((name (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "PointABC")))
      (expect (outline-of "/w/a.rs" (lines (format nil "impl ~A {" name) "}"))
              :to-equal (list (list 1 2 "impl" name))))
    (it-property "outlines a trait impl"
        ((name (cl-weave:gen-string :min-length 1 :max-length 16 :alphabet "PointABC")))
      (expect (outline-of "/w/a.rs" (lines (format nil "impl Display for ~A {" name) "}"))
              :to-equal (list (list 1 2 "impl" name)))))

  (it-property "rejects a file in no supported language"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let ((path (format nil "/w/a~A.txt" suffix)))
      (multiple-value-bind (kind fields)
          (run-flow (function code-outline/k) (make-fake-search-boundaries :files (list (list path "x"))) :path path)
        (expect kind :to-be :error)
        (expect (getf fields :code) :to-equal "input.unsupported-language")
        (expect (getf fields :message) :to-contain path)
        (expect (getf (first (getf fields :repairs)) :command) :to-equal (format nil "aitools read ~A" path)))))

  (it "is partial below the total and complete at the limit"
    (loop for limit from 0 to 2 do
      (multiple-value-bind (kind fields)
          (run-flow (function code-outline/k)
                    (make-fake-search-boundaries :files (list (list "/w/a.el" (lines "(defvar a 1)" "(defvar b 2)"))))
                    :path "a.el" :limit limit)
        (expect kind :to-be (if (< limit 2) :partial :ok))
        (expect (field fields "total") :to-be 2)
        (expect (length (field fields "symbols")) :to-be limit)))))

(defparameter *code-files*
  (list (list "/w/src/core.lisp" (lines "(defun parse (x)" "  (parse-inner x))" "(defun parse-inner (x) x)"))
        (list "/w/src/use.lisp" (lines "(parse 1)" "(reparse 2)" "(list 'parse)"))
        (list "/w/notes.txt" "parse")))

(describe "aitools.search.application code-defs/k and code-refs/k"
  (describe "definition name filters"
    (flet ((defs (name &rest arguments)
             (let* ((content (lines (format nil "(defun ~A (x)" name)
                                    (format nil "  (~A-inner x))" name)
                                    (format nil "(defun ~A-inner (x) x)" name)))
                    (boundaries (make-fake-search-boundaries :files (list (list "/w/src/core.lisp" content)
                                                                            (list "/w/notes.txt" name)))))
               (mapcar (lambda (def) (list (jfield def "path") (jfield def "line") (jfield def "name")))
                       (field (nth-value 1 (apply (function run-flow) (function code-defs/k) boundaries
                                                  :name name arguments)) "defs")))))
      (it-property "finds definitions by exact name"
          ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
        (let ((name (concatenate (quote string) "parse" suffix)))
          (expect (defs name) :to-equal (list (list "src/core.lisp" 1 name)))))
      (it-property "finds definitions by prefix"
          ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
        (let ((name (concatenate (quote string) "parse" suffix)))
          (expect (defs name :prefix t)
                  :to-equal (list (list "src/core.lisp" 1 name)
                                  (list "src/core.lisp" 3 (concatenate (quote string) name "-inner"))))))
      (it-property "excludes functions when asked for macros"
          ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
        (let ((name (concatenate (quote string) "parse" suffix)))
          (expect (defs name :kind "function") :to-equal (list (list "src/core.lisp" 1 name)))
          (expect (defs name :kind "macro") :to-equal nil)))))

  (it-property "returns whole-identifier references only, marking the defining line def"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((name (concatenate (quote string) "parse" suffix))
           (definition (format nil "(defun ~A (x)" name))
           (files (list (list "/w/src/core.lisp" (lines definition (format nil "  (~A-inner x))" name)
                                                         (format nil "(defun ~A-inner (x) x)" name)))
                        (list "/w/src/use.lisp" (lines (format nil "(~A 1)" name) (format nil "(re~A 2)" name)
                                                        (format nil "(list ~C~A)" (code-char 39) name)))
                        (list "/w/notes.txt" name))))
      (multiple-value-bind (kind fields) (run-flow (function code-refs/k) (make-fake-search-boundaries :files files) :name name)
        (expect kind :to-be :ok)
        (expect (mapcar (lambda (ref) (list (jfield ref "path") (jfield ref "line") (jfield ref "kind")))
                        (field fields "refs"))
                :to-equal (list (list "src/core.lisp" 1 "def") (list "src/use.lisp" 1 "ref") (list "src/use.lisp" 3 "ref")))
        (expect (jfield (first (field fields "refs")) "text") :to-equal definition)))))

(describe "aitools.search.application overview/k"
  (it-property "summarizes languages, build files, and entries"
      ((extra (gen-integer :min 0 :max 20)))
    (let* ((source (with-output-to-string (out)
                     (write-string (lines "(defun a ())" "(defun b ())" "") out)
                     (loop repeat extra do (write-line "x" out))))
           (boundaries (make-fake-search-boundaries
                        :files (list (list "/w/flake.nix" (lines "{" "}"))
                                     (list "/w/demo.asd" (lines "(defsystem \"demo\")"))
                                     (list "/w/src/a.lisp" source)
                                     (list "/w/src/b.py" (lines "x = 1"))
                                     (list "/w/logo.png" (coerce #(137 80 78 71 0 0) (quote (vector (unsigned-byte 8)))))))))
      (multiple-value-bind (kind fields) (run-flow (function overview/k) boundaries)
        (expect kind :to-be :ok)
        (expect (field fields "root") :to-equal "/w")
        (expect (field fields "ignore_source") :to-equal "builtin")
        (expect (mapcar (lambda (row) (list (jfield row "lang") (jfield row "files") (jfield row "lines")))
                        (field fields "languages"))
                :to-equal (list (list "common-lisp" 2 (+ 4 extra)) (list "nix" 1 2) (list "python" 1 1)))
        (expect (field fields "build_files") :to-equal (list "demo.asd" "flake.nix"))
        (expect (mapcar (lambda (entry) (jfield entry "name")) (field fields "entries"))
                :to-equal (list "demo.asd" "flake.nix" "logo.png" "src")))))

  (it "cuts the language list below its total and accepts the boundary"
    (loop for limit from 0 to 2 do
      (multiple-value-bind (kind fields)
          (run-flow (function overview/k) (make-fake-search-boundaries :files (list (list "/w/a.lisp" "x") (list "/w/b.py" "y"))) :limit limit)
        (expect kind :to-be (if (< limit 2) :partial :ok))
        (expect (length (field fields "languages")) :to-be limit)
        (expect (field fields "languages_total") :to-be 2)))))

(describe "aitools.search.application code-outline/k errors"
  (it-property "reports a missing file of a supported language as input.not-found with a find repair"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((name (format nil "nope~A.lisp" suffix))
           (path (concatenate (quote string) "src/" name)))
      (multiple-value-bind (kind fields)
          (run-flow (function code-outline/k) (make-fake-search-boundaries :directories (list "/w/src")) :path path)
        (expect kind :to-be :error)
        (expect (getf fields :code) :to-equal "input.not-found")
        (expect (getf (first (getf fields :repairs)) :command) :to-equal (format nil "aitools find ~A" name)))))

  (it-property "reports a binary file as input.unsupported-format with an info repair"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let ((name (format nil "bin~A.lisp" suffix)))
      (multiple-value-bind (kind fields)
          (run-flow (function code-outline/k)
                    (make-fake-search-boundaries :files (list (list (concatenate (quote string) "/w/" name)
                                                                    (coerce #(40 0 41) (quote (vector (unsigned-byte 8)))))))
                    :path name)
        (expect kind :to-be :error)
        (expect (getf fields :code) :to-equal "input.unsupported-format")
        (expect (getf (first (getf fields :repairs)) :command) :to-equal (format nil "aitools info ~A" name)))))

  (it-property "names a file outside the workspace by its absolute path"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let ((path (format nil "/other/a~A.lisp" suffix)))
      (multiple-value-bind (kind fields)
          (run-flow (function code-outline/k)
                    (make-fake-search-boundaries :files (list (list path (lines "(defun o ())"))) :directories (list "/w"))
                    :path path)
        (expect kind :to-be :ok)
        (expect (field fields "path") :to-equal path)))))

