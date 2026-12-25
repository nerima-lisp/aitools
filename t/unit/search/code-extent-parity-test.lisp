(in-package #:aitools.search.test)

(defun %symbol-ranges (path content)
  "Every definition `read --symbol` finds, in the shape of OUTLINE-OF."
  (mapcar (lambda (definition)
            (list (aitools.inspect.domain:definition-line definition)
                  (aitools.inspect.domain:definition-end-line definition)
                  (aitools.inspect.domain:definition-kind definition)
                  (aitools.inspect.domain:definition-name definition)))
          (aitools.inspect.domain:find-definitions
           (aitools.text.domain:decode-text-lines (%bytes content))
           (aitools.text.domain:language-for-path path))))

(defun %with-crlf (content)
  (with-output-to-string (out)
    (loop for char across content
          do (when (char= char #\Newline) (write-char #\Return out))
             (write-char char out))))

(defun ranges-of (path &rest source)
  "The outline of SOURCE lines, once both scanners agree on it for LF and CRLF."
  (let* ((content (format nil "~{~A~%~}" source))
         (expected (outline-of path content)))
    (dolist (variant (list content (%with-crlf content)
                           (string-right-trim '(#\Newline) content)))
      (expect (outline-of path variant) :to-equal expected)
      (expect (%symbol-ranges path variant) :to-equal expected))
    expected))

(describe "definition extents across multi-line strings"
  (it "keeps a Rust string open across lines"
    (expect (ranges-of "/w/a.rs" "fn sample() {" "    let s = \"start" "} not code \\\" }" "end\";" "}"
                       "fn later() {}")
            :to-equal '((1 5 "function" "sample") (6 6 "function" "later"))))

  (it "keeps a Nix string open across lines and interpolations"
    (expect (ranges-of "/w/a.nix" "attrs = {" "  a = \"x" "} ${f \"}\" ''}''} $${ \\${" "\";" "};" "next = {};")
            :to-equal '((1 5 "attribute" "attrs") (2 4 "attribute" "a") (6 6 "attribute" "next"))))

  (it "keeps a shell string open across lines"
    (expect (ranges-of "/w/a.sh" "a() {" "  x=\"start" "} \\\" }" "end\"" "}" "b() { :; }")
            :to-equal '((1 5 "function" "a") (6 6 "function" "b"))))

  (it "ends an unterminated JavaScript, TypeScript, or Go string at its line"
    (expect (ranges-of "/w/a.js" "function a() {" "  x = \"open" "}" "function b() {}")
            :to-equal '((1 3 "function" "a") (4 4 "function" "b")))
    (expect (ranges-of "/w/a.ts" "function a() {" "  x = \"open" "}" "function b() {}")
            :to-equal '((1 3 "function" "a") (4 4 "function" "b")))
    (expect (ranges-of "/w/a.go" "func a() {" "  x := \"open" "}" "func b() {}")
            :to-equal '((1 3 "function" "a") (4 4 "function" "b")))))

(describe "definition extents across nested Nix strings"
  (it "follows an indented string nested in an interpolation"
    (expect (ranges-of "/w/a.nix" "attrs = {" "  a = ''" "    ${f '' } '' \"}\"} }" "    }" "  '';" "};" "next = {};")
            :to-equal '((1 6 "attribute" "attrs") (2 5 "attribute" "a") (7 7 "attribute" "next"))))

  (it "leaves escaped interpolations and lone quotes in an indented string as text"
    (expect (ranges-of "/w/a.nix" "attrs = {" "  a = ''" "    ''${ ''\\${ $${ ''$x ''' } it's }" "  '';" "};" "next = {};")
            :to-equal '((1 5 "attribute" "attrs") (2 4 "attribute" "a") (6 6 "attribute" "next"))))

  (it "ignores a lone quote outside strings"
    (expect (ranges-of "/w/a.nix" "x' = {" "  y = f' { };" "};")
            :to-equal '((1 3 "attribute" "x'") (2 2 "attribute" "y")))))

(describe "definition extents in shell functions"
  (it "does not open a string at an escaped quote"
    (expect (ranges-of "/w/a.sh" "a() {" "  echo \\\" \\{" "}" "b() { :; }")
            :to-equal '((1 3 "function" "a") (4 4 "function" "b"))))

  (it "starts a comment only at the start of a word"
    (expect (ranges-of "/w/a.sh" "a() {" "  n=$# m=\"one" "two\" x=${y#z}" "  :;# it's }" "}" "b() { :; }")
            :to-equal '((1 5 "function" "a") (6 6 "function" "b")))
    (expect (aitools.text.domain::%shell-comment-start-p (%bytes "# x") 0) :to-be-truthy))

  (it-each (("cat <<EOF") ("cat <<'EOF' | tr a b") ("cat <<-EOF") ("cat << EOF # it's")
            ("cat <<A <<EOF") ("cat <<EOF; echo $((1<<2))"))
      "skips the body of the here-document ~S opens"
      (opening)
    (expect (ranges-of "/w/a.sh" "a() {" (format nil "  ~A" opening) "don't } 5\" {" "A" "EOF" "}" "b() { :; }")
            :to-equal '((1 6 "function" "a") (7 7 "function" "b"))))

  (it "follows a command substitution inside a double-quoted string"
    (expect (ranges-of "/w/a.sh" "a() {" "  x=\"$(cat <<EOF" "{\"name\": \"it's\"} )" "EOF" ")\"" "}" "b() { :; }")
            :to-equal '((1 6 "function" "a") (7 7 "function" "b")))
    (expect (ranges-of "/w/a.sh" "a() {" "  x=\"${y:-it's} $((1 + (2))) $(f \")}\" ')')\"" "}" "b() { :; }")
            :to-equal '((1 3 "function" "a") (4 4 "function" "b"))))

  (it "reads a comment in backquotes"
    (expect (ranges-of "/w/a.sh" "a() {" "  f `# it's verbose` \\" "    -v" "}" "b() { :; }")
            :to-equal '((1 4 "function" "a") (5 5 "function" "b"))))

  (it "accepts a tab-indented terminator only after <<-"
    (expect (ranges-of "/w/a.sh" "a() {" "  cat <<-EOF" "it's }" (format nil "~CEOF" #\Tab) "}" "b() { :; }")
            :to-equal '((1 5 "function" "a") (6 6 "function" "b")))
    (expect (ranges-of "/w/a.sh" "a() {" "  cat <<EOF" "it's }" (format nil "~CEOF" #\Tab) "EOF" "}")
            :to-equal '((1 6 "function" "a"))))

  (it "reads a here-string, a shift, and an unterminated here-document as code"
    (expect (ranges-of "/w/a.sh" "a() {" "  cat <<<EOF" "}" "EOF" "b() { :; }")
            :to-equal '((1 3 "function" "a") (5 5 "function" "b")))
    (expect (ranges-of "/w/a.sh" "a() {" "  cat <<EOF" "}" "b() { :; }")
            :to-equal '((1 3 "function" "a") (4 4 "function" "b")))
    (expect (ranges-of "/w/a.sh" "a() {" "  cat <<" "}")
            :to-equal '((1 3 "function" "a")))
    (expect (ranges-of "/w/a.sh" "a() { cat <<")
            :to-equal '((1 1 "function" "a")))))

(describe "definition extents across case in a command substitution"
  (it-each (("x=\"$(case \"$1\" in a) echo \"don't\" ;; esac)\"")
            ("x=\"$(case $1 in (a) echo \"don't\" ;; (b|c) (d) ;; esac)\"")
            ("x=\"$(case $1 in a) ;; b) ;& c) ;;& *) echo \"don't\"; esac; f \")}\")\"")
            ("x=\"$(case $(f $1) in a) echo $(case $2 in b) g \"it's\" ;; esac) ;; esac)\"")
            ("x=\"$(case $1 in a) case $2 in b) ;; esac ;; c) echo \"it's\" ;; esac)\"")
            ("x=\"$(case $1 in (a) case $2 in b) ;; esac ;; c) echo \"it's\" ;; esac)\"")
            ("x=\"$(if f; then case $1 in a) { g; } esac; fi; echo \"it's\")\"")
            ("x=\"$(f `case $1 in a) g \"it's\" ;; esac`)\"")
            ("x=\"$(case $1 in a) (f) esac; echo \"it's\")\"")
            ("x=\"$(case $1 in esac; echo \"it's\")\"")
            ("x=\"$(! case $1 in a) echo esac ;; b) echo \"it's\" ;; esac)\""))
      "closes the substitution of ~A after esac"
      (line)
    (expect (ranges-of "/w/a.sh" "a() {" (format nil "  ~A" line) "}" "b() { :; }")
            :to-equal '((1 3 "function" "a") (4 4 "function" "b"))))

  (it-each (("x=\"$((case + 1))\"")
            ("x=\"$((1 + (case)))\"")
            ("x=\"$(a=(case b); f)\"")
            ("x=\"$(a+=(case b); f)\"")
            ("x=\"$(case $1 in *) echo ${1%%(*} ;; esac)\"")
            ("x=\"$(case $1 in *) echo ${1#*)} \"it's\" ;; esac)\"")
            ("x=\"$(case $1 {a) f ;; })\"")
            ("x=\"$(g() { case $1 in a) echo \"don't\" ;; esac; }; g)\""))
      "ends the substitution of ~A inside its function"
      (line)
    (expect (ranges-of "/w/a.sh" "a() {" (format nil "  ~A" line) "}" "b() { :; }")
            :to-equal '((1 3 "function" "a") (4 4 "function" "b"))))

  (it "keeps a parenthesis in an expansion from borrowing a later one"
    (expect (ranges-of "/w/a.sh" "a() {" "  x=\"$(case $1 in *) echo ${1%%(*} ;; esac)\"" "}"
                       "b() {" "  y=\"$(case $1 in x) ;; y) ;; esac)\"" "  echo \")\"" "}")
            :to-equal '((1 3 "function" "a") (4 7 "function" "b"))))

  (it "follows case clauses on their own lines"
    (expect (ranges-of "/w/a.sh" "a() {" "  x=\"$(" "    case $1 in" "      a) echo \"don't\" ;; # it's )"
                       "      b)" "        f ;;" "    esac" "  )\"" "}" "b() { :; }")
            :to-equal '((1 9 "function" "a") (10 10 "function" "b"))))

  (it-each (("echo case closed") ("echo $(date) case closed") ("echo then case closed")
            ("lowercase x") ("f; showcase x") ("f --case x") ("f \\~%  case x") ("case=1; f")
            ("echo `date` case closed") ("echo a \\; case closed")
            ("case $1 in a) echo $(date) case closed ;; esac")
            ("case $1 in a) echo $((n+1)) case closed ;; esac")
            ("case $1 in a) echo $(case b in (b) ;; esac) case closed ;; esac")
            ("case $1 in a) echo `date` case closed ;; esac"))
      "reads ~S as words, not as a case command"
      (command)
    (let ((lines (count #\~ command)))
      (expect (ranges-of "/w/a.sh" "a() {" (format nil "  x=\"$(~?)\"" command nil) "}" "b() { :; }")
              :to-equal `((1 ,(+ 3 lines) "function" "a")
                          (,(+ 4 lines) ,(+ 4 lines) "function" "b"))))))

(describe "definition extents across empty Markdown headings"
  (it "ends a section at a heading without text"
    (expect (ranges-of "/w/a.md" "# A" "text" "#" "more" "# B")
            :to-equal '((1 2 "heading" "A") (3 4 "heading" "") (5 5 "heading" "B")))
    (expect (ranges-of "/w/a.md" "## A" "###" "x" "##" "y" "#" "z")
            :to-equal '((1 3 "heading" "A") (2 3 "heading" "") (4 5 "heading" "")
                        (6 7 "heading" ""))))

  (it "reads seven number signs, a tag, and a fenced line as text"
    (expect (ranges-of "/w/a.md" "# A" "#######" "#tag" "```" "#" "```" "# B")
            :to-equal '((1 6 "heading" "A") (7 7 "heading" "B")))))

(describe "definition extents across mixed Python indentation"
  (it-each ((8 (1 1)) (9 (1 2)) (4 (1 1)))
      "compares a tab with ~D spaces by the next multiple of 8"
      (width range)
    (expect (first (ranges-of "/w/a.py" (format nil "~Cdef f():" #\Tab)
                              (format nil "~Apass" (make-string width :initial-element #\Space))))
            :to-equal (append range '("function" "f"))))

  (it "advances a tab after spaces to the same stop"
    (expect (ranges-of "/w/a.py" (format nil "    ~Cdef f():" #\Tab)
                       "         pass" "        x = 1")
            :to-equal '((1 2 "function" "f")))))

(describe "definition extents and line breaks"
  (it "continues a JavaScript string over an escaped line break"
    (expect (ranges-of "/w/a.js" "function a() {" "  const s = \"x\\" "}y\";" "  return 1;" "}")
            :to-equal '((1 5 "function" "a"))))

  (it "keeps a carriage return that ends no line"
    (expect (outline-of "/w/a.js" (format nil "function a() {~C x~%}~C" #\Return #\Return))
            :to-equal '((1 2 "function" "a"))))

  (it "ends a bodiless definition on its own line before a comment and a blank line"
    (expect (ranges-of "/w/a.ts" "type A = B // note" "" "type C = D")
            :to-equal '((1 1 "type" "A") (3 3 "type" "C"))))

  (it "agrees with --symbol on every pair of fragments"
    (loop for (path . fragments) in
          '(("/w/a.rs" "fn a() {" "fn b()" "}" "" "// }" "\"" "'a" "'}'" "r#\"" "\\")
            ("/w/a.ts" "function a() {" "type B = C" "}" "" "// }" "`${" "\"\\" "'" "/*")
            ("/w/a.go" "func a() {" "type B int" "}" "" "// }" "`" "\"\\" "'}'")
            ("/w/a.nix" "a = {" "b = c" "};" "" "# }" "''" "${" "\"" "\\")
            ("/w/a.sh" "a() {" "function b" "}" "" "# }" "'" "\"" "\"$(" "cat <<b" "b" "\\")
            ("/w/a.md" "# a" "## b" "#" "##" "" "#######" "#tag" "```" "    # x" "# d #"))
          do (dolist (left fragments)
               (dolist (right fragments)
                 (ranges-of path (first fragments) left right (second fragments) "" "}")))))

  (it "agrees with --symbol on every pair of Python lines, > standing for a tab"
    (flet ((tabbed (line) (substitute #\Tab #\> line)))
      (let ((fragments (mapcar #'tabbed '(">def b():" "    pass" ">pass" "        pass" "  >x = 1"
                                          "" "\"\"\"" "# x"))))
        (dolist (left fragments)
          (dolist (right fragments)
            (ranges-of "/w/a.py" "def a():" left right (tabbed ">def c():") "" "x = 2")))))))
