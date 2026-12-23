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
            ("/w/a.sh" "a() {" "function b" "}" "" "# }" "'" "\"" "\"$(" "cat <<b" "b" "\\"))
          do (dolist (left fragments)
               (dolist (right fragments)
                 (ranges-of path (first fragments) left right (second fragments) "" "}"))))))
