(in-package #:aitools.search.test)

(describe "aitools.search.domain definition extents: language literals"
  (it "skips nested JavaScript template substitutions"
    (expect (outline-of "/w/a.ts"
                        (lines "function f() {"
                               "  const value = `${`}`}`;"
                               "  return value;" "}" "function b() {}"))
            :to-equal (list (list 1 4 "function" "f") (list 5 5 "function" "b"))))

  (it "skips Go rune literals"
    (expect (outline-of "/w/a.go" (lines "func f() {"
                                         "  close := '}'" "}" "func b() {}"))
            :to-equal (list (list 1 3 "function" "f") (list 4 4 "function" "b"))))

  (it "skips Go raw string literals"
    (expect (outline-of "/w/a.go" (lines "func f() {"
                                         "  close := `}`" "}" "func b() {}"))
            :to-equal (list (list 1 3 "function" "f") (list 4 4 "function" "b"))))

  (it "keeps Rust lifetimes in function signatures outside string skipping"
    (expect (outline-of "/w/a.rs"
                        (lines "fn f<'a>(x: &'a str) {"
                               "  use_value(x);" "}" "fn later() {}"))
            :to-equal (list (list 1 3 "function" "f") (list 4 4 "function" "later"))))

  (it "handles complete and incomplete Rust character literals"
    (expect (outline-of "/w/a.rs"
                          (lines "fn f() {" "  let close = '}';"
                                 "  let unicode = '\\u{7d}';" "  let hex = '\\x7d';"
                                 "  let newline = '\\n';" "  use_value(close);" "}" "fn later() {}"))
              :to-equal (list (list 1 7 "function" "f") (list 8 8 "function" "later")))
      (expect (outline-of "/w/a.rs"
                          (lines "fn f() {" "  let value = '" "  }" "fn later() {}"))
              :to-equal (list (list 1 3 "function" "f") (list 4 4 "function" "later")))
      (expect (outline-of "/w/a.rs"
                          (lines "fn f() {"
                                 "  let value = '\\" "  }" "fn later() {}"))
              :to-equal (list (list 1 3 "function" "f") (list 4 4 "function" "later")))
      (expect (outline-of "/w/a.rs"
                          (lines "fn f() {" "  let value = '\\u{" "  }'" "fn later() {}"))
              :to-equal (list (list 1 3 "function" "f") (list 4 4 "function" "later"))))

  (it "scans a terminal Rust byte prefix in the production parser"
    (let ((octets (%bytes "fn f() { b")))
      (expect (outline-of "/w/a.rs" "fn f() { b")
              :to-equal (list (list 1 1 "function" "f")))
      (expect (aitools.search.domain::%brace-end octets 0 "//" '("/*" "*/") "rust")
              :to-be (1- (length octets)))))

  (it "skips nested Common Lisp and Scheme block comments"
    (expect (outline-of "/w/a.lisp"
                          (lines "(defun f ()"
                                 "  #| outer #| inner |# ) |#" "  (work)" ")" "(defun g ())"))
              :to-equal (list (list 1 4 "function" "f") (list 5 5 "function" "g")))
      (expect (outline-of "/w/a.scm"
                          (lines "(define (f)"
                                 "  #| outer #| inner |# ) |#" "  (work)" ")" "(define (g))"))
              :to-equal (list (list 1 4 "function" "f") (list 5 5 "function" "g"))))

  (it "skips nested Rust block comments"
    (expect (outline-of "/w/a.rs" (lines "fn f() {"
                                         "  /* outer /* inner */ } */" "  work();" "}" "fn b() {}"))
            :to-equal (list (list 1 4 "function" "f") (list 5 5 "function" "b"))))

  (it "keeps JavaScript block comments non-nesting"
    (expect (outline-of "/w/a.js" (lines "function f() {"
                                         "  /* outer /* inner */ }" "function b() {}"))
            :to-equal (list (list 1 2 "function" "f") (list 3 3 "function" "b"))))

  (it "skips shell single-quoted strings"
    (expect (outline-of "/w/a.sh" (lines "function f() {"
                                         "  value='}'" "}" "function b() {}"))
            :to-equal (list (list 1 3 "function" "f") (list 4 4 "function" "b"))))

  (it "skips Nix indented strings"
    (expect (outline-of "/w/a.nix"
                        (lines "f = {" "  text = ''" "    } inside"
                               "    ''' } inside" "    ''${x} } inside"
                               "    ''\\ } inside" "  '';" "}" "next = {};"))
            :to-equal (list (list 1 8 "attribute" "f") (list 2 7 "attribute" "text")
                            (list 9 9 "attribute" "next")))
    (expect (outline-of "/w/a.nix" "f = {
  text = ''
    } inside")
            :to-equal (list (list 1 3 "attribute" "f") (list 2 3 "attribute" "text"))))

  (it "handles Rust Unicode escapes without an opening brace"
    (expect (outline-of "/w/a.rs" (lines "fn f() {"
                                         "  let value = '\\uX';" "  let incomplete = '\\u"
                                         "}" "fn later() {}"))
            :to-equal (list (list 1 4 "function" "f") (list 5 5 "function" "later")))
    (let ((octets (%bytes "f\\uX")))
      (expect (aitools.search.domain::%rust-char-escape-end octets 2)
              :to-be 2)))

  (it "handles Rust escapes and characters ending at EOF"
    (expect (outline-of "/w/a.rs" "fn f() {
  let value = '\\")
              :to-equal (list (list 1 2 "function" "f")))
      (expect (outline-of "/w/a.rs" "fn f() {
  let value = '")
              :to-equal (list (list 1 2 "function" "f"))))

  (it "tracks brackets across a Rust array return type"
    (expect (outline-of "/w/a.rs" (lines "fn f() -> [u8;"
                                         "  4]" "{" "}" "fn later() {}"))
            :to-equal (list (list 1 4 "function" "f") (list 5 5 "function" "later"))))
)
