(in-package #:aitools.search.test)

(describe "aitools.search.domain definition extents: language literals"
  (it-property "skips nested JavaScript template substitutions"
      ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "axyz")))
    (expect (outline-of "/w/a.ts"
                        (lines (format nil "function ~A() {" name)
                               "  const value = `${`}`}`;"
                               "  return value;" "}" "function b() {}"))
            :to-equal (list (list 1 4 "function" name) (list 5 5 "function" "b"))))

  (it-property "skips Go rune literals"
      ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "axyz")))
    (expect (outline-of "/w/a.go" (lines (format nil "func ~A() {" name)
                                         "  close := '}'" "}" "func b() {}"))
            :to-equal (list (list 1 3 "function" name) (list 4 4 "function" "b"))))

  (it-property "skips Go raw string literals"
      ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "axyz")))
    (expect (outline-of "/w/a.go" (lines (format nil "func ~A() {" name)
                                         "  close := `}`" "}" "func b() {}"))
            :to-equal (list (list 1 3 "function" name) (list 4 4 "function" "b"))))

  (it-property "keeps Rust lifetimes in function signatures outside string skipping"
      ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "borrowxyz")))
    (expect (outline-of "/w/a.rs"
                        (lines (format nil "fn ~A<'a>(x: &'a str) {" name)
                               "  use_value(x);" "}" "fn later() {}"))
            :to-equal (list (list 1 3 "function" name) (list 4 4 "function" "later"))))

  (it-property "handles complete and incomplete Rust character literals"
 ((name (cl-weave:gen-string :min-length 1 :max-length 24 :alphabet "close_charincomplete_escape_unicode")))
 (let ((expected (list (list 1 3 "function" name) (list 4 4 "function" "later"))))
   (expect (outline-of "/w/a.rs"
                       (lines (format nil "fn ~A() {" name) "  let close = '}';"
                              "  let unicode = '\\u{7d}';" "  let hex = '\\x7d';"
                              "  let newline = '\\n';" "  use_value(close);" "}" "fn later() {}"))
           :to-equal (list (list 1 7 "function" name) (list 8 8 "function" "later")))
   (expect (outline-of "/w/a.rs"
                       (lines (format nil "fn ~A() {" name) "  let value = '" "  }" "fn later() {}"))
           :to-equal expected)
   (expect (outline-of "/w/a.rs"
                       (lines (format nil "fn ~A() {" name)
                              (format nil "  let value = '~C" #\\) "  }" "fn later() {}"))
           :to-equal expected)
   (expect (outline-of "/w/a.rs"
                       (lines (format nil "fn ~A() {" name) "  let value = '\\u{" "  }'" "fn later() {}"))
           :to-equal expected)))

  (it-property "scans a terminal Rust byte prefix in the production parser"
      ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "terminalxyz")))
    (let* ((source (format nil "fn ~A() { b" name))
           (octets (%bytes source)))
      (expect (outline-of "/w/a.rs" source)
              :to-equal (list (list 1 1 "function" name)))
      (expect (aitools.search.domain::%brace-end octets 0 "//" (quote ("/*" "*/")) "rust")
              :to-be (1- (length octets)))))

  (it-property "skips nested Common Lisp and Scheme block comments"
 ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "fxyz")))
 (let ((expected (list (list 1 4 "function" name) (list 5 5 "function" "g"))))
   (expect (outline-of "/w/a.lisp"
                       (lines (format nil "(defun ~A ()" name)
                              "  #| outer #| inner |# ) |#" "  (work)" ")" "(defun g ())"))
           :to-equal expected)
   (expect (outline-of "/w/a.scm"
                       (lines (format nil "(define (~A)" name)
                              "  #| outer #| inner |# ) |#" "  (work)" ")" "(define (g))"))
           :to-equal expected)))

  (it-property "skips nested Rust block comments"
 ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "axyz")))
 (expect (outline-of "/w/a.rs" (lines (format nil "fn ~A() {" name)
                        "  /* outer /* inner */ } */" "  work();" "}" "fn b() {}"))
         :to-equal (list (list 1 4 "function" name) (list 5 5 "function" "b"))))

  (it-property "keeps JavaScript block comments non-nesting"
 ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "axyz")))
 (expect (outline-of "/w/a.js" (lines (format nil "function ~A() {" name)
                        "  /* outer /* inner */ }" "function b() {}"))
         :to-equal (list (list 1 2 "function" name) (list 3 3 "function" "b"))))

  (it-property "skips shell single-quoted strings"
 ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "axyz")))
 (expect (outline-of "/w/a.sh" (lines (format nil "function ~A() {" name)
                        "  value='}'" "}" "function b() {}"))
         :to-equal (list (list 1 3 "function" name) (list 4 4 "function" "b"))))

  (it-property "skips Nix indented strings"
 ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "attrs")))
 (expect (outline-of "/w/a.nix"
                     (lines (format nil "~A = {" name) "  text = ''" "    } inside"
                            "    ''' } inside" "    ''${x} } inside"
                            "    ''\\ } inside" "  '';" "}" "next = {};"))
         :to-equal (list (list 1 8 "attribute" name) (list 2 7 "attribute" "text")
                         (list 9 9 "attribute" "next")))
 (expect (outline-of "/w/a.nix" (format nil "~A = {~%  text = ''~%    } inside" name))
         :to-equal (list (list 1 3 "attribute" name) (list 2 3 "attribute" "text"))))

  (it-property "handles Rust Unicode escapes without an opening brace"
 ((name (cl-weave:gen-string :min-length 1 :max-length 24 :alphabet "malformed_unicode")))
 (expect (outline-of "/w/a.rs" (lines (format nil "fn ~A() {" name)
                                      "  let value = '\\uX';" "  let incomplete = '\\u"
                                      "}" "fn later() {}"))
         :to-equal (list (list 1 4 "function" name) (list 5 5 "function" "later")))
 (let* ((octets (%bytes (format nil "~A~CuX" name (code-char 92))))
        (position (1+ (length name))))
   (expect (aitools.search.domain::%rust-char-escape-end octets position)
           :to-be position)))

  (it-property "handles Rust escapes and characters ending at EOF"
 ((name (cl-weave:gen-string :min-length 1 :max-length 24 :alphabet "incomplete_eofchar")))
 (let ((expected (list (list 1 2 "function" name))))
   (expect (outline-of "/w/a.rs" (format nil "fn ~A() {~%  let value = '~C" name (code-char 92)))
           :to-equal expected)
   (expect (outline-of "/w/a.rs" (format nil "fn ~A() {~%  let value = '" name))
           :to-equal expected)))

  (it-property "tracks brackets across a Rust array return type"
 ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "arrayxyz")))
 (expect (outline-of "/w/a.rs" (lines (format nil "fn ~A() -> [u8;" name)
                                      "  4]" "{" "}" "fn later() {}"))
         :to-equal (list (list 1 4 "function" name) (list 5 5 "function" "later"))))
)
