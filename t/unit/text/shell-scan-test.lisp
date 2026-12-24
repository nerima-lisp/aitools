(in-package #:aitools.text.test)

(defun shell-octets (text)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code text))

(describe "aitools.text.domain shell function headers"
  (it-each (("f()" t) ("f ( )" t) ("()" nil) ("=()" nil) ("$()" nil) (")" nil) ("a)" nil))
      "reads the last parenthesis of ~S as a function header: ~S"
      (text expected)
    (expect (and (aitools.text.domain::%shell-function-parens-p
                  (shell-octets text) (1- (length text)))
                 t)
            :to-be expected)))

(describe "aitools.text.domain shell command positions"
  (it-each (("x" t) ("  x" t) ("a x" nil) ("then x" t) ("a then x" nil)
            ("(x" t) ("a (x" t) ("a=(x" nil) ("((x" nil) ("\\(x" nil)
            ("`x" t) ("` x" nil) ("\\`x" nil)
            ("f()x" t) ("a=()x" nil) ("()x" nil)
            (";x" t) ("\\;x" nil))
      "reads the last word of ~S as a command: ~S"
      (text expected)
    (expect (and (aitools.text.domain::%shell-command-position-p
                  (shell-octets text) (1- (length text)) nil '("then"))
                 t)
            :to-be expected)))

(describe "aitools.text.domain shell case words"
  (it-each (("case x" 0 t) ("then case x" 5 t) ("echo case x" 5 nil)
            ("case" 0 nil) ("cased" 0 nil) ("cast x" 0 nil))
      "reads ~S at ~D as the reserved word: ~S"
      (text position expected)
    (expect (and (aitools.text.domain::%shell-case-p (shell-octets text) position nil) t)
            :to-be expected)))
