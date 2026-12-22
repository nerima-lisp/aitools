(in-package #:aitools.search.test)

(describe "aitools.search.domain matcher: folded literal choice"
  (describe "longest fold-safe literal"
    (cl-weave:it-property "chooses the longest ASCII run around a Kelvin-folding character"
        ((left (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefgh1234"))
         (right (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefgh1234")))
      (let* ((pattern (concatenate 'string left "K" right))
             (expected (if (>= (length left) (length right)) left right))
             (program (svref (matcher-programs (matcher (list pattern) :ignore-case t)) 0)))
        (expect (map 'string #'code-char (aitools.search.domain::program-literal program))
                :to-equal expected)
        (expect (aitools.search.domain::program-fold program) :to-be t)))
    (cl-weave:it-property "chooses the longest ASCII run around a non-ASCII character"
        ((left (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefgh1234"))
         (right (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefgh1234")))
      (let* ((pattern (concatenate 'string left "é" right))
             (expected (if (>= (length left) (length right)) left right))
             (program (svref (matcher-programs (matcher (list pattern) :ignore-case t)) 0)))
        (expect (map 'string #'code-char (aitools.search.domain::program-literal program))
                :to-equal expected)
        (expect (aitools.search.domain::program-fold program) :to-be t)))
    (it "chooses the longest run and prefers the left on ties"
      (dolist (case '(("abKcd" "ab") ("abcKd" "abc") ("aKbcd" "bcd")
                      ("abécd" "ab") ("abcéd" "abc") ("aébcd" "bcd")))
        (destructuring-bind (pattern expected) case
          (let ((program (svref (matcher-programs (matcher (list pattern) :ignore-case t)) 0)))
            (expect (map 'string #'code-char (aitools.search.domain::program-literal program))
                    :to-equal expected)
            (expect (aitools.search.domain::program-fold program) :to-be t)))))))
