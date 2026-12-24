;;;; Table-cell behavior and edge cases.
(in-package #:aitools.edit.test)

(describe "aitools.edit.domain table cells"
  (it "rewrites only the addressed cell, quoting when needed"
    (multiple-value-bind (text previous)
        (table-set-cell (format nil "name,note~%a,\"x, y\"~%b,z~%") #\, 2 "note" "has \"quotes\", commas")
      (expect text :to-equal (format nil "name,note~%a,\"x, y\"~%b,\"has \"\"quotes\"\", commas\"~%"))
      (expect previous :to-equal "z"))
    (expect (table-set-cell (format nil "k~Cv~%1~C2~%" #\Tab #\Tab) #\Tab 1 "v" "3")
            :to-equal (format nil "k~Cv~%1~C3~%" #\Tab #\Tab)))

  (it "refuses a missing row or column"
    (expect (refusal-code (lambda () (table-set-cell (format nil "a~%1~%") #\, 2 "a" "x"))) :to-equal "input.not-found")
    (expect (refusal-code (lambda () (table-set-cell (format nil "a~%1~%") #\, 1 "b" "x"))) :to-equal "input.not-found"))
  (it "refuses an empty table"
    (expect (refusal-code (lambda () (table-set-cell "" #\, 1 "a" "x")))
            :to-equal "input.not-found")))

(describe "aitools.edit.domain table cell edge cases"
  ;; The tables are FORMAT templates, with | standing for a carriage return.
  (it-each (("a quoted header name and escaped quotes" "\"na\"\"me\",v~%x,1~%" 1 "na\"me" "y" "\"na\"\"me\",v~%y,1~%" "x")
            ("a column given by 1-based index" "a,b~%1,2~%" 1 "2" "9" "a,b~%1,9~%" "2")
            ("CRLF records" "a,b|~%1,2|~%3,4|~%" 2 "a" "7" "a,b|~%1,2|~%7,4|~%" "3")
            ("a file without a final newline" "a~%1" 1 "a" "2" "a~%2" "1")
            ("a multi-column final row without a final newline" "a,b~%1,2" 1 "b" "x" "a,b~%1,x" "2")
            ("an empty field" "a,b~%,2~%" 1 "a" "z" "a,b~%z,2~%" ""))
      "sets a cell with ~A"
      (name text row column value expected previous)
    (declare (ignore name))
    (flet ((expand (template) (substitute #\Return #\| (format nil template))))
      (multiple-value-bind (result old) (table-set-cell (expand text) #\, row column value)
        (expect result :to-equal (expand expected))
        (expect old :to-equal previous))))

  (it "replaces malformed closed fields and refuses unterminated fields" (expect (table-set-cell (format nil "a,b~%\"q\"x,2~%") #\, 1 "a" "z") :to-equal (format nil "a,b~%z,2~%"))
    (expect (refusal-code (lambda () (table-set-cell (format nil "a~%\"open") #\, 1 "a" "z"))) :to-equal "input.syntax-error"))

  (it-each (("row 0" 0 "a") ("a column index past the header" 1 "3") ("a column index of 0" 1 "0")
            ("a short row" 2 "b"))
      "refuses ~A"
      (name row column)
    (declare (ignore name))
    (expect (refusal-code (lambda () (table-set-cell (format nil "a,b~%1,2~%3~%") #\, row column "x")))
            :to-equal "input.not-found"))

  (it "chooses the delimiter by extension, case-insensitively"
    (expect (table-delimiter-for-path "x.CSV") :to-be #\,)
    (expect (table-delimiter-for-path "dir.v/x.tsv") :to-be #\Tab)
    (expect (table-delimiter-for-path "x.txt") :to-be nil)
    (expect (table-delimiter-for-path "noext") :to-be nil)))

(describe "aitools.edit.domain cells with quotes that do not enclose the whole field"
  (it-each (("trailing text" "\"x\" y" "x y")
            ("a second quoted run" "\"a\" \"b\"" "a \"b\"")
            ("doubled quotes before trailing text" "\"a\"\"b\"c" "a\"bc")
            ("a quote in the middle" "5\" pipe" "5\" pipe"))
      "reports the previous value of ~A the way table read shows it"
      (name cell expected)
    (declare (ignore name))
    (dolist (delimiter '(#\, #\Tab))
      (expect (nth-value 1 (table-set-cell (format nil "h~%~A~%" cell) delimiter 1 "h" "z"))
              :to-equal expected))))

(describe "aitools.edit.domain empty cells"
  (it-each (("the only field of a CSV record" #\, "h~%x~%y~%" "h~%\"\"~%y~%")
            ("the only field of a TSV record" #\Tab "h~%x~%y~%" "h~%\"\"~%y~%")
            ("the only field of a short record" #\, "h,i~%x~%y,z~%" "h,i~%\"\"~%y,z~%")
            ("one of several fields" #\, "h,i~%x,1~%" "h,i~%,1~%"))
      "keeps the record when emptying ~A"
      (name delimiter text expected)
    (declare (ignore name))
    (expect (table-set-cell (format nil text) delimiter 1 "h" "")
            :to-equal (format nil expected))))
