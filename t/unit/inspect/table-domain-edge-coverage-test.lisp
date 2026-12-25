(in-package #:aitools.inspect.test)

(describe "JSON Lines table record boundaries"
  (it "skips blank lines and stops at the first malformed record"
    (multiple-value-bind (kind fields)
        (table-read
         '(("/work/r.jsonl" . "{\"n\":1}

not-json
{\"n\":2}
also-not-json"))
         "r.jsonl")
      (expect kind :to-be :error)
      (expect (error-code fields) :to-equal "input.syntax-error")
      (expect (json-object-get (first (getf fields :diagnostics)) "line")
              :to-be 3))))

(describe "empty CSV tables"
  (it "returns an empty typed table for an empty CSV document"
    (multiple-value-bind (kind fields)
        (table-read '(("/work/empty.csv" . "")) "empty.csv")
      (expect kind :to-be :ok)
      (expect (field fields "format") :to-equal "csv")
      (expect (field fields "rows") :to-be nil)
      (expect (field fields "total_rows") :to-be 0))))

(describe "table aggregation with no selected rows"
  (it "returns no groups when a mixed numeric column is filtered to nothing"
    (multiple-value-bind (kind fields)
        (table-agg '(("/work/m.csv" . "n
1
bad")) "m.csv"
                   :where '("n=missing") :sum "n" :avg "n")
      (expect kind :to-be :ok)
      (expect (field fields "groups") :to-be nil)
      (expect (field fields "total_groups") :to-be 0))))

(describe "container-valued table group keys"
  (it "keeps incomparable object keys as separate groups in encounter order"
    (let* ((fields
             (nth-value 1
               (table-agg
                '(("/work/g.jsonl" . "{\"group\":{\"a\":1},\"n\":1}
{\"group\":{\"a\":2},\"n\":2}"))
                "g.jsonl" :group-by '("group") :count t)))
           (groups (field fields "groups")))
      (expect (length groups) :to-be 2)
      (expect (mapcar (lambda (group)
                        (json-object-get
                         (json-object-get (json-object-get group "key") "group")
                         "a"))
                      groups)
              :to-equal '(1 2))
      (expect (mapcar (lambda (group) (json-object-get group "count")) groups)
              :to-equal '(1 1)))))

(describe "incomplete table number exponents"
  (it-each (("an exponent marker without digits" "1e")
            ("a signed empty exponent" "1e-"))
      "keeps ~A as text"
      (label text)
    (declare (ignore label))
    (let ((fields
            (nth-value 1
              (table-read
               (list (cons "/work/n.csv" (format nil "v~%1~%~A" text)))
               "n.csv"))))
      (expect (column-summary fields) :to-equal '(("v" "string")))
      (expect (second (field fields "rows")) :to-equal (list text)))))

(describe "direct table text helper boundaries"
  (it "parses raw CRLF records when called before line normalization"
    (aitools.kernel.domain:flow-call
        (aitools.inspect.domain::%csv-records/k
         (format nil "name,n~C~Citem,2~C~C"
                 #\Return #\Newline #\Return #\Newline)
         #\,)
      (:on-records (records)
        (expect records :to-equal '(("name" "n") ("item" "2"))))
      (:on-error (message line)
        (fail (format nil "CSV rejected raw CRLF at line ~D: ~A" line message)))))

  (it "splits an empty whitespace record into no fields"
    (expect (aitools.inspect.domain::%split-whitespace "" nil)
            :to-equal nil))

  (it "returns nil when the number helper's JSON parser rejects a token"
    (expect (aitools.inspect.domain::%number-value "x") :to-be nil)))

(describe "tsv quotes open a quoted cell only at its start"
  (it-each (("two mid-cell quotes on different rows" "h	i~%5\" pipe	2~%q	7\" tube~%" (("5\" pipe" "2") ("q" "7\" tube")))
            ("one mid-cell quote" "h	i~%5\" pipe	2~%" (("5\" pipe" 2)))
            ("text after a closing quote" "h	i~%\"x\" \"y\"	2~%" (("x \"y\"" 2))))
      "reads ~A"
      (name text rows)
    (declare (ignore name))
    (multiple-value-bind (kind fields)
        (table-read (list (cons "/work/q.tsv" (format nil text))) "q.tsv")
      (expect kind :to-be :ok)
      (expect (field fields "rows") :to-equal rows))))

(describe "csv quotes open a quoted cell only at its start"
  (it-each (("one mid-cell quote" "h,i~%1,5\" pipe~%" ((1 "5\" pipe")))
            ("two mid-cell quotes on different rows" "h,i~%5\" pipe,2~%q,7\" tube~%" (("5\" pipe" "2") ("q" "7\" tube")))
            ("text after a closing quote" "h,i~%\"x\" \"y\",2~%" (("x \"y\"" 2)))
            ("quoted cells at the start and after a delimiter" "\"h\",i~%\"a,b\",\"c\"\"d\"~%" (("a,b" "c\"d"))))
      "reads ~A"
      (name text rows)
    (declare (ignore name))
    (multiple-value-bind (kind fields)
        (table-read (list (cons "/work/q.csv" (format nil text))) "q.csv")
      (expect kind :to-be :ok)
      (expect (field fields "rows") :to-equal rows)))
  (it "refuses an unterminated quote after a lone carriage return"
    (expect (error-code (nth-value 1 (table-read (list (cons "/work/q.csv" (format nil "h~C\"x~%" #\Return))) "q.csv")))
            :to-equal "input.syntax-error")))

(describe "aitools.inspect.domain header row detection"
  (it "rejects a row holding a quoted empty cell"
    (expect (aitools.inspect.domain::%header-row-p (list "name" :quoted-empty)) :to-be nil)
    (expect (aitools.inspect.domain::%header-row-p (list "name" "size")) :to-be t))
  (it-each (("1e400") ("1e10000") ("a long decimal"))
      "keeps a first row holding ~A as data"
      (name)
    (let ((text (if (string= name "a long decimal")
                    (format nil "0.~A" (make-string 1100 :initial-element #\3))
                    name)))
      (multiple-value-bind (kind fields)
          (table-read (list (cons "/work/h.csv" (format nil "~A~%1~%2~%" text))) "h.csv")
        (expect kind :to-be :ok)
        (expect (field fields "rows") :to-equal (list (list text) '("1") '("2"))))
      (multiple-value-bind (kind fields)
          (table-agg (list (cons "/work/h.csv" (format nil "~A~%1~%2~%" text))) "h.csv" :sum "1")
        (expect kind :to-be :error)
        (expect (error-code fields) :to-equal "argument.invalid")))))

(describe "table --where over numbers outside the double range"
  (let* ((big (format nil "1~A" (make-string 400 :initial-element #\0)))
         (csv (format nil "n,s~%9.0,a~%10,b~%,c~%~A,d~%" big)))
    (flet ((files (text) (list (cons "/work/c.csv" text)))
           (total (fields) (field fields "total_rows"))
           (diagnosed (fields)
             (mapcar (lambda (entry)
                       (list (json-object-get entry "row") (json-object-get entry "value")))
                     (getf fields :diagnostics))))
      (it-each (("n>5") ("n>=5") ("n<10") ("n<=10") ("n=9") ("n!=9") ("1>5"))
          "refuses ~A and reports the offending row"
          (where)
        (multiple-value-bind (kind fields)
            (table-read (files csv) "c.csv" :where (list where))
          (expect kind :to-be :error)
          (expect (error-code fields) :to-equal "argument.invalid")
          (expect (getf fields :message) :to-contain "column n holds numbers outside the double range")
          (expect (diagnosed fields) :to-equal (list (list 4 big)))))
      (it "refuses a negative number and an exponent outside the range"
        (multiple-value-bind (kind fields)
            (table-read (files (format nil "n~%-9~%-~A~%1e400~%" big)) "c.csv" :where '("n<-5"))
          (expect kind :to-be :error)
          (expect (diagnosed fields)
                  :to-equal (list (list 2 (format nil "-~A" big)) (list 3 "1e400")))))
      (it-each (("1e10000") ("1e00001") ("-1e+99999"))
          "refuses to compare a column holding ~A, whose exponent is too long to read"
          (number)
        (multiple-value-bind (kind fields)
            (table-read (files (format nil "n~%9~%10~%~A~%" number)) "c.csv" :where '("n>5"))
          (expect kind :to-be :error)
          (expect (diagnosed fields) :to-equal (list (list 3 number)))))
      (it-each (("tsv" "n	s~%9	a~%~A	b~%" ()) ("sep" "n:s~%9:a~%~A:b~%" (:delimiter ":"))
                ("ws" "s n~%a 9~%b ~A~%c~%" ()))
          "refuses the comparison in ~A"
          (format text options)
        (multiple-value-bind (kind fields)
            (apply #'table-read (list (cons "/work/c.txt" (format nil text big))) "c.txt"
                   :format format :where '("n>5") options)
          (expect kind :to-be :error)
          (expect (diagnosed fields) :to-equal (list (list 2 big)))))
      (it "refuses the comparison in table agg instead of counting fewer rows"
        (multiple-value-bind (kind fields)
            (table-agg (files csv) "c.csv" :where '("n>5") :count t)
          (expect kind :to-be :error)
          (expect (error-code fields) :to-equal "argument.invalid")
          (expect (diagnosed fields) :to-equal (list (list 4 big)))))
      (it "reports at most 20 rows"
        (let ((text (format nil "n~%~v@{~A~%~:*~}" 25 big)))
          (expect (length (getf (nth-value 1 (table-read (files text) "c.csv" :where '("n>5")))
                                :diagnostics))
                  :to-be 20)))
      (it "matches text with ~ and selects an out-of-range number by its spelling"
        (flet ((rows-for (where)
                 (multiple-value-bind (kind fields)
                     (table-read (files csv) "c.csv" :where (list where))
                   (expect kind :to-be :ok)
                   (total fields))))
          (expect (rows-for "n~^1") :to-be 2)
          (expect (rows-for (format nil "n=~A" big)) :to-be 1)
          (expect (rows-for (format nil "n!=~A" big)) :to-be 3)
          (expect (rows-for "s>b") :to-be 2)))
      (it "keeps the numeric aggregate repair runnable"
        (multiple-value-bind (kind fields) (table-agg (files csv) "c.csv" :sum "n")
          (expect kind :to-be :error)
          (expect (getf (first (getf fields :repairs)) :command)
                  :to-contain (format nil "n!=~A" big)))
        (multiple-value-bind (kind fields)
            (table-agg (files csv) "c.csv" :sum "n" :where (list (format nil "n!=~A" big)))
          (expect kind :to-be :ok)
          (expect (json-object-get (first (field fields "groups")) "sum") :to-be-close-to 19d0)))
      (it-each ((:sum) (:avg) (:min) (:max))
          "refuses ~A over a decimal too long to read, then runs its repair"
          (aggregate)
        (let* ((long (format nil "0.~A" (make-string 1100 :initial-element #\3)))
               (text (format nil "n~%1~%~A~%2~%" long)))
          (multiple-value-bind (kind fields) (table-agg (files text) "c.csv" aggregate "n")
            (expect kind :to-be :error)
            (expect (error-code fields) :to-equal "argument.invalid")
            (expect (diagnosed fields) :to-equal (list (list 2 long))))
          (multiple-value-bind (kind fields)
              (table-agg (files text) "c.csv" aggregate "n" :where (list (format nil "n!=~A" long)))
            (expect kind :to-be :ok)
            (expect (json-object-get (first (field fields "groups")) (string-downcase aggregate))
                    :to-be-close-to (ecase aggregate (:sum 3d0) (:avg 1.5d0) (:min 1d0) (:max 2d0))))
          (multiple-value-bind (kind fields) (table-read (files text) "c.csv" :where '("n<2"))
            (expect kind :to-be :error)
            (expect (diagnosed fields) :to-equal (list (list 2 long))))))
      (it "compares as before without an out-of-range number, with other text, or in JSON strings"
        (flet ((count-of (path text where)
                 (multiple-value-bind (kind fields)
                     (table-read (list (cons (format nil "/work/~A" path) text)) path
                                 :where (list where))
                   (expect kind :to-be :ok)
                   (total fields))))
          (expect (count-of "a.csv" (format nil "n~%9~%10~%1~%") "n>5") :to-be 2)
          (expect (count-of "b.csv" (format nil "n~%9~%x~%~A~%" big) "n>5") :to-be 2)
          (expect (count-of "d.jsonl" (format nil "{\"n\":\"9\"}~%{\"n\":\"~A\"}~%" big) "n>5")
                  :to-be 1))))))
