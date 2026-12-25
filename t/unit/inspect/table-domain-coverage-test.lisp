(in-package #:aitools.inspect.test)

(describe "table numeric text edge behavior"
  (it "normalizes signed integers and decimals adjacent to exponents"
    (let* ((fields
             (nth-value 1
               (table-read
                '(("/work/n.csv" . "v
+000
-0
.5e+1
5.e-1"))
                "n.csv")))
           (rows (field fields "rows")))
      (expect (column-summary fields) :to-equal '(("v" "number")))
      (expect (mapcar (lambda (row) (float (first row) 1d0)) rows)
              :to-equal '(0d0 0d0 5d0 0.5d0))))

  (it "keeps an exponent without digits as text"
    (let ((fields (nth-value 1 (table-read '(("/work/n.csv" . "v
1
1e+")) "n.csv"))))
      (expect (column-summary fields) :to-equal '(("v" "string")))
      (expect (field fields "rows") :to-equal '(("1") ("1e+"))))))

(describe "CSV final record and empty-cell behavior"
  (it "keeps a final record without a newline and types empty cells by column"
    (let* ((fields
             (nth-value 1
               (table-read
                '(("/work/end.csv" . "label,n
alpha,1
,2
omega,"))
                "end.csv")))
           (rows (field fields "rows")))
      (expect (first rows) :to-equal '("alpha" 1))
      (expect (first (second rows)) :to-equal "")
      (expect (second (second rows)) :to-be 2)
      (expect (first (third rows)) :to-equal "omega")
      (expect (json-null-value-p (second (third rows))) :to-be t)
      (expect (field fields "total_rows") :to-be 3)))
  (flet ((roundtrip (value delimiter seed &optional broken)
           (let* ((tail (format nil "z~D" seed))
                  (text (with-output-to-string (out)
                          (unless (zerop (length value))
                            (write-char #\" out)
                            (loop for char across value
                                  do (when (and (char= char #\") (not broken))
                                       (write-char char out))
                                     (write-char char out))
                            (write-char #\" out))
                          (write-char delimiter out)
                          (write-string tail out)
                          (write-char #\Return out)
                          (terpri out)))
                  (actual (aitools.inspect.domain::%csv-records/k
                           text delimiter :on-records #'identity
                           :on-error (lambda (message line)
                                       (declare (ignore message line)) nil))))
             (equal actual (list (list value tail))))))
    (aitools.test.support:with-reached-classes ((reach :empty :boundary :multibyte :crlf :error :truncated))
      (cl-weave:it-property
          "inspect csv tsv quoted cell roundtrip"
          ((seed (cl-weave:gen-integer :min 0 :max 100))
           (value (cl-weave:gen-member
                   (list "" "x" "a,b" (format nil "a~Cb" #\Tab) "a\"b" "あ" (format nil "a~%b")
                         (format nil "a~C~%b" #\Return))))
           (width (cl-weave:gen-member (list 1 2 8192 8193))))
        (reach (aitools.test.support:text-classes value))
        (expect (every (lambda (delimiter) (roundtrip value delimiter seed))
                       (list #\, #\Tab))
                :to-be-truthy)
        (let ((row (format nil "\"~A\"~{~*,z~}" (if (find #\" value) "q" value)
                           (make-list (1- width)))))
          (multiple-value-bind (kind fields)
              (table-read (list (cons "/work/w.csv" row)) "w.csv" :no-header t)
            (if (> width 8192)
                (progn (expect (list kind (error-code fields)) :to-equal '(:error "input.syntax-error"))
                       (reach '(:error)))
                (expect (list kind (length (first (field fields "rows")))) :to-equal (list :ok width)))
            (when (member width '(8192 8193)) (reach '(:boundary))))
          (when (> (length value) 0)
            (expect (table-read (list (cons "/work/t.csv" (format nil "\"~A" (remove #\" value))))
                                "t.csv" :no-header t)
                    :to-be :error)
            (reach '(:truncated))))))
    (it "inspect csv tsv quoted cell roundtrip broken quote escaping is detected"
      (let ((broken (roundtrip "a\"b" #\, 0 t)))
        (expect broken :to-be-falsy)))))

(describe "table where column comparisons"
  (it "accepts a 1-based column number and reports an invalid match pattern"
    (let ((rows
            (field
             (nth-value 1
               (table-read '(("/work/n.csv" . "name,n
alpha,8
beta,10"))
                          "n.csv" :where '("2>=9")))
             "rows")))
      (expect rows :to-equal '(("beta" 10))))
    (multiple-value-bind (kind fields)
        (table-read '(("/work/n.csv" . "name,n
alpha,8")) "n.csv" :where '("n~["))
      (expect kind :to-be :error)
      (expect (error-code fields) :to-equal "argument.invalid")
      (expect (getf fields :message) :to-contain "invalid regular expression"))))

(describe "table row-width validation across text formats"
  (it "rejects more than 8192 fields for TSV, separator, and whitespace rows"
    (flet ((wide-row (delimiter)
             (with-output-to-string (stream)
               (dotimes (index 8193)
                 (when (plusp index) (write-string delimiter stream))
                 (write-char #\x stream)))))
      (dolist (case
               (list (list "tsv" (wide-row (string #\Tab)))
                     (list "sep" (wide-row ":") :delimiter ":")
                     (list "ws" (wide-row " "))))
        (let ((format (first case))
              (content (second case)))
          (multiple-value-bind (kind fields)
              (apply #'table-read
                     (list (cons "/work/wide.dat" content))
                     "wide.dat"
                     (append (list :format format :no-header t) (cddr case)))
            (expect kind :to-be :error)
            (expect (error-code fields) :to-equal "input.syntax-error")
            (expect (getf fields :message)
                    :to-contain "a row has 8193 columns")))))))

(describe "table aggregate numeric strings and null groups"
  (it "aggregates decimal strings left after filtering a mixed column"
    (multiple-value-bind (kind fields)
        (table-agg '(("/work/m.csv" . "n
1.5
bad
.5e+1
5.e-1")) "m.csv"
                   :where '("n!=bad") :sum "n" :avg "n" :min "n" :max "n" :count t)
      (expect kind :to-be :ok)
      (let ((group (first (field fields "groups"))))
        (expect (json-object-get group "count") :to-be 3)
        (expect (json-object-get group "sum") :to-be-close-to 7d0)
        (expect (json-object-get group "avg") :to-be-close-to (/ 7d0 3))
        (expect (json-object-get group "min") :to-be-close-to 0.5d0)
        (expect (json-object-get group "max") :to-be-close-to 5d0))))

  (it "keeps groups whose numeric cells and distinct values are all null"
    (let* ((fields
             (nth-value 1
               (table-agg
                '(("/work/g.jsonl" . "{\"g\":\"empty\",\"n\":null,\"tag\":null}
{\"g\":\"full\",\"n\":4,\"tag\":\"x\"}
{\"g\":\"empty\",\"tag\":null}"))
                "g.jsonl" :group-by '("g") :sum "n" :avg "n" :min "n" :max "n"
                :distinct "tag" :count t)))
           (empty (first (field fields "groups"))))
      (expect (json-object-get (json-object-get empty "key") "g") :to-equal "empty")
      (expect (json-object-get empty "count") :to-be 2)
      (expect (json-object-get empty "sum") :to-be 0)
      (expect (json-null-value-p (json-object-get empty "avg")) :to-be t)
      (expect (json-null-value-p (json-object-get empty "min")) :to-be t)
      (expect (json-null-value-p (json-object-get empty "max")) :to-be t)
      (expect (json-object-get empty "distinct") :to-be 0)))

  (it "excludes blank, missing, and numeric cells from mixed-column diagnostics"
    (multiple-value-bind (kind fields)
        (table-agg
         '(("/work/m.jsonl" . "{\"n\":10}
{\"n\":\"\"}
{}
{\"n\":\"2.5\"}
{\"n\":\"bad\"}
{\"n\":3}"))
         "m.jsonl" :sum "n")
      (expect kind :to-be :error)
      (expect (mapcar (lambda (item) (json-object-get item "row"))
                      (getf fields :diagnostics))
              :to-equal '(5))
      (expect (json-object-get (first (getf fields :diagnostics)) "value")
              :to-equal "bad")))

  (it "limits non-numeric diagnostics to the first twenty rows"
    (let ((content
            (with-output-to-string (stream)
              (write-line "n" stream)
              (loop repeat 21 do (write-line "bad" stream)))))
      (multiple-value-bind (kind fields)
          (table-agg (list (cons "/work/m.csv" content)) "m.csv" :sum "n")
        (let ((rows (mapcar (lambda (item) (json-object-get item "row"))
                            (getf fields :diagnostics))))
          (expect kind :to-be :error)
          (expect (length rows) :to-be 20)
          (expect rows :to-equal (loop for row from 1 to 20 collect row)))))))

(describe "inspect csv input classes"
  (it "reads or refuses every input class"
    (flet ((records (text)
             (aitools.inspect.domain::%csv-records/k
              text #\, :on-records #'identity
              :on-error (lambda (message line) (declare (ignore message)) (list :error line)))))
      (aitools.test.support:call-with-reached-classes
       '(:empty :boundary :multibyte :crlf :error :truncated)
       (lambda (reach)
         (dolist (cell (list "" "日本" (format nil "a~C~%b" #\Return)))
           (expect (records (format nil "\"~A\",z~%" cell))
                   :to-equal (list (list (if (string= cell "") :quoted-empty cell) "z")))
           (funcall reach (aitools.test.support:text-classes cell)))
         (let ((row (format nil "x~{~*,z~}" (make-list 8191))))
           (expect (length (first (records row))) :to-be 8192)
           (funcall reach (list :boundary)))
         (expect (records "\"a,z") :to-equal '(:error 1))
         (funcall reach (list :error :truncated)))))))
