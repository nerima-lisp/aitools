(in-package #:aitools.inspect.test)

(defun gap-b-inspect-context (&key view store files)
  (aitools.inspect.application::%make-inspect-context
   :boundaries (make-test-boundaries :files files)
   :root (aitools.workspace.domain:make-workspace-root :path "/work" :real "/work")
   :view view :store store))

(defun gap-b-file-target (relative)
  (aitools.inspect.application::%make-file-target
   :argument relative :absolute (format nil "/work/~A" relative)
   :real (format nil "/work/~A" relative) :relative relative :kind :file))

(describe "coverage gap b inspect archive hex redactions"
  (it "reports redactions for complete and truncated hex dumps"
    (let* ((secret (format nil "ghp_~A" (make-string 36 :initial-element #\a)))
           (zip (aitools.text.domain:write-zip
                 (list (archive-member "secret.txt" secret))))
           (boundaries (make-test-boundaries
                        :files (list (cons "/work/s.zip" zip)))))
      (multiple-value-bind (kind fields)
          (run-flow #'archive-read-flow boundaries "s.zip" "secret.txt" :as "hex")
        (expect kind :to-be :ok)
        (expect (field fields "redactions") :to-be-truthy))
      (multiple-value-bind (kind fields)
          (run-flow #'archive-read-flow boundaries "s.zip" "secret.txt"
                    :as "hex" :max-lines 1)
        (expect kind :to-be :partial)
        (expect (field fields "redactions") :to-be-truthy)))))

(describe "coverage gap b inspect strings redactions"
  (it "reports redactions for a strings-mode read"
    (let ((text (format nil "TOKEN=~A~%"
                        (format nil "ghp_~A" (make-string 36 :initial-element #\a)))))
      (multiple-value-bind (kind fields)
          (run-flow #'read-flow
                    (make-test-boundaries :files (list (cons "/work/s.txt" text)))
                    "s.txt" :as "strings" :min-length 4)
        (expect kind :to-be :ok)
        (expect (field fields "redactions") :to-be-truthy)))))

(describe "coverage gap b inspect limited view reads"
  (it "reads through the view and reports a byte-limit refusal"
    (let* ((context (gap-b-inspect-context :view :mock :store :mock-store))
           (target (gap-b-file-target "a.zip"))
           (data (string-bytes "zipdata")))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.store.application:view-read-file)
            (lambda (view path &key max-bytes)
              (declare (ignore view path max-bytes))
              data)))
        (expect (multiple-value-list
                 (aitools.inspect.application::read-target-octets-limited
                  context target 100))
                :to-equal (list data nil)))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.store.application:view-read-file)
            (lambda (&rest arguments)
              (declare (ignore arguments))
              (error (make-condition 'aitools.store.application:store-byte-limit-error
                                     :operation "read" :path "a.zip" :detail "too large")))))
        (expect (multiple-value-list
                 (aitools.inspect.application::read-target-octets-limited
                  context target 100))
                :to-equal '(nil :too-large))))))

(describe "coverage gap b inspect archive input refusal"
  (it "reports the archive reader input limit as refusal.too-large"
    (cl-weave:with-mocked-functions
        (((symbol-function
           'aitools.inspect.application::read-target-octets-limited)
          (lambda (context target limit)
            (declare (ignore context target limit))
            (values nil :too-large))))
      (multiple-value-bind (kind fields)
          (run-flow #'archive-list-flow
                                        (make-test-boundaries
                                         :files (list (cons "/work/a.zip" (string-bytes "x"))))
                                        "a.zip")
        (expect kind :to-be :error)
        (expect (error-code fields) :to-equal "refusal.too-large")
        (expect (getf fields :message) :to-equal "a.zip exceeds archive reader limit")
        (expect (getf (first (getf fields :repairs)) :command)
                :to-equal "aitools info a.zip")))))

(describe "coverage gap b inspect info stat fields"
  (it "falls back to the disk when the view equals workspace state without mtime"
    (let* ((context (gap-b-inspect-context :view :mock :store :mock-store
                                          :files '(("/work/a.txt" . "x"))))
           (target (gap-b-file-target "a.txt"))
           (host (aitools.inspect.application::context-host context)))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.store.application:view-path-state)
            (lambda (view path)
              (declare (ignore view path))
              (aitools.store.domain:file-state "disk" #o644)))
           ((symbol-function 'aitools.store.application:workspace-state)
            (lambda (store path)
              (declare (ignore store path))
              (aitools.store.domain:file-state "disk" #o644))))
        (let ((entry (aitools.workspace.application:host-stat host "/work/a.txt")))
          (expect (multiple-value-list
                   (aitools.inspect.application::%stat-fields context target))
                  :to-equal (list (aitools.workspace.application:workspace-entry-mode entry)
                                  (aitools.workspace.application:workspace-entry-mtime entry))))))))

(describe "coverage gap b inspect text content facts"
  (it "classifies CRLF, LF, and mixed line endings with default counts"
    (let ((facts (lambda (text)
                   (nth-value 5 (aitools.inspect.domain:text-content-facts
                                 (string-bytes text))))))
      (expect (funcall facts (format nil "a~C~Cb~C~C" #\Return #\Newline #\Return #\Newline))
              :to-equal :crlf)
      (expect (funcall facts (format nil "a~%b~%")) :to-equal :lf)
      (expect (funcall facts (format nil "a~C~Cb~%" #\Return #\Newline)) :to-equal :mixed))))

(describe "coverage gap b inspect python outline triple strings"
  (it "counts a dedented triple-string body as inside the python block"
    (let ((text (format nil "def f():~%    x = \"\"\"~%dedented~%\"\"\"~%    return 1~%def g():~%    pass~%")))
      (expect (symbol-range text "p.py" "f") :to-equal '(1 . 5)))))

(describe "coverage gap b inspect table edges"
  (it "round-trips a quoted empty CSV field as an empty string"
    (multiple-value-bind (kind fields)
        (table-read (list (cons "/work/q.csv" (format nil "a,b~%\"\",x~%"))) "q.csv")
      (expect kind :to-be :ok)
      (expect (column-summary fields) :to-equal '(("a" "string") ("b" "string")))
      (expect (first (first (field fields "rows"))) :to-equal "")))
  (it "skips blank CSV lines without recording an empty row"
    (multiple-value-bind (kind fields)
        (table-read (list (cons "/work/b.csv" (format nil "~%~%a,b~%1,2~%"))) "b.csv")
      (expect kind :to-be :ok)
      (expect (field fields "total_rows") :to-be 1)
      (expect (first (first (field fields "rows"))) :to-equal 1)))
  (it "classifies long numeric text by whether the JSON reader accepts it"
    (let ((long (concatenate 'string "1." (make-string 1030 :initial-element #\0)))
          (long-exponent
            (concatenate 'string (make-string 1020 :initial-element #\0) "1.0e2"))
          (long-non-real
            (concatenate 'string "1." (make-string 1022 :initial-element #\0) "e2")))
      (expect (aitools.inspect.domain::%cell-class long) :to-be :string)
      (expect (aitools.inspect.domain::%cell-class "1e999") :to-be :string)
      (expect (aitools.inspect.domain::%number-text-p long-exponent) :to-be t)
      (expect (aitools.inspect.domain::%cell-class long-exponent) :to-be :number)
      (expect (aitools.inspect.domain::%number-text-p long-non-real) :to-be t)
      (expect (aitools.inspect.domain::%cell-class long-non-real) :to-be :string)))
  (it "classifies a long number by the double range and the reader"
    (let* ((largest (format nil "~D" (truncate most-positive-double-float)))
           (zeros (make-string 1100 :initial-element #\0))
           (beyond (format nil "1~A.5" zeros)))
      (flet ((class-of-text (text) (aitools.inspect.domain::%cell-class text)))
        (expect (class-of-text beyond) :to-be :string)
        (expect (class-of-text largest) :to-be :integer)
        (expect (class-of-text (format nil "-~A" largest)) :to-be :integer)
        (expect (class-of-text (format nil "~D" (1+ (truncate most-positive-double-float))))
                :to-be :string)
        (expect (class-of-text (format nil "1~A" (subseq zeros 0 400))) :to-be :string)
        (expect (class-of-text (format nil "-~A" beyond)) :to-be :string)
        (expect (class-of-text (format nil "~A1.5" zeros)) :to-be :number)
        (expect (class-of-text (format nil "~A.~A" largest zeros)) :to-be :string)
        (expect (class-of-text (format nil "-~A.~A" largest zeros)) :to-be :string)
        (expect (class-of-text (format nil "~A.~A1" largest zeros)) :to-be :string)
        (expect (class-of-text (format nil "1~A.~A" (subseq zeros 0 308) zeros)) :to-be :string)
        (expect (class-of-text (format nil "2~A.~A" (subseq zeros 0 308) zeros)) :to-be :string))
      (multiple-value-bind (kind fields)
          (table-read (list (cons "/work/l.csv" (format nil "a,b~%~A,1~%2.5,2~%" beyond))) "l.csv")
        (expect kind :to-be :ok)
        (expect (column-summary fields) :to-equal '(("a" "string") ("b" "integer"))))))
  (it "rejects an unterminated quote in a TSV record"
    (multiple-value-bind (kind fields)
        (table-read (list (cons "/work/bad.tsv" (format nil "a~Cb~%\"oops~Cx~%" #\Tab #\Tab)))
                           "bad.tsv" :format "tsv")
      (expect kind :to-be :error)
      (expect (error-code fields) :to-equal "input.syntax-error"))))

(describe "coverage gap b inspect strings truncation"
  (it "names next commands when max-lines cuts a strings listing"
    (let ((octets (concatenate '(vector (unsigned-byte 8))
                              (string-bytes "first") #(0)
                              (string-bytes "second") #(0))))
      (multiple-value-bind (kind fields)
          (run-flow #'read-flow
                    (make-test-boundaries :files (list (cons "/work/s.bin" octets)))
                    "s.bin" :as "strings" :max-lines 1)
        (expect kind :to-be :partial)
        (expect (field fields "next_commands") :to-be-truthy)))))

(describe "coverage gap b inspect invalid text content facts"
  (it "counts invalid UTF-8 with counts enabled and disabled"
    (let ((octets (make-array 1 :element-type '(unsigned-byte 8) :initial-element 255)))
      (multiple-value-bind (lines words max-chars characters valid)
          (aitools.inspect.domain:text-content-facts octets)
        (expect (list lines words max-chars characters valid)
                :to-equal '(1 1 1 1 nil)))
      (multiple-value-bind (lines words max-chars characters valid)
          (aitools.inspect.domain:text-content-facts octets :counts nil)
        (expect (list lines words max-chars characters valid)
                :to-equal '(0 0 0 0 nil))))))

(describe "coverage gap b inspect tsv success and null cells"
  (it "reads a valid TSV table"
    (multiple-value-bind (kind fields)
        (table-read (list (cons "/work/ok.tsv" (format nil "a~Cb~%1~C2~%" #\Tab #\Tab)))
                    "ok.tsv" :format "tsv")
      (expect kind :to-be :ok)
      (expect (field fields "total_rows") :to-be 1)))
  (it "renders an unquoted empty CSV field as null"
    (multiple-value-bind (kind fields)
        (table-read (list (cons "/work/empty.csv" (format nil "a,b~%,x~%"))) "empty.csv")
      (expect kind :to-be :ok)
      (expect (field fields "total_rows") :to-be 1)
      (expect (json-null-value-p (first (first (field fields "rows")))) :to-be t))))

(describe "coverage gap b inspect header row with an empty cell"
  (it "does not treat a header-like row with an empty cell as a header"
    (multiple-value-bind (kind fields)
        (table-read (list (cons "/work/empty-header.csv" (format nil "a,~%1,2~%")))
                    "empty-header.csv")
      (expect kind :to-be :ok)
      (expect (column-summary fields) :to-equal '(("1" "string") ("2" "integer")))
      (expect (json-null-value-p (second (first (field fields "rows")))) :to-be t))))

(describe "coverage gap b inspect differing staged state without mtime"
  (it "uses the staged fields when the view differs from the workspace"
    (let* ((context (gap-b-inspect-context :view :mock :store :mock-store))
           (target (gap-b-file-target "a.txt")))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.store.application:view-path-state)
            (lambda (view path)
              (declare (ignore view path))
              (aitools.store.domain:file-state "staged" #o600)))
           ((symbol-function 'aitools.store.application:workspace-state)
            (lambda (store path)
              (declare (ignore store path))
              (aitools.store.domain:file-state "workspace" #o644))))
        (multiple-value-bind (mode mtime)
            (aitools.inspect.application::%stat-fields context target)
          (expect mode :to-be #o600)
          (expect mtime :to-be nil))))))
