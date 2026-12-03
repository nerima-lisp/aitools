;;;;
;;;; search/k over standard input and patterns, its next commands, and its
;;;; read, skip and scan options.
(in-package #:aitools.search.test)

(defun error-code (fields) (getf fields :code))

(defun error-message (fields) (getf fields :message))

(describe "aitools.search.application search/k standard input and patterns"
  (it "rejects a request with no pattern"
    (multiple-value-bind (kind fields) (search-in (list (list "/w/a.txt" "x")))
      (expect kind :to-be :error)
      (expect (error-code fields) :to-equal "argument.invalid")
      (expect (error-message fields) :to-contain "needs a pattern")))

  (describe "standard input pattern endings"
    (flet ((matches (content stdin)
             (field (nth-value 1 (run-flow (function search/k)
                                           (make-fake-search-boundaries :files (list (list "/w/a.txt" content)) :stdin stdin)
                                           :stdin t :fixed t :output :matches))
                    "matches")))
      (it-property "drops one trailing CR LF"
          ((base (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "ab")))
        (let* ((content (format nil "~A~%~A ~%" base base))
               (result (matches content (format nil "~A~C~%" base (code-char 13)))))
          (expect (mapcar (lambda (match) (jfield match "text")) result) :to-equal (list base base))))
      (it-property "preserves a space before the trailing CR LF"
          ((base (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "ab")))
        (let* ((content (format nil "~A~%~A ~%" base base))
               (result (matches content (format nil "~A ~C~%" base (code-char 13)))))
          (expect (mapcar (lambda (match) (jfield match "text")) result)
                  :to-equal (list (concatenate (quote string) base " ")))))
      (it-property "does not remove a lone trailing CR"
          ((base (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "ab")))
        (let ((content (format nil "~A~%~A ~%" base base)))
          (expect (mapcar (lambda (match) (jfield match "text")) (matches content base))
                  :to-equal (list base base))
          (expect (matches content (format nil "~A~C" base (code-char 13))) :to-equal nil)))
      (it-property "turns a lone newline into an empty pattern selecting every line"
          ((first (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "xy"))
           (second (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "xy")))
        (let* ((content (format nil "~A~%~A~%" first second))
               (boundaries (make-fake-search-boundaries :files (list (list "/w/a.txt" content))
                                                        :stdin (format nil "~%"))))
          (expect (field (nth-value 1 (run-flow (function search/k) boundaries :stdin t :output :count))
                         "total_matches") :to-be 2)
          (expect (jfield (first (field (nth-value 1 (run-flow (function search/k) boundaries :stdin t)) "blocks")) "lines")
                  :to-equal (list first second))))))

  (describe "standard input failures"
    (flet ((verify (boundaries code message)
             (multiple-value-bind (kind fields) (run-flow (function search/k) boundaries :stdin t)
               (expect kind :to-be :error)
               (expect (error-code fields) :to-equal code)
               (expect (error-message fields) :to-contain message))))
      (it-property "reports the position of an invalid UTF-8 byte"
          ((prefix (cl-weave:gen-string :min-length 0 :max-length 40 :alphabet "abc")))
        (let ((octets (concatenate (quote (vector (unsigned-byte 8)))
                                   (sb-ext:string-to-octets prefix :external-format :utf-8)
                                   (coerce #(255) (quote (vector (unsigned-byte 8)))))))
          (verify (make-fake-search-boundaries :stdin octets) "argument.invalid"
                  (format nil "not UTF-8 (byte ~D)" (length prefix)))))
      (it "rejects input one byte above the 1 MiB limit"
        (verify (make-fake-search-boundaries :stdin (make-array (1+ (* 1024 1024))
                                                                :element-type (quote (unsigned-byte 8)) :initial-element 97))
                "argument.invalid" "exceeds 1 MiB"))
      (it-property "propagates a stdin reader failure"
          ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
        (let ((message (concatenate (quote string) "stdin closed" suffix)))
          (verify (make-fake-search-boundaries :stdin-reader (lambda (limit) (declare (ignore limit)) (list :failure message)))
                  "environment.io" message)))
      (it "reports a missing stdin reader"
        (verify (make-fake-search-boundaries :stdin-reader nil) "internal.unexpected" "missing a required capability"))))

  (it-property "ends a search whose pattern can match empty on a file without a final newline"
      ((text (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "ab")))
    (destructuring-bind (kind fields)
        (%within-seconds 5 (lambda ()
                             (multiple-value-list
                              (search-in (list (list "/w/a.txt" text))
                                         :patterns (quote (""))
                                         :output :count))))
      (expect kind :to-be :ok)
      (expect (field fields "total_matches") :to-be 1))
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" text)) :patterns (quote ("")) :context 0)
      (expect kind :to-be :ok)
      (expect (jfield (first (field fields "blocks")) "lines") :to-equal (list text)))))

(describe "aitools.search.application search/k standard input result propagation"
  (it-property "forwards a partial result when the pattern comes from standard input"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((pattern (concatenate (quote string) "hit" suffix))
           (content (format nil "~A~%~A~%" pattern pattern)))
      (multiple-value-bind (kind fields)
          (run-flow (function search/k)
                    (make-fake-search-boundaries :files (list (list "/w/a.txt" content)) :stdin pattern)
                    :stdin t :context 0 :limit 1)
        (expect kind :to-be :partial)
        (expect (field fields "total_matches") :to-be 2)
        (expect (jfield (first (field fields "blocks")) "lines") :to-equal (list pattern)))))

  (it-property "forwards a regex error after reading the pattern from standard input"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let ((pattern (format nil "a~A(" suffix)))
      (multiple-value-bind (kind fields)
          (run-flow (function search/k) (make-fake-search-boundaries :stdin pattern) :stdin t)
        (expect kind :to-be :error)
        (expect (error-code fields) :to-equal "input.syntax-error")
        (expect (error-message fields) :to-contain pattern)
        (expect (getf (first (getf fields :repairs)) :command) :to-contain "--fixed")))))

(describe "aitools.search.application search/k next commands"
  (it-property "reproduces every flag of a cut-short run with the full --limit"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((pattern (format nil "it~Cs~A" (code-char 39) suffix))
           (content (format nil "(hit ~A)~%(HIT ~A)~%" pattern pattern))
           (quoted (format nil "~Cit~C~C~C~Cs~A~C" (code-char 39) (code-char 39) (code-char 92)
                           (code-char 39) (code-char 39) suffix (code-char 39))))
      (multiple-value-bind (kind fields)
          (search-in (list (list "/w/a.lisp" content))
                     :patterns (list pattern) :ignore-case t :word t :glob (list "*.lisp") :lang "common-lisp" :no-ignore t
                     :skip-larger-than "1MiB" :newer "1000h" :limit 1 :context 0 :paths (list "a.lisp"))
        (expect kind :to-be :partial)
        (expect (field fields "total_matches") :to-be 2)
        (expect (field fields "next_commands")
                :to-equal (list (format nil "aitools search --pattern ~A --ignore-case --word --before 0 --after 0 --limit 2 --glob ~C*.lisp~C --lang common-lisp --no-ignore --skip-larger-than 1MiB --newer 1000h a.lisp"
                                        quoted (code-char 39) (code-char 39)))))))

  (it "reproduces each combination of --line-regexp, --invert, and --multiline"
    (dolist (line-regexp (list nil t))
      (dolist (invert (list nil t))
        (dolist (multiline (list nil t))
          (let ((total (if invert 2 1)))
            (loop for limit from 0 to total do
              (multiple-value-bind (kind fields)
                  (search-in (list (list "/w/a.txt" (format nil "x~%y~%z~%")))
                             :patterns (list "x") :line-regexp line-regexp :invert invert :multiline multiline :limit limit :context 1)
                (expect kind :to-be (if (< limit total) :partial :ok))
                (when (< limit total)
                  (expect (field fields "next_commands")
                          :to-equal (list (format nil "aitools search --pattern x~A~A~A --before 1 --after 1 --limit ~D"
                                                  (if line-regexp " --line-regexp" "") (if invert " --invert" "")
                                                  (if multiline " --multiline" "") total)))))))))))

  (it-property "quotes an empty pattern in the next command"
      ((first (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "xy"))
       (second (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "xy")))
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" (format nil "~A~%~A~%" first second))) :patterns (list "") :limit 1)
      (expect kind :to-be :partial)
      (expect (jfield (first (field fields "blocks")) "lines") :to-equal (list first second))
      (expect (field fields "next_commands") :to-equal (list "aitools search --pattern '' --before 2 --after 2 --limit 2"))))

  (it-property "bounds files mode by entries and asks for the entry total"
      ((suffix (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "abc")))
    (let* ((names (mapcar (lambda (base) (format nil "~A~A.txt" base suffix)) (list "a" "b" "c")))
           (files (loop for name in names for content in (list (format nil "hit~%hit~%") "hit" "hit")
                        collect (list (concatenate (quote string) "/w/" name) content))))
      (multiple-value-bind (kind fields)
          (search-in files :patterns (list "hit") :output :files :limit 1)
        (expect kind :to-be :partial)
        (expect (field fields "paths") :to-equal (list (first names)))
        (expect (field fields "total") :to-be 3)
        (expect (field fields "total_matches") :to-be 4)
        (expect (field fields "next_commands") :to-equal (list "aitools search --pattern hit --output files --limit 3"))))))

