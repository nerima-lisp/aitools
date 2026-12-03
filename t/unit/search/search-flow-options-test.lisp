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
             (field (nth-value 1 (run-flow #'search/k
                                           (make-fake-search-boundaries :files (list (list "/w/a.txt" content))
                                                                        :stdin stdin)
                                           :stdin t :fixed t :output :matches))
                    "matches")))
      (it "drops one trailing CR LF"
        (let* ((content (format nil "ab~%ab~C~%" #\Space))
               (result (matches content (format nil "ab~C~%" (code-char 13)))))
          (expect (mapcar (lambda (match) (jfield match "text")) result) :to-equal (list "ab" "ab"))))
      (it "preserves a space before the trailing CR LF"
        (let* ((content (format nil "ab~%ab~C~%" #\Space))
               (result (matches content (format nil "ab~C~C~%" #\Space (code-char 13)))))
          (expect (mapcar (lambda (match) (jfield match "text")) result) :to-equal (list (format nil "ab~C" #\Space)))))
      (it "does not remove a lone trailing CR"
        (let ((content (format nil "ab~%ab~C~%" #\Space)))
          (expect (mapcar (lambda (match) (jfield match "text")) (matches content "ab"))
                  :to-equal (list "ab" "ab"))
          (expect (matches content (format nil "ab~C" (code-char 13))) :to-equal nil)))
      (it "turns a lone newline into an empty pattern selecting every line"
        (let* ((content (format nil "x~%y~%"))
               (boundaries (make-fake-search-boundaries :files (list (list "/w/a.txt" content))
                                                        :stdin (format nil "~%"))))
          (expect (field (nth-value 1 (run-flow #'search/k boundaries :stdin t :output :count))
                         "total_matches") :to-be 2)
          (expect (jfield (first (field (nth-value 1 (run-flow #'search/k boundaries :stdin t)) "blocks"))
                          "lines")
                  :to-equal (list "x" "y"))))))

  (describe "standard input failures"
    (flet ((verify (boundaries code message)
             (multiple-value-bind (kind fields) (run-flow #'search/k boundaries :stdin t)
               (expect kind :to-be :error)
               (expect (error-code fields) :to-equal code)
               (expect (error-message fields) :to-contain message))))
      (it-property "reports the position of an invalid UTF-8 byte"
          ((prefix (cl-weave:gen-string :min-length 0 :max-length 40 :alphabet "abc")))
        (let ((octets (concatenate '(vector (unsigned-byte 8))
                                   (sb-ext:string-to-octets prefix :external-format :utf-8)
                                   (coerce #(255) '(vector (unsigned-byte 8))))))
          (verify (make-fake-search-boundaries :stdin octets) "argument.invalid"
                  (format nil "not UTF-8 (byte ~D)" (length prefix)))))
      (it "rejects input one byte above the 1 MiB limit"
        (verify (make-fake-search-boundaries :stdin (make-array (1+ (* 1024 1024))
                                                                :element-type '(unsigned-byte 8) :initial-element 97))
                "argument.invalid" "exceeds 1 MiB"))
      (it "propagates a stdin reader failure"
        (verify (make-fake-search-boundaries :stdin-reader (lambda (limit) (declare (ignore limit)) (list :failure "stdin closed")))
                  "environment.io" "stdin closed"))
      (it "reports a missing stdin reader"
        (verify (make-fake-search-boundaries :stdin-reader nil) "internal.unexpected" "missing a required capability"))))

  (it "ends a search whose pattern can match empty on a file without a final newline"
    (destructuring-bind (kind fields)
        (%within-seconds 5 (lambda ()
                             (multiple-value-list
                              (search-in (list (list "/w/a.txt" "ab"))
                                         :patterns '("")
                                         :output :count))))
      (expect kind :to-be :ok)
      (expect (field fields "total_matches") :to-be 1))
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" "ab")) :patterns '("") :context 0)
      (expect kind :to-be :ok)
      (expect (jfield (first (field fields "blocks")) "lines") :to-equal (list "ab")))))

(describe "aitools.search.application search/k standard input result propagation"
  (it "forwards a partial result when the pattern comes from standard input"
    (multiple-value-bind (kind fields)
        (run-flow #'search/k
                  (make-fake-search-boundaries :files (list (list "/w/a.txt" (format nil "hit~%hit~%"))) :stdin "hit")
                  :stdin t :context 0 :limit 1)
      (expect kind :to-be :partial)
      (expect (field fields "total_matches") :to-be 2)
      (expect (jfield (first (field fields "blocks")) "lines") :to-equal (list "hit"))))

  (it "forwards a regex error after reading the pattern from standard input"
    (multiple-value-bind (kind fields)
          (run-flow #'search/k (make-fake-search-boundaries :stdin "a(") :stdin t)
        (expect kind :to-be :error)
        (expect (error-code fields) :to-equal "input.syntax-error")
        (expect (error-message fields) :to-contain "a(")
        (expect (getf (first (getf fields :repairs)) :command) :to-contain "--fixed"))))

(describe "aitools.search.application search/k next commands"
  (it "reproduces every flag of a cut-short run with the full --limit"
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.lisp" (format nil "(hit it's)~%(HIT it's)~%")))
                   :patterns (list "it's") :ignore-case t :word t :glob (list "*.lisp") :lang "common-lisp" :no-ignore t
                   :skip-larger-than "1MiB" :newer "1000h" :limit 1 :context 0 :paths (list "a.lisp"))
      (expect kind :to-be :partial)
      (expect (field fields "total_matches") :to-be 2)
      (expect (field fields "next_commands")
              :to-equal (list (concatenate 'string "aitools search --pattern 'it'\\''s' --ignore-case --word --before 0 --after 0 --limit 2 --glob "
                                      "'*.lisp' --lang common-lisp --no-ignore --skip-larger-than 1MiB --newer 1000h a.lisp")))))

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

  (it "quotes an empty pattern in the next command"
    (multiple-value-bind (kind fields)
        (search-in (list (list "/w/a.txt" (format nil "x~%y~%"))) :patterns (list "") :limit 1)
      (expect kind :to-be :partial)
      (expect (jfield (first (field fields "blocks")) "lines") :to-equal (list "x" "y"))
      (expect (field fields "next_commands") :to-equal (list "aitools search --pattern '' --before 2 --after 2 --limit 2"))))

  (it "bounds files mode by entries and asks for the entry total"
    (let* ((names '("a.txt" "b.txt" "c.txt"))
           (files (loop for name in names for content in (list (format nil "hit~%hit~%") "hit" "hit")
                        collect (list (concatenate 'string "/w/" name) content))))
      (multiple-value-bind (kind fields)
          (search-in files :patterns (list "hit") :output :files :limit 1)
        (expect kind :to-be :partial)
        (expect (field fields "paths") :to-equal (list (first names)))
        (expect (field fields "total") :to-be 3)
        (expect (field fields "total_matches") :to-be 4)
        (expect (field fields "next_commands") :to-equal (list "aitools search --pattern hit --output files --limit 3"))))))

