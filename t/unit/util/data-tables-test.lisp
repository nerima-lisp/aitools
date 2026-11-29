(in-package #:aitools.util.test)

(describe "aitools.data define-data-table"
  (it-property "accepts generated distinct strings and rejects duplicates"
      ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "base64url")))
    (let ((form (macroexpand-1 `(aitools.data::define-data-table *test-table* :strings (,name)))))
      (expect (third form) :to-equal (list 'quote (list name))))
    (signals error
      (macroexpand-1 `(aitools.data::define-data-table *test-table* :strings (,name ,name)))))
  (it-property "accepts generated unique alphabets and rejects a repeated character"
      ((raw (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abc012")))
    (let* ((alphabet (remove-duplicates raw :test #'char=))
           (repeated (concatenate 'string (subseq alphabet 0 1) alphabet)))
      (expect (third (macroexpand-1 `(aitools.data::define-data-table *test-table* :alphabet ,alphabet)))
              :to-equal (list 'quote alphabet))
      (signals error
        (macroexpand-1 `(aitools.data::define-data-table *test-table* :alphabet ,repeated)))))
  (it-property "validates generated string-pair alphabets"
      ((raw (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abc012"))
       (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "hex")))
    (let* ((alphabet (remove-duplicates raw :test #'char=))
           (entry (cons name alphabet))
           (repeated (with-output-to-string (out)
                       (loop for char across alphabet do (write-char char out) (write-char char out)))))
      (expect (third (macroexpand-1 `(aitools.data::define-data-table *test-table* :string-pairs (,entry))))
              :to-equal (list 'quote (list entry)))
      (signals error
        (macroexpand-1 `(aitools.data::define-data-table *test-table* :string-pairs
                           (,(cons name repeated)))))))
  (it-property "accepts generated distinct names and rejects duplicate pair names"
      ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "hex")))
    (let* ((first (cons name "0123"))
           (second (cons (concatenate 'string name "!") "4567")))
      (expect (third (macroexpand-1 `(aitools.data::define-data-table *test-table* :string-pairs
                                      (,first ,second))))
              :to-equal (list 'quote (list first second)))
      (signals error
        (macroexpand-1 `(aitools.data::define-data-table *test-table* :string-pairs
                           (,first ,(cons name "4567")))))))
  (it-property "accepts generated positive arities and rejects nonpositive arities"
      ((magnitude (gen-integer :min 0 :max 100)))
    (let ((valid (list "min" (1+ magnitude) 'cl:min)))
      (expect (third (macroexpand-1 `(aitools.data::define-data-table *test-table* :calc-functions (,valid))))
              :to-equal (list 'quote (list valid)))
      (signals error
        (macroexpand-1 `(aitools.data::define-data-table *test-table* :calc-functions
                           (("min" ,(- magnitude) cl:min)))))))
  (it "rejects constant names"
    (signals error
      (macroexpand-1
       '(aitools.data::define-data-table nil :strings ("base64")))))
  (it "validates calculation handler declarations"
    (signals error
      (macroexpand-1
       '(aitools.data::define-data-table *unknown-functions* :calc-functions
          (("min" 1 :unknown-operation)))))
    (signals error
      (macroexpand-1
       '(aitools.data::define-data-table *unbound-functions* :calc-functions
          (("min" 1 cl:otherwise)))))
    (signals error
      (macroexpand-1
       '(aitools.data::define-data-table *non-cl-functions* :calc-functions
          (("min" 1 aitools.util.domain:codec-scheme-p)))))
    (signals error
      (macroexpand-1
       '(aitools.data::define-data-table *macro-functions* :calc-functions
          (("min" 1 cl:when)))))
    (signals error
      (macroexpand-1
       '(aitools.data::define-data-table *special-functions* :calc-functions
          (("min" 1 cl:if)))))
    (expect
     (first
      (macroexpand-1
       '(aitools.data::define-data-table *valid-functions* :calc-functions
          (("min" :variadic cl:min)
           ("round" 1 :round-half-away-from-zero)))))
     :to-be 'cl:defparameter)))
