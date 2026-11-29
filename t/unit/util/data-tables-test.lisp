(in-package #:aitools.util.test)

(describe "aitools.data define-data-table"
  (it-property "expands generated string table values"
      ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "base64url")))
    (let ((form (macroexpand-1 `(aitools.data::define-data-table *test-table* :strings (,name)))))
      (expect (third form) :to-equal (list 'quote (list name)))))
  (it-property "expands generated unique alphabets"
      ((raw (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abc012")))
    (let ((alphabet (remove-duplicates raw :test #'char=)))
      (expect (third (macroexpand-1 `(aitools.data::define-data-table *test-table* :alphabet ,alphabet)))
              :to-equal (list 'quote alphabet))))
  (it-property "expands generated string-pair alphabets"
      ((raw (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abc012"))
       (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "hex")))
    (let* ((alphabet (remove-duplicates raw :test #'char=))
           (entry (cons name alphabet)))
      (expect (third (macroexpand-1 `(aitools.data::define-data-table *test-table* :string-pairs (,entry))))
              :to-equal (list 'quote (list entry)))))
  (it-property "expands generated distinct pair names"
      ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "hex")))
    (let* ((first (cons name "0123"))
           (second (cons (concatenate 'string name "!") "4567")))
      (expect (third (macroexpand-1 `(aitools.data::define-data-table *test-table* :string-pairs
                                      (,first ,second))))
              :to-equal (list 'quote (list first second)))))
  (it "rejects nonpositive arities and accepts positive neighbors"
    (loop for arity from -1 to 2
          for entry = (list "min" arity 'cl:min)
          for form = `(aitools.data::define-data-table *test-table* :calc-functions (,entry))
          do (if (plusp arity)
                 (expect (third (macroexpand-1 form)) :to-equal (list 'quote (list entry)))
                 (signals error (macroexpand-1 form)))))
  (it "rejects constant names"
    (signals error
      (macroexpand-1
       '(aitools.data::define-data-table nil :strings ("base64")))))
  (it "rejects duplicate strings, alphabet characters, and pair names"
    (signals error (macroexpand-1 '(aitools.data::define-data-table *bad* :strings ("base64" "base64"))))
    (signals error (macroexpand-1 '(aitools.data::define-data-table *bad* :alphabet "aabc")))
    (signals error (macroexpand-1 '(aitools.data::define-data-table *bad* :string-pairs (("hex" . "001122")))))
    (signals error (macroexpand-1 '(aitools.data::define-data-table *bad* :string-pairs
                                    (("hex" . "0123") ("hex" . "4567"))))))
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
