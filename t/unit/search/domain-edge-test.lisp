(in-package #:aitools.search.test)

(describe "aitools.search.domain edge contracts"
  (describe "byte folding and line ends"
 (it "folds every octet according to the ASCII uppercase range"
   (dotimes (octet 256)
     (expect (aitools.search.domain::%ascii-fold octet)
             :to-be (if (<= 65 octet 90) (+ octet 32) octet))))
 (cl-weave:it-property "finds generated mixed-case ASCII needles when folding"
  ((word (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abc")))
  (let ((haystack (concatenate (quote string) "X" (string-upcase word))))
    (expect (octets-find (%bytes word) (%bytes haystack) 0 :fold t) :to-be 1)))
 (cl-weave:it-property "finds content ends for generated LF, CR LF, and final lines"
  ((lf (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "lf"))
   (crlf (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "crlf"))
   (tail (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "tail")))
  (let* ((octets (%bytes (format nil "~A~%~A~C~%~A" lf crlf #\Return tail)))
         (second-start (1+ (length lf)))
         (third-start (+ second-start (length crlf) 2)))
    (expect (aitools.search.domain::line-content-end octets 0) :to-be (length lf))
    (expect (aitools.search.domain::line-content-end octets second-start) :to-be (+ second-start (length crlf)))
    (expect (aitools.search.domain::line-content-end octets third-start) :to-be (+ third-start (length tail)))
    (expect (aitools.search.domain::line-content-end octets (1- third-start)) :to-be (1- third-start)))))

  (describe "language index contracts"
 (it "builds an index for every registered language"
   (dolist (name (aitools.text.domain:language-names))
     (let* ((language (aitools.text.domain:find-language name))
            (index (aitools.search.domain::%build-language-index language))
            (kinds (aitools.search.domain::language-index-kinds index))
            (names (aitools.search.domain::language-index-name-groups index))
            (levels (aitools.search.domain::language-index-level-groups index)))
       (expect (eq (aitools.search.domain::language-index-language index) language) :to-be t)
       (expect (coerce kinds (quote list))
               :to-equal (mapcar (function first) (aitools.text.domain:language-definitions language)))
       (expect (length names) :to-be (length kinds))
       (expect (length levels) :to-be (length kinds))
       (expect (every (function integerp) (coerce names (quote list))) :to-be t)
       (expect (every (lambda (group) (or (null group) (integerp group))) (coerce levels (quote list))) :to-be t))))
 (it "reports the invalid definition pattern"
    (let ((suffix "abc")) (let* ((pattern (concatenate (quote string) "[" suffix))
         (language (aitools.text.domain::make-language :name "broken" :identifier "[a-z]+"
                                                        :definitions (list (list "function" pattern))))
         (message (handler-case (progn (aitools.search.domain::%build-language-index language) nil)
                    (error (condition) (princ-to-string condition)))))
    (expect (not (null (and message (search "definition pattern 0" message)))) :to-be t)
    (expect (not (null (and message (search "does not compile" message)))) :to-be t)
    (expect (not (null (and message (search pattern message)))) :to-be t)))))

  (it "preserves boundary and interior starts when an S-expression opener is absent"
    (let ((octets (%bytes "text")))
      (dolist (start (quote (0 2 4)))
        (expect (aitools.search.domain::%sexp-end octets start nil) :to-be start))))
  (cl-weave:it-property
   "returns the requested start when an S-expression opener is absent"
   ((text (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "text "))
    (offset (cl-weave:gen-integer :min 0 :max 30)))
   (let ((start (mod offset (1+ (length text)))))
     (expect (aitools.search.domain::%sexp-end (%bytes text) start nil)
             :to-be start)))

  (describe "Rust raw string delimiters"
 (cl-weave:it-property "ends a plain raw string at its quote"
  ((body (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "plain")))
  (let* ((literal (format nil "r\"~A\"" body))
         (octets (%bytes (concatenate (quote string) literal " tail"))))
    (expect (aitools.search.domain::%rust-raw-string-end octets 0) :to-be (1- (length literal)))))
 (cl-weave:it-property "ends a raw string at its matching hashes"
  ((body (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "many"))
   (count (cl-weave:gen-integer :min 1 :max 8)))
  (let* ((hashes (make-string count :initial-element #\#))
         (literal (format nil "r~A\"~A\"~A" hashes body hashes))
         (octets (%bytes (concatenate (quote string) literal " tail"))))
    (expect (aitools.search.domain::%rust-raw-string-end octets 0) :to-be (1- (length literal)))))
 (cl-weave:it-property "ends a raw byte string at its matching hashes"
  ((body (cl-weave:gen-string :min-length 0 :max-length 12 :alphabet "byte"))
   (count (cl-weave:gen-integer :min 1 :max 8)))
  (let* ((hashes (make-string count :initial-element #\#))
         (literal (format nil "br~A\"~A\"~A" hashes body hashes))
         (octets (%bytes (concatenate (quote string) literal " tail"))))
    (expect (aitools.search.domain::%rust-raw-string-end octets 0) :to-be (1- (length literal)))))
 (cl-weave:it-property "skips a shorter delimiter before the matching delimiter"
  ((count (cl-weave:gen-integer :min 2 :max 8)))
  (let* ((hashes (make-string count :initial-element #\#))
         (shorter (make-string (1- count) :initial-element #\#))
         (literal (format nil "r~A\"short\"~A then \"full\"~A" hashes shorter hashes))
         (octets (%bytes (concatenate (quote string) literal " tail"))))
    (expect (aitools.search.domain::%rust-raw-string-end octets 0) :to-be (1- (length literal)))))
 (cl-weave:it-property "ends an unclosed raw string at the last byte"
  ((body (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "open"))
   (count (cl-weave:gen-integer :min 1 :max 8)))
  (let* ((hashes (make-string count :initial-element #\#))
         (octets (%bytes (format nil "r~A\"~A" hashes body))))
    (expect (aitools.search.domain::%rust-raw-string-end octets 0) :to-be (1- (length octets))))))
  (it "checks small raw-string hash counts and shorter closing delimiters"
    (loop for count from 0 to 3
          for hashes = (make-string count :initial-element #\#)
          do (dolist (prefix (quote ("r" "br")))
               (let* ((literal (format nil "~A~A\"x\"~A" prefix hashes hashes))
                      (octets (%bytes (concatenate (quote string) literal " tail"))))
                 (expect (aitools.search.domain::%rust-raw-string-end octets 0)
                         :to-be (1- (length literal)))))
             (when (plusp count)
               (let* ((shorter (make-string (1- count) :initial-element #\#))
                      (literal (format nil "r~A\"x\"~A" hashes shorter))
                      (octets (%bytes literal)))
                 (expect (aitools.search.domain::%rust-raw-string-end octets 0)
                         :to-be (1- (length octets))))
               (let* ((shorter (make-string (1- count) :initial-element #\#))
                      (literal (format nil "r~A\"x\"~A y \"z\"~A" hashes shorter hashes))
                      (octets (%bytes (concatenate (quote string) literal " tail"))))
                 (expect (aitools.search.domain::%rust-raw-string-end octets 0)
                         :to-be (1- (length literal)))))))
  (describe "incomplete Rust raw string prefixes"
 (it "rejects incomplete byte-string prefixes"
   (dolist (literal (quote ("b" "bx")))
     (expect (aitools.search.domain::%rust-raw-string-end (%bytes literal) 0) :to-be nil)))
 (cl-weave:it-property "rejects a prefix without an opening quote"
  ((count (cl-weave:gen-integer :min 0 :max 8)))
  (let ((prefix (format nil "r~A" (make-string count :initial-element #\#))))
    (expect (aitools.search.domain::%rust-raw-string-end (%bytes prefix) 0) :to-be nil)
    (expect (aitools.search.domain::%rust-raw-string-end (%bytes (concatenate (quote string) prefix "x")) 0) :to-be nil)))
 (cl-weave:it-property "ends at EOF when the closing delimiter has too few hashes"
  ((count (cl-weave:gen-integer :min 1 :max 8)))
  (let* ((hashes (make-string count :initial-element #\#))
         (shorter (make-string (1- count) :initial-element #\#))
         (octets (%bytes (format nil "r~A\"x\"~A" hashes shorter))))
    (expect (aitools.search.domain::%rust-raw-string-end octets 0) :to-be (1- (length octets))))))
  (it "skips Rust raw and byte strings with matching delimiters"
    (let ((name "f")) (expect (outline-of "/w/a.rs"
                     (lines (format nil "fn ~A() {" name)
                            "  let close = r#\"}\"#;" "  let plain = r\"}\";"
                            "  let bytes = b\"}\";" "  let byte_raw = br##\"}\"##;"
                            "  let shorter = r##\" } \"# } still inside \"##;"
                            "  use_value(close);" "}" "fn later() {}"))
         :to-equal (list (list 1 8 "function" name) (list 9 9 "function" "later")))
 (expect (outline-of "/w/a.rs"
                     (lines (format nil "fn ~A() {" name) "  let value = r##\" } \"#"
                            "  } inside"))
         :to-equal (list (list 1 3 "function" name)))))

  (it "requires three markers and a closing fence at least as long as its opener"
    (let* ((text (format nil "```~%# inside~%``~%# still inside~%```~%# visible~%"))
           (fences (aitools.search.domain::%fence-lines (%bytes text))))
      (loop for line from 1 to 5 do (expect (gethash line fences) :to-be t))
      (expect (gethash 6 fences) :to-be nil)))
  (cl-weave:it-property
 "marks blank lines and both markers inside a Markdown fence"
 ((hidden (cl-weave:gen-integer :min 0 :max 20)))
 (let* ((text (format nil "```lisp~%~%~{~A~%~}```~%# visible~%"
                      (make-list hidden :initial-element "# hidden")))
        (fences (aitools.search.domain::%fence-lines (%bytes text)))
        (closing (+ hidden 3)))
   (loop for line from 1 to closing do (expect (gethash line fences) :to-be t))
   (expect (gethash (1+ closing) fences) :to-be nil))))

  