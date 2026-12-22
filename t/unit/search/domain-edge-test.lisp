(in-package #:aitools.search.test)

(describe "aitools.search.domain edge contracts"
  (describe "byte folding and line ends"
    (it "folds every octet according to the ASCII uppercase range"
      (dotimes (octet 256)
        (expect (funcall (symbol-function 'aitools.search.domain::%ascii-fold) octet)
                :to-be (if (<= 65 octet 90) (+ octet 32) octet))))
    (it "finds a mixed-case ASCII needle when folding"
      (expect (octets-find (%bytes "abc") (%bytes "XABC") 0 :fold t) :to-be 1))
    (it "finds content ends for LF, CR LF, and final lines"
      (let ((octets (%bytes (format nil "lf~%cr~C~%end" #\Return))))
        (expect (funcall (symbol-function 'aitools.search.domain::line-content-end) octets 0) :to-be 2)
        (expect (funcall (symbol-function 'aitools.search.domain::line-content-end) octets 3) :to-be 5)
        (expect (funcall (symbol-function 'aitools.search.domain::line-content-end) octets 7) :to-be 10)
        (expect (funcall (symbol-function 'aitools.search.domain::line-content-end) octets 6) :to-be 6))))

  (describe "language index contracts"
    (it "builds an index for every registered language"
      (expect (plusp (length (aitools.text.domain:language-names))) :to-be t)
      (dolist (name (aitools.text.domain:language-names))
        (let* ((language (aitools.text.domain:find-language name))
               (index (aitools.search.domain::%build-language-index language))
               (kinds (aitools.search.domain::language-index-kinds index))
               (names (aitools.search.domain::language-index-name-groups index))
               (levels (aitools.search.domain::language-index-level-groups index)))
          (expect (eq (aitools.search.domain::language-index-language index) language) :to-be t)
          (expect (coerce kinds 'list)
                  :to-equal (mapcar #'first (aitools.text.domain:language-definitions language)))
          (expect (length names) :to-be (length kinds))
          (expect (length levels) :to-be (length kinds))
          (expect (every #'integerp (coerce names 'list)) :to-be t)
          (expect (every (lambda (group) (or (null group) (integerp group))) (coerce levels 'list)) :to-be t))))
    (it "reports the invalid definition pattern"
      (let* ((language (aitools.text.domain::make-language :name "broken" :identifier "[a-z]+"
                                                           :definitions (list (list "function" "[abc"))))
             (message (handler-case (progn (aitools.search.domain::%build-language-index language) nil)
                        (error (condition) (princ-to-string condition)))))
        (expect (not (null (and message (search "definition pattern 0" message)))) :to-be t)
        (expect (not (null (and message (search "does not compile" message)))) :to-be t)
        (expect (not (null (and message (search "[abc" message)))) :to-be t))))

  (it "preserves boundary and interior starts when an S-expression opener is absent"
    (let ((octets (%bytes "text")))
      (dolist (start '(0 2 4))
        (expect (aitools.search.domain::%sexp-end octets start nil) :to-be start))))
  (it "returns every requested start when an S-expression opener is absent"
    (let ((octets (%bytes (make-string 30 :initial-element #\x))))
      (loop for start from 0 to 30
            do (expect (aitools.search.domain::%sexp-end octets start nil) :to-be start))))

  (describe "Rust raw string delimiters"
    (it "ends a plain raw string at its quote"
      (expect (aitools.search.domain::%rust-raw-string-end (%bytes "r\"plain\" tail") 0)
              :to-be 7))
    (it "ends a raw string at its matching hashes"
      (loop for count from 1 to 8 do
            (let* ((hashes (make-string count :initial-element #\#))
                   (literal (format nil "r~A\"~A\"~A" hashes "many" hashes))
                   (octets (%bytes (concatenate 'string literal " tail"))))
              (expect (aitools.search.domain::%rust-raw-string-end octets 0) :to-be (1- (length literal))))))
    (it "ends a raw byte string at its matching hashes"
      (loop for count from 1 to 8 do
            (let* ((hashes (make-string count :initial-element #\#))
                   (literal (format nil "br~A\"~A\"~A" hashes "byte" hashes))
                   (octets (%bytes (concatenate 'string literal " tail"))))
              (expect (aitools.search.domain::%rust-raw-string-end octets 0) :to-be (1- (length literal))))))
    (it "skips a shorter delimiter before the matching delimiter"
      (loop for count from 2 to 8 do
            (let* ((hashes (make-string count :initial-element #\#))
                   (shorter (make-string (1- count) :initial-element #\#))
                   (literal (format nil "r~A\"short\"~A then \"full\"~A" hashes shorter hashes))
                   (octets (%bytes (concatenate 'string literal " tail"))))
              (expect (aitools.search.domain::%rust-raw-string-end octets 0) :to-be (1- (length literal))))))
    (it "ends an unclosed raw string at the last byte"
      (loop for count from 1 to 8 do
            (let* ((hashes (make-string count :initial-element #\#))
                   (octets (%bytes (format nil "r~A\"~A" hashes "open"))))
              (expect (aitools.search.domain::%rust-raw-string-end octets 0) :to-be (1- (length octets)))))))
  (it "checks small raw-string hash counts and shorter closing delimiters"
    (loop for count from 0 to 3
          for hashes = (make-string count :initial-element #\#)
          do (dolist (prefix '("r" "br"))
               (let* ((literal (format nil "~A~A\"x\"~A" prefix hashes hashes))
                      (octets (%bytes (concatenate 'string literal " tail"))))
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
                   (octets (%bytes (concatenate 'string literal " tail"))))
              (expect (aitools.search.domain::%rust-raw-string-end octets 0)
                      :to-be (1- (length literal)))))))
  (describe "incomplete Rust raw string prefixes"
    (it "rejects incomplete byte-string prefixes"
      (dolist (literal '("b" "bx"))
        (expect (aitools.search.domain::%rust-raw-string-end (%bytes literal) 0) :to-be nil)))
    (it "rejects a prefix without an opening quote"
      (loop for count from 0 to 8 do
            (let ((prefix (format nil "r~A" (make-string count :initial-element #\#))))
              (expect (aitools.search.domain::%rust-raw-string-end (%bytes prefix) 0) :to-be nil)
              (expect (aitools.search.domain::%rust-raw-string-end (%bytes (concatenate 'string prefix "x")) 0) :to-be nil))))
    (it "ends at EOF when the closing delimiter has too few hashes"
      (loop for count from 1 to 8 do
            (let* ((hashes (make-string count :initial-element #\#))
                   (shorter (make-string (1- count) :initial-element #\#))
                   (octets (%bytes (format nil "r~A\"x\"~A" hashes shorter))))
              (expect (aitools.search.domain::%rust-raw-string-end octets 0) :to-be (1- (length octets)))))))
  (it "skips Rust raw and byte strings with matching delimiters"
    (expect (outline-of "/w/a.rs"
                        (lines "fn f() {"
                               "  let close = r#\"}\"#;" "  let plain = r\"}\";"
                               "  let bytes = b\"}\";" "  let byte_raw = br##\"}\"##;"
                               "  let shorter = r##\" } \"# } still inside \"##;"
                               "  use_value(close);" "}" "fn later() {}"))
            :to-equal (list (list 1 8 "function" "f") (list 9 9 "function" "later")))
    (expect (outline-of "/w/a.rs"
                        (lines "fn f() {" "  let value = r##\" } \"#"
                               "  } inside"))
            :to-equal (list (list 1 3 "function" "f"))))

  (it "keeps a two-marker line inside a three-marker fence"
    (let* ((fences (aitools.search.domain::%fence-lines (%bytes (format nil "```~%# inside~%``~%# still inside~%```~%# visible~%")))))
      (loop for line from 1 to 5 do (expect (gethash line fences) :to-be t))
      (expect (gethash 6 fences) :to-be nil)))
  (it "marks blank lines and both markers inside a Markdown fence"
    (dolist (hidden '(0 1 20))
      (let* ((text (format nil "```lisp~%~%~{~A~%~}```~%# visible~%"
                           (make-list hidden :initial-element "# hidden")))
             (fences (aitools.search.domain::%fence-lines (%bytes text)))
             (closing (+ hidden 3)))
        (loop for line from 1 to closing do (expect (gethash line fences) :to-be t))
        (expect (gethash (1+ closing) fences) :to-be nil)))))
