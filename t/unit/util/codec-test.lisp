(in-package #:aitools.util.test)

(defparameter *all-octets*
  (let ((vector (make-array 256 :element-type '(unsigned-byte 8))))
    (dotimes (index 256 vector) (setf (aref vector index) index))))

(describe "aitools.util.domain encode-octets"
  (it-property "encodes arbitrary octets using the RFC 4648 bit groups"
      ((bytes (gen-list (gen-integer :min 0 :max 255) :min-length 0 :max-length 64)))
    (let* ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
           (bits (format nil "~{~8,'0B~}" bytes))
           (padded-bits (concatenate 'string bits
                                     (make-string (mod (- (length bits)) 6) :initial-element #\0)))
           (expected
             (with-output-to-string (out)
               (loop for start from 0 below (length padded-bits) by 6
                     do (write-char (char alphabet
                                          (parse-integer padded-bits :start start :end (+ start 6)
                                                         :radix 2)) out))
               (loop repeat (mod (- 4 (mod (ceiling (length bits) 6) 4)) 4)
                     do (write-char #\= out)))))
      (expect (encode-octets "base64"
                             (make-array (length bytes) :element-type '(unsigned-byte 8)
                                                        :initial-contents bytes))
              :to-equal expected)))

  (it "encodes each octet according to the hex and URL alphabets"
    (let ((unreserved "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-._~"))
      (loop for byte below 256
            for hex = (format nil "~2,'0X" byte)
            for url = (if (find (code-char byte) unreserved)
                          (string (code-char byte))
                          (concatenate 'string "%" hex))
            do (expect (encode-octets "hex" (octets byte)) :to-equal (string-downcase hex))
               (expect (encode-octets "url" (octets byte)) :to-equal url))))
  (it "rejects unsupported encoding schemes"
    (signals type-error (encode-octets "rot13" (octets 97)))))
(describe "aitools.util.domain codec predicates"
  (it "classifies every octet as whitespace, URL-unreserved, or hexadecimal"
    (let ((whitespace (symbol-function 'aitools.util.domain::%ascii-whitespace-octet-p))
          (unreserved (symbol-function 'aitools.util.domain::%url-unreserved-p))
          (digit-value (symbol-function 'aitools.util.domain::%hex-digit-value))
          (url-alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-._~")
          (hex-alphabet "0123456789abcdef"))
      (loop for octet below 256
            for char = (code-char octet)
            for expected-hex = (position (char-downcase char) hex-alphabet)
            do (expect (not (null (funcall whitespace octet)))
                       :to-be (not (null (find octet '(9 10 13 32)))))
               (expect (not (null (funcall unreserved octet)))
                       :to-be (not (null (find char url-alphabet))))
               (expect (funcall digit-value octet) :to-equal expected-hex)))))

(describe "aitools.util.domain decode-text"
  (it-property "round-trips generated octet vectors through a generated codec"
      ((octets (gen-list (gen-integer :min 0 :max 255) :min-length 0 :max-length 64))
       (scheme (cl-weave:gen-member '("base64" "url" "hex"))))
    (let ((vector (make-array (length octets) :element-type '(unsigned-byte 8)
                                             :initial-contents octets)))
      (multiple-value-bind (kind decoded) (decode scheme (encode-octets scheme vector))
        (expect kind :to-be :decoded)
        (expect decoded :to-equalp vector))))
  (it "round-trips every prefix of the complete octet domain through every codec"
    (loop for length from 0 to 256
          for bytes = (subseq *all-octets* 0 length)
          do (dolist (scheme '("base64" "url" "hex"))
               (multiple-value-bind (kind decoded) (decode scheme (encode-octets scheme bytes))
                 (expect kind :to-be :decoded)
                 (expect decoded :to-equalp bytes)))))
  (it "accepts each ASCII whitespace byte at every position in base64 and hex"
    (dolist (whitespace '(#\Space #\Tab #\Return #\Newline))
      (dolist (entry '(("base64" "Zm9v" (102 111 111)) ("hex" "FF0a" (255 10))))
        (destructuring-bind (scheme text expected) entry
          (loop for position from 0 to (length text)
                for input = (concatenate 'string (subseq text 0 position)
                                         (string whitespace) (subseq text position))
                do (multiple-value-bind (kind bytes) (decode scheme input)
                     (expect kind :to-be :decoded)
                     (expect (coerce bytes 'list) :to-equal expected)))))))

  (it-property "accepts unpadded base64 with generated ASCII whitespace"
      ((bytes (gen-list (gen-integer :min 0 :max 255) :min-length 0 :max-length 64))
       (position (gen-integer :min 0 :max 100))
       (whitespace (cl-weave:gen-member (list #\Space #\Tab #\Return #\Newline))))
    (let* ((vector (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))
           (encoded (string-right-trim "=" (encode-octets "base64" vector)))
           (split (mod position (1+ (length encoded))))
           (wrapped (concatenate 'string (subseq encoded 0 split) (string whitespace)
                                 (subseq encoded split))))
      (multiple-value-bind (kind decoded) (decode "base64" wrapped)
        (expect kind :to-be :decoded)
        (expect decoded :to-equalp vector))))

  (it-property "accepts mixed-case hex with generated ASCII whitespace"
      ((bytes (gen-list (gen-integer :min 0 :max 255) :min-length 0 :max-length 64))
       (case-mask (gen-integer :min 0 :max 65535))
       (position (gen-integer :min 0 :max 128))
       (whitespace (cl-weave:gen-member (list #\Space #\Tab #\Return #\Newline))))
    (let* ((vector (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))
           (encoded (encode-octets "hex" vector))
           (split (mod position (1+ (length encoded))))
           (wrapped (with-output-to-string (out)
                      (loop for char across encoded for index from 0
                            do (when (= index split) (write-char whitespace out))
                               (write-char (if (logbitp (mod index 16) case-mask)
                                               (char-upcase char) char) out))
                      (when (= split (length encoded)) (write-char whitespace out)))))
      (multiple-value-bind (kind decoded) (decode "hex" wrapped)
        (expect kind :to-be :decoded)
        (expect decoded :to-equalp vector))))

  (it-property "preserves literal plus and percent-encoded plus in URL decoding"
      ((prefix (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abc+")))
    (let ((input (concatenate 'string prefix "+%2B"))
          (expected (concatenate 'string prefix "++")))
      (multiple-value-bind (kind decoded) (decode "url" input)
        (expect kind :to-be :decoded)
        (expect decoded :to-equalp (string-bytes expected)))))

  (it-property "reports the byte offset of malformed encoded input after a valid prefix"
      ((bytes (gen-list (gen-integer :min 0 :max 255) :min-length 0 :max-length 30))
       (scheme (cl-weave:gen-member '("base64" "hex" "url"))))
    (let* ((octets (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))
           (prefix (encode-octets scheme octets))
           (suffix (cond ((string= scheme "base64") "!")
                         ((string= scheme "hex") "g")
                         (t "%zz")))
           (reason (cond ((string= scheme "base64") "byte is not in the base64 alphabet")
                         ((string= scheme "hex") "byte is not a hex digit")
                         (t "'%' is not followed by two hex digits")))
           (input (concatenate 'string prefix suffix)))
      (expect (decode-text scheme (string-bytes input) :on-decoded (constantly :decoded) :on-invalid #'list)
              :to-equal (list (length (string-bytes prefix)) reason))))

  (it "rejects unsupported schemes and URL-safe base64 under the standard scheme"
    (expect (decode "base64" "-_8=") :to-be :invalid)
    (signals type-error
      (decode-text "rot13" (octets)
                   :on-decoded (constantly :decoded)
                   :on-invalid (constantly :invalid)))))

(describe "aitools.util.domain UTF-8 helpers"
  (it-property "reports the byte offset of invalid UTF-8 after a valid Unicode prefix"
      ((prefix (cl-weave:gen-string :min-length 0 :max-length 40 :alphabet "abc é漢"))
       (invalid (cl-weave:gen-member '((255) (194) (224 128) (192 128) (224 128 128)))))
    (let* ((prefix-bytes (string-bytes prefix))
           (bytes (make-array (+ (length prefix-bytes) (length invalid))
                              :element-type '(unsigned-byte 8))))
      (replace bytes prefix-bytes)
      (replace bytes invalid :start1 (length prefix-bytes))
      (expect (octets->utf-8 bytes :on-text #'identity :on-invalid #'identity)
              :to-be (length prefix-bytes))
      (when (equal invalid '(255))
        (expect (octets->lenient-text bytes)
                :to-equal (concatenate 'string prefix (string (code-char #xfffd))))))))

(describe "aitools.util.domain decode-text error reports"
  (it-each (("base64" "Zg=" "truncated base64 padding")
            ("base64" "Zm9==" "excess base64 padding")
            ("base64" "Z" "truncated base64 group")
            ("base64" "Zm9=v" "data after '=' padding")
            ("base64" "=Zg=" "misplaced '=' padding")
            ("hex" "0g" "byte is not a hex digit")
            ("hex" "abc" "odd number of hex digits")
            ("url" "%4" "'%' is not followed by two hex digits"))
      "rejects ~A ~S: ~A"
      (scheme text reason)
    (expect (second (decode-text scheme (string-bytes text)
                                 :on-decoded (constantly :decoded) :on-invalid #'list))
            :to-equal reason))

  (it "maps every byte to its RFC 4648 base64 value and decodes punctuation symbols"
    (let ((digit-value (symbol-function (quote aitools.util.domain::%base64-digit-value)))
          (alphabet (string-bytes "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")))
      (expect (loop for octet below 256 collect (funcall digit-value octet))
              :to-equal (loop for octet below 256 collect (position octet alphabet))))
    (expect (coerce (nth-value 1 (decode "base64" "+/8=")) (quote list))
            :to-equal (quote (251 255)))))
