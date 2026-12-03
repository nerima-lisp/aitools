;;;;
;;;; UTF-8 policies and `transcode`'s encodings. Byte vectors for
;;;; Shift_JIS and EUC-JP are the JIS code points of the characters (e.g.
;;;; 日 = JIS 0x467C = SJIS 93 FA = EUC C6 FC), cross-checked against the
;;;; generated glibc tables.
(in-package #:aitools.text.test)

(defun decode (bytes encoding &key replace)
  (decode-octets/k bytes encoding :replace replace
                                  :on-decoded (lambda (string replacements) (list string replacements))
                                  :on-invalid (lambda (position) (list :invalid position))))

(defun encode (string encoding &key replace)
  (encode-string/k string encoding :replace-unmappable replace
                                   :on-encoded (lambda (bytes replaced) (list (coerce bytes 'list) replaced))
                                   :on-unmappable (lambda (index char) (list :unmappable index char))))

(describe "aitools.text.domain UTF-8"
  (it-property "replaces invalid bytes without counting genuine U+FFFD"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abcXYZ"))
     (middle (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "defUVW")))
    (let* ((replacement (string (code-char #xFFFD)))
           (bytes (join-octets (string-bytes prefix) (octets #xFF)
                               (string-bytes middle) (string-bytes replacement) (octets #xC3))))
      (multiple-value-bind (decoded errors) (decode-utf8 bytes)
        (expect decoded :to-equal (concatenate 'string prefix replacement middle replacement replacement))
        (expect errors :to-be 2))))

  (it-property "round-trips valid UTF-8 without errors"
    ((input (cl-weave:gen-string :min-length 0 :max-length 40 :alphabet "日本語 oké")))
    (multiple-value-bind (decoded errors) (decode-utf8 (string-bytes input))
      (expect decoded :to-equal input)
      (expect errors :to-be 0)))

  (it-property "reports the first invalid UTF-8 byte after a generated prefix"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abcd")))
    (let ((bytes (join-octets (string-bytes prefix) (octets #xC3 #x28))))
      (expect (decode-utf8-strict/k bytes
                :on-decoded #'identity
                :on-invalid (lambda (position) (list :invalid position)))
              :to-equal (list :invalid (length prefix)))
      (expect (utf8-valid-p bytes) :to-be nil)))
  (it-property "encodes a generated substring as UTF-8"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz"))
     (content (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "é日本ab"))
     (suffix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz")))
    (let* ((input (concatenate 'string prefix content suffix))
           (bytes (encode-utf8 input :start (length prefix) :end (+ (length prefix) (length content)))))
      (expect bytes :to-equalp (string-bytes content))
      (expect (utf8-valid-p bytes) :to-be t)))
  (it "rejects an incomplete UTF-8 sequence"
    (expect (utf8-valid-p (octets #xE2 #x82)) :to-be nil)))

(describe "aitools.text.domain legacy encodings"
  (it "resolves every registered alias and canonical encoding name"
    (dolist (alias aitools.data:*encoding-aliases*)
      (dolist (name (list (car alias) (string-upcase (car alias)) (string-downcase (car alias))))
        (expect (find-encoding name) :to-be (cdr alias))))
    (expect (find-encoding "CP932") :to-be :shift_jis)
    (expect (find-encoding "EUC-JP") :to-be :euc-jp)
    (expect (find-encoding "latin1") :to-be :iso-8859-1)
    (expect (find-encoding "ebcdic") :to-be nil)
    (expect (mapcar #'encoding-name *supported-encodings*)
            :to-equal '("utf-8" "shift_jis" "euc-jp" "iso-8859-1" "utf-16le" "utf-16be")))

  (it "encodes and decodes Shift_JIS (CP932) known vectors"
    (expect (encode "日本語ｱ" :shift_jis) :to-equal '((#x93 #xFA #x96 #x7B #x8C #xEA #xB1) 0))
    (expect (decode (octets #x93 #xFA #x96 #x7B #x8C #xEA #xB1) :shift_jis) :to-equal '("日本語ｱ" 0))
    (expect (encode (string (code-char #x2460)) :shift_jis) :to-equal '((#x87 #x40) 0)))

  (it "decodes CP932's duplicate codes but encodes to the preferred one"
    (expect (decode (octets #x87 #x90) :shift_jis) :to-equal (list (string (code-char #x2252)) 0))
    (expect (encode (string (code-char #x2252)) :shift_jis) :to-equal '((#x81 #xE0) 0)))

  (it "encodes and decodes EUC-JP including half-width kana and JIS X 0212"
    (expect (encode "日ｱ丂" :euc-jp) :to-equal '((#xC6 #xFC #x8E #xB1 #x8F #xB0 #xA1) 0))
    (expect (decode (octets #xC6 #xFC #x8E #xB1 #x8F #xB0 #xA1) :euc-jp) :to-equal '("日ｱ丂" 0)))

  (it "round-trips every reversible mapping of both tables"
    (flet ((round-trip-failures (triples encoding)
             (loop for i from 0 below (length triples) by 3
                   for code = (aref triples i)
                   for char = (code-char (aref triples (1+ i)))
                   when (= 1 (aref triples (+ i 2)))
                     unless (let ((bytes (first (encode (string char) encoding))))
                              (and (= code (reduce (lambda (a b) (+ (* a 256) b)) bytes))
                                   (equal (decode (coerce bytes '(simple-array (unsigned-byte 8) (*))) encoding)
                                          (list (string char) 0))))
                       collect code)))
      (expect (round-trip-failures aitools.data:*cp932-mapping* :shift_jis) :to-equal nil)
      (expect (round-trip-failures aitools.data:*euc-jp-mapping* :euc-jp) :to-equal nil)))

  (it-property "reports and replaces a Shift_JIS error while preserving an ASCII trail"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "Aabc"))
     (suffix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz")))
    (let ((bytes (join-octets (string-bytes prefix) (octets #x81 #x20) (string-bytes suffix))))
      (expect (decode bytes :shift_jis) :to-equal (list :invalid (length prefix)))
      (expect (decode bytes :shift_jis :replace t)
              :to-equal (list (concatenate 'string prefix (string (code-char #xFFFD)) " " suffix) 1))))
  (it-property "replaces an EUC-JP error while preserving an ASCII trail"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc"))
     (suffix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz")))
    (let ((bytes (join-octets (string-bytes prefix) (octets #x8F #xA1 #x20) (string-bytes suffix))))
      (expect (decode bytes :euc-jp :replace t)
              :to-equal (list (concatenate 'string prefix (string (code-char #xFFFD)) " " suffix) 1))))
  (it "reports an incomplete EUC-JP lead byte"
    (expect (decode (octets #xA1) :euc-jp) :to-equal '(:invalid 0)))

  (it-property "reports and replaces an unmappable ISO-8859-1 character after a prefix"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abc")))
    (let ((input (concatenate 'string prefix "日")))
      (expect (encode input :iso-8859-1) :to-equal (list :unmappable (length prefix) #\日))
      (expect (encode input :iso-8859-1 :replace t)
              :to-equal (list (append (coerce (string-bytes prefix) 'list) (list 63)) 1))))
  (it-property "replaces an unmappable Shift_JIS character after a prefix"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abc")))
    (expect (encode (concatenate 'string prefix "😀") :shift_jis :replace t)
            :to-equal (list (append (coerce (string-bytes prefix) 'list) (list 63)) 1)))

  (it-property "matches UTF-16LE reference bytes and decodes generated text"
    ((input (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "aé漢😀")))
    (let ((bytes (sb-ext:string-to-octets input :external-format :utf-16le)))
      (expect (encode input :utf-16le) :to-equal (list (coerce bytes 'list) 0))
      (expect (decode bytes :utf-16le) :to-equal (list input 0))))
  (it-property "matches UTF-16BE reference bytes and decodes generated text"
    ((input (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "aé漢😀")))
    (let ((bytes (sb-ext:string-to-octets input :external-format :utf-16be)))
      (expect (encode input :utf-16be) :to-equal (list (coerce bytes 'list) 0))
      (expect (decode bytes :utf-16be) :to-equal (list input 0))))
  (it "decodes every ISO-8859-1 byte and rejects a truncated UTF-16 surrogate"
    (loop for value from 0 to 255
          do (expect (decode (octets value) :iso-8859-1)
                     :to-equal (list (string (code-char value)) 0)))
    (expect (decode (octets #x3D #xD8) :utf-16le) :to-equal '(:invalid 0))))

(describe "aitools.text.domain charset edge paths"
  (it-property "replaces an invalid Shift_JIS pair and consumes its non-ASCII trail"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "ab"))
     (suffix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "Ax")))
    (let ((bytes (join-octets (string-bytes prefix) (octets #x81 #xFF) (string-bytes suffix))))
      (expect (decode bytes :shift_jis :replace t)
              :to-equal (list (concatenate 'string prefix (string (code-char #xFFFD)) suffix) 1))))
  (it-property "replaces a truncated Shift_JIS lead byte after a generated prefix"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "Aabc")))
    (expect (decode (join-octets (string-bytes prefix) (octets #x81)) :shift_jis :replace t)
            :to-equal (list (concatenate 'string prefix (string (code-char #xFFFD))) 1)))

  (it-property "replaces an incomplete UTF-16LE code unit after generated text"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 25 :alphabet "Aab漢")))
    (let ((bytes (join-octets (sb-ext:string-to-octets prefix :external-format :utf-16le)
                              (octets #x42))))
      (expect (decode bytes :utf-16le :replace t)
              :to-equal (list (concatenate 'string prefix (string (code-char #xFFFD))) 1))))
  (it "decodes every ISO-8859-1 byte without replacements when replacement is enabled"
    (loop for value from 0 to 255
          do (expect (decode (octets value) :iso-8859-1 :replace t)
                     :to-equal (list (string (code-char value)) 0))))

  (it "returns NIL when an invalid input has no error handler"
    (expect (decode-octets/k (octets #xFF) :utf-8 :on-decoded #'list) :to-be nil)
    (expect (encode-string/k (string (code-char #xD800)) :utf-8 :on-encoded #'list)
            :to-be nil))
  (it-property "reports the generated surrogate and its character index to the handler"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc"))
     (code (cl-weave:gen-integer :min #xD800 :max #xDFFF)))
    (let ((input (concatenate 'string prefix (string (code-char code)))))
      (expect (encode-string/k input :utf-8 :on-encoded #'list
                              :on-unmappable (lambda (index char) (list index (char-code char))))
              :to-equal (list (length prefix) code))))
  (it-property "decodes generated UTF-8 inside the requested range"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz"))
     (input (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "Aé漢")))
    (let* ((encoded (string-bytes input))
           (start (1+ (length prefix)))
           (bytes (join-octets (string-bytes prefix) (octets #xFF) encoded (octets #xFF))))
      (expect (decode-octets/k bytes :utf-8 :start start :end (+ start (length encoded))
                               :on-decoded (lambda (string replacements) (list string replacements)))
              :to-equal (list input 0))))
  (it-property "decodes generated Shift_JIS text inside the requested range"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc"))
     (suffix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz")))
    (let* ((encoded (join-octets (string-bytes prefix) (octets #x93 #xFA) (string-bytes suffix)))
           (bytes (join-octets (octets #xFF) encoded (octets #xFF))))
      (expect (decode-octets/k bytes :shift_jis :start 1 :end (1+ (length encoded))
                               :on-decoded (lambda (string replacements) (list string replacements)))
              :to-equal (list (concatenate 'string prefix "日" suffix) 0))))
  (it "reports a truncated multibyte range and accepts an empty range"
    (expect (decode-octets/k (octets #x41 #x93 #xFA #x42) :shift_jis :start 1 :end 2
                             :on-invalid (lambda (position) (list position))
                             :on-decoded (lambda (string replacements) (list string replacements)))
            :to-equal (list 1))
    (expect (decode-octets/k (octets 65) :utf-8 :start 1 :end 1
                             :on-decoded (lambda (string replacements) (list string replacements)))
            :to-equal (list "" 0))))
(describe "aitools.text.domain UTF-16 decoder slice"
  (it-property "decodes only the generated UTF-16 range"
    ((input (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "AB漢é😀")))
    (let* ((encoded (sb-ext:string-to-octets input :external-format :utf-16le))
           (bytes (join-octets (octets #xFF) encoded (octets #xFF)))
           (decode-octets (symbol-function 'decode-octets/k)))
      (expect (funcall decode-octets bytes :utf-16le
                       :start 1 :end (1+ (length encoded))
                       :on-decoded (lambda (string replacements) (list string replacements))
                       :on-invalid (lambda (position) (list :invalid position)))
              :to-equal (list input 0)))))
(describe "aitools.text.domain runtime charset entry points"
  (it-property "calls charset entry points on generated UTF-8 through runtime bindings"
    ((input (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "Axé漢")))
    (let* ((domain (find-package "AITOOLS.TEXT.DOMAIN"))
           (decode-octets (fdefinition (find-symbol "DECODE-OCTETS/K" domain)))
           (decode-utf8 (fdefinition (find-symbol "DECODE-UTF8" domain)))
           (decode-strict (fdefinition (find-symbol "DECODE-UTF8-STRICT/K" domain)))
           (valid-utf8 (fdefinition (find-symbol "UTF8-VALID-P" domain)))
           (encode-utf8 (fdefinition (find-symbol "ENCODE-UTF8" domain)))
           (bytes (string-bytes input)))
      (expect (funcall decode-octets bytes :utf-8
                       :on-decoded (lambda (string replacements) (list string replacements))
                       :on-invalid #'list)
              :to-equal (list input 0))
      (expect (multiple-value-list (funcall decode-utf8 bytes)) :to-equal (list input 0))
      (expect (funcall decode-strict bytes :on-decoded #'identity :on-invalid #'list)
              :to-equal input)
      (expect (funcall valid-utf8 bytes) :to-be t)
      (expect (funcall encode-utf8 input) :to-equalp bytes)))
  (it "reports an invalid byte through runtime UTF-8 decoder bindings"
    (let* ((domain (find-package "AITOOLS.TEXT.DOMAIN"))
           (decode-utf8 (fdefinition (find-symbol "DECODE-UTF8" domain)))
           (decode-strict (fdefinition (find-symbol "DECODE-UTF8-STRICT/K" domain))))
      (expect (multiple-value-list (funcall decode-utf8 (octets #xFF)))
              :to-equal (list (string (code-char #xFFFD)) 1))
      (expect (funcall decode-strict (octets #xFF)
                       :on-decoded #'identity :on-invalid #'list)
              :to-equal (list 0)))))
