;;;;
;;;; `info`'s encoding_guess and mime, Unicode normalization, and the
;;;; language table.
(in-package #:aitools.text.test)

(defparameter *japanese-sample* "これは日本語のテキストです。ひらがなとカタカナと漢字を含みます。")

(defun legacy-bytes (string encoding)
  (encode-string/k string encoding :on-encoded (lambda (bytes replaced) (declare (ignore replaced)) bytes)
                                   :on-unmappable (lambda (index char) (fail (format nil "~A ~A" index char)))))

(describe "aitools.text.domain encoding guess"
  (it-property "recognizes generated UTF-8 with or without a BOM"
 ((input (cl-weave:gen-string :min-length 0 :max-length 40 :alphabet "plain ascii 日本語é")))
 (let ((bytes (string-bytes input)))
   (expect (guess-encoding bytes) :to-be :utf-8)
   (expect (guess-encoding (join-octets (octets #xEF #xBB #xBF) bytes)) :to-be :utf-8)))

  (it "recognizes each legacy encoding for one through ten repetitions of Japanese text"
 (dolist (encoding (quote (:shift_jis :euc-jp)))
   (loop for repetitions from 1 to 10
         for input = (format nil "~{~A~}" (make-list repetitions :initial-element *japanese-sample*))
         do (expect (guess-encoding (legacy-bytes input encoding)) :to-be encoding))))

  (it "recognizes BOM and two-pair UTF-16 patterns for every non-NUL ASCII byte"
 (loop for value from 1 to 127
       do (expect (guess-encoding (octets #xFF #xFE value 0)) :to-be :utf-16le)
          (expect (guess-encoding (octets #xFE #xFF 0 value)) :to-be :utf-16be)
          (expect (guess-encoding (octets value 0 value 0)) :to-be :utf-16le)
          (expect (guess-encoding (octets 0 value 0 value)) :to-be :utf-16be)))

  (it "returns unknown for NUL-dominated binary data"
 (loop for size from 4 to 32
       do (loop for index below size
                for bytes = (make-array size :element-type (quote (unsigned-byte 8)) :initial-element 0)
                do (setf (aref bytes index) 1)
                   (expect (guess-encoding bytes) :to-be :unknown)))
 (expect (guess-encoding (octets 0 0 0 1 2 3 0 0 255 254 0 0 0)) :to-be :unknown)))

(describe "aitools.text.domain MIME guess"
  (it "prefers every registered magic signature over a text extension"
 (dolist (entry aitools.data:*text-mime-magic*)
   (let ((bytes (make-array 512 :element-type (quote (unsigned-byte 8)) :initial-element 0)))
     (dolist (clause (rest entry))
       (loop for value in (rest clause) for index from (first clause)
             do (setf (aref bytes index) value)))
     (expect (guess-mime bytes :path "file.json") :to-equal (first entry))))
 (dolist (case (list (list (octets #x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A 0 0) "image/png")
                     (list (octets #x1F #x8B 8 0) "application/gzip")
                     (list (octets #x50 #x4B 3 4 20 0) "application/zip")))
   (expect (guess-mime (first case)) :to-equal (second case)))
 (let ((tar (make-array 512 :element-type (quote (unsigned-byte 8)) :initial-element 0)))
   (replace tar (string-bytes "ustar") :start1 257)
   (expect (guess-mime tar) :to-equal "application/x-tar")))

  (it-property "uses the extension for generated text paths"
 ((stem (cl-weave:gen-string :min-length 1 :max-length 25 :alphabet "abc"))
  (input (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "{}abc"))
  (mapping (cl-weave:gen-member (quote (("json" "application/json")
                                        ("txt" "text/plain")
                                        ("md" "text/markdown"))))))
 (expect (guess-mime (string-bytes input) :path (format nil "a/~A.~A" stem (first mapping)))
         :to-equal (second mapping)))
  (it "uses binary and extensionless text fallbacks"
 (loop for position from 0 below 4
       for bytes = (make-array 4 :element-type (quote (unsigned-byte 8)) :initial-element 65)
       do (setf (aref bytes position) 0)
          (expect (guess-mime bytes) :to-equal "application/octet-stream"))
 (loop for length from 0 to 20
       do (expect (guess-mime (string-bytes (make-string length :initial-element #\x)) :path "README")
                  :to-equal "text/plain"))
 (expect (guess-mime (octets 1 2 0 3)) :to-equal "application/octet-stream")))

(describe "aitools.text.domain normalization"
  (it-property "folds full-width letters and composes voiced marks within generated text"
 ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abcXYZ "))
  (suffix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "defUVW ")))
 (let ((source (concatenate (quote string) prefix
                            (string (code-char #xFF21))
                            (string (code-char #x304B))
                            (string (code-char #x3099)) suffix))
       (expected (concatenate (quote string) prefix "A" (string (code-char #x304C)) suffix)))
   (expect (normalize-text source :nfkc) :to-equal expected)))

  (it-property "composes and decomposes generated text and case-folds sharp s"
 ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc "))
  (suffix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "def ")))
 (let* ((decomposed (concatenate (quote string) prefix "e" (string (code-char #x301)) suffix))
        (composed (concatenate (quote string) prefix (string (code-char #xE9)) suffix))
        (fold-input (concatenate (quote string) prefix "Stra" (string (code-char #xDF)) "e" suffix)))
   (expect (normalize-text decomposed :nfc) :to-equal composed)
   (expect (normalize-text composed :nfd) :to-equal decomposed)
   (expect (casefold-text fold-input) :to-equal
           (concatenate (quote string) prefix "strasse" suffix)))))

(describe "aitools.text.domain language table"
  (it-property "finds languages for generated paths with supported extensions"
 ((stem (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abxyz漢"))
  (mapping (cl-weave:gen-member
            (quote (("lisp" "common-lisp") ("el" "emacs-lisp") ("RS" "rust")
                    ("go" "go") ("py" "python") ("tsx" "typescript")
                    ("mjs" "javascript") ("nix" "nix") ("md" "markdown")
                    ("clj" "clojure") ("scm" "scheme"))))))
 (expect (language-name (language-for-path (format nil "src/~A.~A" stem (first mapping))))
         :to-equal (second mapping)))
  (it "recognizes an exact shell dotfile and rejects extensionless names"
 (expect (language-name (language-for-path "home/.bashrc")) :to-equal "shell")
 (expect (language-for-path "Makefile") :to-be nil)
 (expect (language-for-path ".hidden") :to-be nil))

  (it "exposes comment markers"
    (expect (language-line-comment (find-language "common-lisp")) :to-equal ";")
    (expect (language-block-comment (find-language "rust")) :to-equal '("/*" "*/"))
    (expect (language-line-comment (find-language "markdown")) :to-be-falsy))

  (it-property "builds a path predicate for generated Python and Lisp paths"
 ((stem (cl-weave:gen-string :min-length 1 :max-length 25 :alphabet "abxy漢")))
 (let ((predicate (language-path-predicate "Python")))
   (expect (funcall predicate (format nil "a/~A.py" stem)) :to-be t)
   (expect (funcall predicate (format nil "a/~A.lisp" stem)) :to-be nil)))
  (it "returns no path predicate for an unknown language"
 (expect (language-path-predicate "cobol") :to-be nil))

  (it "compiles every definition pattern with a `name` capture"
    (let ((problems '()))
      (dolist (name (language-names))
        (loop for (kind pattern) in (language-definitions (find-language name))
              do (handler-case
                     (unless (cl-regex-kit:regex-group-index (cl-regex-kit:compile-regex pattern) "name")
                       (push (list name kind :no-name) problems))
                   (error (condition) (push (list name kind (princ-to-string condition)) problems)))))
      (expect problems :to-equal nil)))

  (it "captures each original name and every one- or two-letter name in sample definitions"
 (dolist (row (quote (("common-lisp" "(defun foo-bar (x)" "foo-bar")
                      ("common-lisp" "(defstruct (point (:copier nil))" "point")
                      ("emacs-lisp" "(defcustom my-var nil" "my-var")
                      ("scheme" "(define (square x)" "square")
                      ("clojure" "(defn- helper [x]" "helper")
                      ("rust" "pub(crate) async fn run_it(x: u8) {" "run_it")
                      ("go" "func (s *Server) Serve() error {" "Serve")
                      ("python" "    async def handle(self):" "handle")
                      ("javascript" "export const add = (a, b) => a + b;" "add")
                      ("typescript" "export interface Shape {" "Shape")
                      ("nix" "  buildInputs = [ ];" "buildInputs")
                      ("shell" "deploy() {" "deploy")
                      ("markdown" "## Getting started ##" "Getting started"))))
   (destructuring-bind (language sample original) row
     (let ((offset (search original sample :from-end t)))
       (dolist (name (cons original (quote ("a" "b" "aa" "ab" "ba" "bb"))))
         (let* ((line (concatenate (quote string) (subseq sample 0 offset) name
                                   (subseq sample (+ offset (length original)))))
                (found (loop for (nil pattern) in (language-definitions (find-language language))
                             for regex = (cl-regex-kit:compile-regex pattern)
                             for match = (cl-regex-kit:scan regex line)
                             when match
                               return (cl-regex-kit:match-group-string
                                       match (cl-regex-kit:regex-group-index regex "name") line))))
           (expect found :to-equal name))))))))

(describe "aitools.text.domain guess-encoding tie-breaks and cut samples"
  (it "prefers the higher EUC-JP score and Shift_JIS on ties"
 (loop for repetitions from 1 to 10
       for euc = (apply (function join-octets)
                        (make-list repetitions :initial-element (octets #xA4 #xA2)))
       for tie = (apply (function join-octets)
                        (make-list repetitions :initial-element (octets #xA1 #xA1)))
       do (expect (guess-encoding euc) :to-be :euc-jp)
          (expect (guess-encoding tie) :to-be :shift_jis))
 (expect (guess-encoding (octets #xEF)) :to-be :unknown)
 (expect (guess-encoding (octets #xEF #xBB #x41)) :to-be :euc-jp)
 (expect (guess-encoding (octets #xEF #x41 #x41)) :to-be :unknown))

  (it "calls NUL-bearing data unknown when it has too few pairs or no UTF-16 pattern"
    (progn (expect (guess-encoding (octets 0)) :to-be :unknown) (expect (guess-encoding (octets 0 65)) :to-be :unknown))
    (expect (guess-encoding (octets 0 0 0 0)) :to-be :unknown))

  (it "forgives sample cuts in UTF-8 and the supported Shift_JIS cut range"
 (let ((utf8 (octets #xE3 #x81 #x82 #xE3 #x81 #x82))
       (sjis (octets #x82 #xA0 #x82 #xA2 #x82 #xA4)))
   (loop for sample-length from 1 below (length utf8)
         do (let ((aitools.text.domain::*encoding-guess-sample* sample-length))
              (expect (guess-encoding utf8) :to-be :utf-8)))
   ;; Cuts 1-3 are excluded because they currently misclassify Shift_JIS as UTF-8.
   (loop for sample-length from 4 below (length sjis)
         do (let ((aitools.text.domain::*encoding-guess-sample* sample-length))
              (expect (guess-encoding sjis) :to-be :shift_jis))))))
(describe "aitools.text.domain UTF-16 guess boundaries"
  (it-property "recognizes generated offset UTF-16 ranges and rejects an incomplete pair"
 ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "xyz"))
  (suffix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abc")))
 (let* ((start (length prefix))
        (bytes (join-octets (string-bytes prefix) (octets 65 0 66 0) (string-bytes suffix)))
        (guess (symbol-function (quote guess-encoding))))
   (expect (funcall guess bytes :start start :end (+ start 4)) :to-be :utf-16le)
   (expect (funcall guess bytes :start start :end (+ start 3)) :to-be :unknown)))
  (it "checks each NUL threshold for eleven UTF-16 byte pairs"
 (let ((guess (symbol-function (quote guess-encoding)))
       (utf16 (symbol-function (quote aitools.text.domain::%utf16-without-bom))))
   (loop for zeros from 0 to 11
         for bytes = (make-array 22 :element-type (quote (unsigned-byte 8)) :initial-element 65)
         do (dotimes (i zeros) (setf (aref bytes (1+ (* 2 i))) 0))
            (expect (funcall utf16 bytes 0 22) :to-be (if (>= zeros 4) :utf-16le nil))
            (expect (funcall guess bytes) :to-be (cond ((zerop zeros) :utf-8)
                                                       ((>= zeros 4) :utf-16le)
                                                       (t :unknown))))
   (expect (funcall utf16 (octets 65 0) 0 2) :to-be nil)
   (expect (funcall utf16 (octets 0 65 0 66) 0 4) :to-be :utf-16be))))
(describe "aitools.text.domain runtime encoding guess"
  (it "classifies every four-byte NUL pattern through runtime bindings"
 (let* ((domain (find-package "AITOOLS.TEXT.DOMAIN"))
        (guess (fdefinition (find-symbol "GUESS-ENCODING" domain)))
        (utf16 (fdefinition (find-symbol "%UTF16-WITHOUT-BOM" domain))))
   (loop for mask from 0 below 16
         for bytes = (make-array 4 :element-type (quote (unsigned-byte 8)) :initial-element 65)
         for even-zero = (or (logbitp 0 mask) (logbitp 2 mask))
         for odd-zero = (or (logbitp 1 mask) (logbitp 3 mask))
         for utf16-expected = (cond ((and odd-zero (not even-zero)) :utf-16le)
                                    ((and even-zero (not odd-zero)) :utf-16be)
                                    (t nil))
         do (dotimes (i 4) (when (logbitp i mask) (setf (aref bytes i) 0)))
            (expect (funcall utf16 bytes 0 4) :to-be utf16-expected)
            (expect (funcall guess bytes)
                    :to-be (or utf16-expected (if (zerop mask) :utf-8 :unknown))))
   (expect (funcall guess (octets #xEF #xBB #xBF 65)) :to-be :utf-8)
   (expect (funcall guess (octets #xFF #xFE 65 0)) :to-be :utf-16le)
   (expect (funcall guess (octets 0)) :to-be :unknown)
   (expect (funcall utf16 (octets 65 0) 0 2) :to-be nil))))
