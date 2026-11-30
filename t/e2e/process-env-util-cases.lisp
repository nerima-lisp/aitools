(in-package #:aitools.e2e.test)

;;; Correspondence table rows 45-47: utility commands.

(defun uuid-shape (text)
  "TEXT with each hex digit shown as x, except the version nibble and the
RFC 4122 variant (v when it is 8, 9, a, or b)."
  (let ((lower (string-downcase (trimmed text))))
    (map 'string (lambda (char index)
                   (cond ((char= char #\-) #\-)
                         ((= index 14) char)
                         ((and (= index 19) (find char "89ab")) #\v)
                         ((digit-char-p char 16) #\x)
                         (t #\?)))
         lower (loop for i below (length lower) collect i))))

(defun util-octets (bytes)
  "BYTES (a vector of integers) as a fresh octet vector."
  (coerce bytes '(vector (unsigned-byte 8))))

(defun util-check-base64-encode (ws octets &optional fixed)
  (put ws "b.bin" octets)
  (expect (trimmed (jget (run-ok ws '("util" "encode" "base64" "--content-file" "b.bin")) "output"))
          :to-equal (trimmed (oracle ws '("base64") "base64 < b.bin" fixed))))

(defun util-check-base64-decode (ws octets)
  (put ws "b.bin" octets)
  (let ((encoded (trimmed (oracle ws '("base64") "base64 < b.bin" nil))))
    (run-ok ws (list "util" "decode" "base64" "--content" encoded "--to" "a.bin"))
    (expect (file-octets ws "a.bin") :to-equalp octets)
    ;; The boundary enumeration reuses one workspace, and --to refuses an
    ;; existing target.
    (delete-file (ws-path ws "a.bin"))))

(defun util-check-hex-decode (ws octets)
  "Check `util decode hex` against xxd, following the text or binary result
shape the command chooses for OCTETS."
  (put ws "b.bin" octets)
  (let* ((encoded (trimmed (oracle ws '("xxd") "xxd -p b.bin" nil)))
         (envelope (run-ok ws (list "util" "decode" "hex" "--content" encoded))))
    (expect (jget envelope "bytes") :to-be (length octets))
    (if (jget envelope "binary")
        (expect (jget envelope "output_hex")
                :to-equal (remove-if (lambda (char) (member char '(#\Newline #\Space #\Tab #\Return)))
                                     encoded))
        (progn
          (put ws "b.hex" encoded)
          (expect (jget envelope "output")
                  :to-equal (oracle ws '("xxd") "xxd -r -p b.hex" nil))))))

(defun util-calc-tokens (left right operators)
  "Tokens of the fixed shape ((a op b) op c) op (d op e): LEFT is (a d),
RIGHT is (b c e), and OPERATORS is (op1 op2 op3 op4)."
  (list "(" "(" (first left) (first operators) (first right) ")"
        (second operators) (second right) ")"
        (third operators) "(" (second left) (fourth operators) (third right) ")"))

(defun util-calc-text (tokens)
  (format nil "~{~A~}" tokens))

(defun util-calc-expr-script (tokens)
  "expr receives each token as its own argument; quoting keeps its operators
and parentheses away from the shell."
  (format nil "expr~{ '~A'~}" tokens))

(describe "aitools e2e rows 45-46 generated utility results"
  (cl-weave:around-each (next)
    ;; Each trial runs one aitools process and one or two shell oracles.
    ;; TODO-MEASURE for the 20-trial wall time.
    (let ((cl-weave:*property-test-count* 20))
      (funcall next)))

  (define-row-property (45 "base64 is util encode base64" :foreign ("base64")) (ws)
    ((bytes (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255)
                                 :min-length 1 :max-length 40)))
    (util-check-base64-encode ws (util-octets bytes) nil))

  (define-row-property (45 "base64 -d > file is util decode --to" :foreign ("base64")) (ws)
    ((bytes (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255)
                                 :min-length 1 :max-length 40)))
    (util-check-base64-decode ws (util-octets bytes)))

  (define-row-property (45 "xxd -r -p is util decode hex" :foreign ("xxd")) (ws)
    ((bytes (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255)
                                 :min-length 1 :max-length 40)))
    (util-check-hex-decode ws (util-octets bytes)))

  (define-row-property (45 "URL encoding as jq @uri does is util encode url" :foreign ("jq")) (ws)
    ((value (cl-weave:gen-string :min-length 0 :max-length 20
                                 :alphabet "abcXYZ09 &/?#=~+-_.é日")))
    (expect (format nil "~A~%" (jget (run-ok ws (list "util" "encode" "url" "--content" value)) "output"))
            :to-equal (oracle ws '("jq") "jq -rn --arg v \"$E2E_VALUE\" '$v | @uri'" nil
                              :env `(("E2E_VALUE" . ,value)))))

  (define-row-property (46 "expr is util calc" :foreign ("expr")) (ws)
    ((left (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 20)
                              :min-length 2 :max-length 2))
     (right (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 20)
                               :min-length 3 :max-length 3))
     (operators (cl-weave:gen-list (cl-weave:gen-character :alphabet "+-*")
                                   :min-length 4 :max-length 4)))
    (let* ((tokens (util-calc-tokens left right operators))
           (result (run-ok ws (list "util" "calc" (util-calc-text tokens))))
           ;; POSIX expr exits 1 when the result is zero.
           (expected (oracle ws '("expr") (util-calc-expr-script tokens) nil
                             :expect-status '(0 1))))
      (expect (trimmed (jget result "result")) :to-equal (trimmed expected))))

  (define-row-property (46 "python3's integer arithmetic is util calc" :foreign ("python3")) (ws)
    ((left (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 20)
                              :min-length 2 :max-length 2))
     ;; A right operand may be a divisor, so zero is excluded there only.
     (right (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 20)
                               :min-length 3 :max-length 3))
     ;; The operator before the last parenthesized group divides by that
     ;; group's value, which may be zero, so it stays out of the % alphabet.
     (outer (cl-weave:gen-list (cl-weave:gen-character :alphabet "+-*%")
                               :min-length 3 :max-length 3))
     (middle (cl-weave:gen-character :alphabet "+-*")))
    (let* ((operators (list (first outer) (second outer) middle (third outer)))
           (expression (util-calc-text (util-calc-tokens left right operators)))
           (result (run-ok ws (list "util" "calc" expression)))
           ;; Python's % takes the divisor's sign, as this calc's MOD does.
           (expected (oracle ws '("python3")
                             (format nil "python3 -c 'print(~A)'" expression) nil)))
      (expect (trimmed (jget result "result")) :to-equal (trimmed expected)))))

;; The empty input and the three base64 padding lengths, with the byte values
;; at the ends of the octet range, are one finite domain enumerated here.
(define-row-case (45 "codecs at the empty and padding boundaries" :foreign ("base64" "xxd")) (ws)
  (dolist (bytes (list #() #(0) #(0 255) #(0 1 2 250 255 104 105)))
    (let ((octets (util-octets bytes)))
      (util-check-base64-encode ws octets
                                (when (equalp bytes #(0 1 2 250 255 104 105))
                                  (format nil "AAEC+v9oaQ==~%")))
      (util-check-base64-decode ws octets)
      (util-check-hex-decode ws octets))))

;; util calc's power syntax (`**` against bc's `^`) and fraction rendering
;; are single points, so they stay fixed comparisons rather than properties.
(define-row-case (46 "bc is util calc" :foreign ("bc")) (ws)
  (expect (format nil "~A~%" (jget (run-ok ws '("util" "calc" "2**100 - 3*(4+5)")) "result"))
          :to-equal (oracle ws '("bc") "echo '2^100 - 3*(4+5)' | BC_LINE_LENGTH=0 bc"
                            (format nil "1267650600228229401496703205349~%"))))

(define-row-case (46 "python3 -c 'print(10/4)' is util calc" :foreign ("python3")) (ws)
  (expect (format nil "~A~%" (jget (run-ok ws '("util" "calc" "10/4")) "result"))
          :to-equal (oracle ws '("python3") "python3 -c 'print(10/4)'" (format nil "2.5~%"))))

;; No input exists to generate for these two: the assertion is the shape of
;; the one value each command returns.
(define-row-case (47 "uuidgen's format is util uuid's" :foreign ("uuidgen")) (ws)
  (expect (uuid-shape (jget (run-ok ws '("util" "uuid")) "values" 0))
          :to-equal (uuid-shape (oracle ws '("uuidgen") "uuidgen" nil))))

(define-row-case (47 "openssl rand -hex 16's format is util random --length 32 --alphabet hex" :foreign ("openssl")) (ws)
  (flet ((shape (text) (map 'string (lambda (char) (if (find char "0123456789abcdef") #\x #\?)) (trimmed text))))
    (expect (shape (jget (run-ok ws '("util" "random" "--length" "32" "--alphabet" "hex")) "values" 0))
            :to-equal (shape (oracle ws '("openssl") "openssl rand -hex 16" nil)))))
