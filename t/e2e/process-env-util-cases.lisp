(in-package #:aitools.e2e.test)

;;; Correspondence table rows 45-47: utility commands.

(defun uuid-shape (text)
  "TEXT with each hex digit shown as x, except the version nibble and the
RFC 4122 variant (v when it is 8, 9, a, or b)."
  (let ((lower (string-downcase (trimmed text))))
    (map 'string (lambda (character index)
                   (cond ((char= character #\-) #\-)
                         ((= index 14) character)
                         ((and (= index 19) (find character "89ab")) #\v)
                         ((digit-char-p character 16) #\x)
                         (t #\?)))
         lower (loop for i below (length lower) collect i))))

;; The alphabets `util random --alphabet` accepts, from
;; aitools.data:*util-random-alphabets*. They are the expected sets, so a
;; command that samples outside the requested one fails the property below.
(defparameter +util-random-alphabet-table+
  '(("hex" . "0123456789abcdef")
    ("alnum" . "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789")
    ("base64url" . "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_")))

(defun util-octets (bytes)
  "BYTES (a vector of integers) as a fresh octet vector."
  (coerce bytes '(vector (unsigned-byte 8))))

(defun util-utf-8-p (octets)
  "True when OCTETS are valid UTF-8, the condition `util decode` chooses the
text result shape by."
  (handler-case
      (progn (cl-codec-kit:octets-to-string octets :encoding :utf-8) t)
    (cl-codec-kit:decode-error () nil)))

(defun util-check-base64-encode (ws octets &optional fixed)
  (put ws "b.bin" octets)
  (expect (trimmed (jget (run-ok ws '("util" "encode" "base64" "--content-file" "b.bin")) "output"))
          :to-equal (trimmed (oracle ws '("base64") "base64 < b.bin" fixed))))

(defun util-check-base64-decode (ws octets)
  (put ws "b.bin" octets)
  (let* ((encoded (trimmed (oracle ws '("base64") "base64 < b.bin" nil)))
         (envelope (run-ok ws (list "util" "decode" "base64" "--content" encoded "--to" "a.bin"))))
    (expect (jget envelope "bytes") :to-be (length octets))
    (expect (file-octets ws "a.bin") :to-equalp octets)
    ;; The boundary enumeration reuses one workspace, and --to refuses an
    ;; existing target.
    (delete-file (ws-path ws "a.bin"))))

(defun util-check-hex-decode (ws octets)
  "Check `util decode hex` against xxd, expecting the text result shape when
OCTETS are valid UTF-8 and the binary shape otherwise.  The shape follows the
input, not the envelope's own `binary` member."
  (put ws "b.bin" octets)
  (let* ((encoded (trimmed (oracle ws '("xxd") "xxd -p b.bin" nil)))
         (envelope (run-ok ws (list "util" "decode" "hex" "--content" encoded))))
    (expect (jget envelope "bytes") :to-be (length octets))
    (if (util-utf-8-p octets)
        (progn
          (expect (jget envelope "binary") :to-be nil)
          (expect (jget envelope "output_hex") :to-be nil)
          (put ws "b.hex" encoded)
          (expect (jget envelope "output")
                  :to-equal (oracle ws '("xxd") "xxd -r -p b.hex" nil)))
        (progn
          (expect (jget envelope "binary") :to-be t)
          (expect (jget envelope "output") :to-be nil)
          ;; xxd -p wraps its output; the command returns continuous lowercase.
          (expect (jget envelope "output_hex")
                  :to-equal (remove-if (lambda (character)
                                         (member character '(#\Newline #\Space #\Tab #\Return)))
                                       encoded))))))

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

(describe "aitools e2e rows 45-47 generated utility results"
  (cl-weave:around-each (next)
    ;; Each trial runs one aitools process and at most two oracle processes
    ;; (hex decode's text branch needs a second xxd; util random runs none).
    ;; Measured on 2026-12-01: 3,821 ms for the slowest property here.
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

  (define-row-property (45 "xxd -r -p is util decode hex on UTF-8 input" :foreign ("xxd")) (ws)
    ((octets (cl-weave:gen-map #'octets
                               (cl-weave:gen-string :min-length 0 :max-length 20
                                                    :alphabet "abcXYZ09 &/?#=~+-_.é日"))))
    (util-check-hex-decode ws octets))

  ;; 0xFF is never part of a valid UTF-8 sequence, so every input here takes
  ;; the binary shape.
  (define-row-property (45 "xxd -r -p is util decode hex on non-UTF-8 input" :foreign ("xxd")) (ws)
    ((octets (cl-weave:gen-map (lambda (bytes)
                                 (util-octets (concatenate 'vector bytes #(255))))
                               (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255)
                                                    :min-length 0 :max-length 39))))
    (util-check-hex-decode ws octets))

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
      (expect (trimmed (jget result "result")) :to-equal (trimmed expected))))

  ;; A power is generated: bc writes it with `^` where util calc writes `**`,
  ;; but the integer value is the same. 0 <= base <= 9 and 0 <= exponent <= 20
  ;; keep the result below 9^21, far inside the 65536-bit result budget.
  (define-row-property (46 "bc's integer powers are util calc's **" :foreign ("bc")) (ws)
    ((base (cl-weave:gen-integer :min 0 :max 9))
     (exponent (cl-weave:gen-integer :min 0 :max 20)))
    (expect (format nil "~A~%" (jget (run-ok ws (list "util" "calc"
                                                       (format nil "~D**~D" base exponent)))
                                     "result"))
            :to-equal (oracle ws '("bc")
                              (format nil "echo '~D^~D' | BC_LINE_LENGTH=0 bc"
                                      base exponent)
                              nil)))

  ;; A divisor of 2^a * 5^b divides 10^4, so every quotient here has at most
  ;; four fractional digits and is exact.  python3 prints it with Decimal,
  ;; since float division would render an integral quotient as "2.0" where
  ;; util calc drops the fraction.  Non-terminating fractions are not
  ;; generated: their rounded 10-decimal results would have to agree digit for
  ;; digit.
  (define-row-property (46 "python3's terminating division is util calc's /" :foreign ("python3")) (ws)
    ((dividend (cl-weave:gen-integer :min 0 :max 1000))
     (twos (cl-weave:gen-integer :min 0 :max 4))
     (fives (cl-weave:gen-integer :min 0 :max 4)))
    (let* ((divisor (* (expt 2 twos) (expt 5 fives)))
           (expression (format nil "~D/~D" dividend divisor)))
      (expect (format nil "~A~%" (jget (run-ok ws (list "util" "calc" expression)) "result"))
              :to-equal (oracle ws '("python3")
                                (format nil "python3 -c 'from decimal import Decimal; print(Decimal(~D)/Decimal(~D))'"
                                        dividend divisor)
                                nil))))

  ;; openssl's random bytes have no value to compare, so the property asserts
  ;; the alphabet contract directly; the foreign name keeps row 47 covered.
  (define-row-property (47 "openssl rand's alphabets are util random --length N --alphabet A"
                           :foreign ("openssl")) (ws)
    ((size (cl-weave:gen-integer :min 1 :max 64))
     (alphabet-name (cl-weave:gen-member (mapcar #'car +util-random-alphabet-table+))))
    (let* ((alphabet (cdr (assoc alphabet-name +util-random-alphabet-table+ :test #'string=)))
           (values (jlist (jget (run-ok ws (list "util" "random"
                                                 "--length" (format nil "~D" size)
                                                 "--alphabet" alphabet-name))
                                "values")))
           (generated (first values)))
      (expect (length values) :to-be 1)
      (expect (length generated) :to-be size)
      (expect (every (lambda (character) (find character alphabet)) generated) :to-be t))))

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

;; `util uuid` takes no input, so the assertion is the shape of the one value
;; it returns; `util random`'s --length and --alphabet are generated above.
(define-row-case (47 "uuidgen's format is util uuid's" :foreign ("uuidgen")) (ws)
  (expect (uuid-shape (jget (run-ok ws '("util" "uuid")) "values" 0))
          :to-equal (uuid-shape (oracle ws '("uuidgen") "uuidgen" nil))))
