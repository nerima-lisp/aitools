(in-package #:aitools.e2e.test)

;;; Correspondence table rows 45-47: utility commands.

(defun uuid-shape (text)
  "TEXT with each hex digit as x, except the version nibble and RFC 4122 variant."
  (let ((lower (string-downcase (trimmed text))))
    (map 'string (lambda (character index)
                   (cond ((char= character #\-) #\-) ((= index 14) character)
                         ((and (= index 19) (find character "89ab")) #\v)
                         ((digit-char-p character 16) #\x) (t #\?)))
         lower (loop for i below (length lower) collect i))))

;; The alphabets `util random --alphabet` accepts, from
;; aitools.data:*util-random-alphabets*; they are the expected sets.
(defparameter +util-random-alphabet-table+
  '(("hex" . "0123456789abcdef")
    ("alnum" . "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789")
    ("base64url" . "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_")))

(defun util-octets (bytes) (coerce bytes '(vector (unsigned-byte 8))))

(defun util-utf-8-p (octets)
  "True when OCTETS are well-formed UTF-8, checked from the byte-level rules
here so this validator is independent of the codec the command uses."
  (block valid
    (loop with length = (length octets) and index = 0
          while (< index length)
          do (let* ((lead (aref octets index))
                    (need (cond ((< lead #x80) 0) ((< lead #xC2) (return-from valid))
                                ((< lead #xE0) 1) ((< lead #xF0) 2)
                                ((<= lead #xF4) 3) (t (return-from valid))))
                    (code (case need (0 lead) (1 (logand lead #x1F))
                               (2 (logand lead #x0F)) (t (logand lead #x07)))))
               (dotimes (offset need)
                 (let ((next (and (< (+ index offset 1) length) (aref octets (+ index offset 1)))))
                   (unless (and next (<= #x80 next #xBF)) (return-from valid))
                   (setf code (logior (ash code 6) (logand next #x3F)))))
               (when (or (and (= need 1) (< code #x80)) (and (= need 2) (< code #x800))
                         (and (= need 3) (< code #x10000)) (<= #xD800 code #xDFFF) (< #x10FFFF code))
                 (return-from valid))
               (incf index (1+ need))))
    t))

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
    ;; The boundary enumeration reuses one workspace, and --to refuses an existing target.
    (delete-file (ws-path ws "a.bin"))))

(defun util-check-hex-decode (ws octets)
  "Check `util decode hex` against xxd, expecting the text shape when OCTETS are
valid UTF-8 and the binary shape otherwise; the shape follows the input."
  (put ws "b.bin" octets)
  (let* ((encoded (trimmed (oracle ws '("xxd") "xxd -p b.bin" nil)))
         (envelope (run-ok ws (list "util" "decode" "hex" "--content" encoded))))
    (expect (jget envelope "bytes") :to-be (length octets))
    (if (util-utf-8-p octets)
        (progn
          (expect (jget envelope "binary") :to-be nil)
          (expect (jget envelope "output_hex") :to-be nil)
          (put ws "b.hex" encoded)
          (expect (jget envelope "output") :to-equal (oracle ws '("xxd") "xxd -r -p b.hex" nil)))
        (progn
          (expect (jget envelope "binary") :to-be t)
          (expect (jget envelope "output") :to-be nil)
          ;; xxd -p wraps its output; the command returns continuous lowercase.
          (expect (jget envelope "output_hex")
                  :to-equal (remove-if (lambda (character)
                                         (member character '(#\Newline #\Space #\Tab #\Return)))
                                       encoded))))))

(defun util-random-string (ws size alphabet)
  (jget (run-ok ws (list "util" "random" "--length" (format nil "~D" size) "--alphabet" alphabet))
        "values" 0))

(defun util-hex-string-p (text size)
  (and (= (length text) size)
       (every (lambda (character) (find character "0123456789abcdef")) text)))

(defun util-check-bc (ws expression bc-expression)
  (expect (format nil "~A~%" (jget (run-ok ws (list "util" "calc" expression)) "result"))
          :to-equal (oracle ws '("bc")
                            (format nil "echo '~A' | BC_LINE_LENGTH=0 bc" bc-expression)
                            nil)))

(defun util-calc-tokens (left right operators)
  "Tokens of ((a op b) op c) op (d op e): LEFT is (a d), RIGHT is (b c e)."
  (list "(" "(" (first left) (first operators) (first right) ")"
        (second operators) (second right) ")"
        (third operators) "(" (second left) (fourth operators) (third right) ")"))
(defun util-calc-text (tokens) (format nil "~{~A~}" tokens))
(defun util-calc-expr-script (tokens)
  "expr takes each token as one argument; quoting keeps operators from the shell."
  (format nil "expr~{ '~A'~}" tokens))

(describe "aitools e2e rows 45-47 generated utility results"
  (cl-weave:around-each (next)
    ;; A trial runs one or two aitools processes and at most two oracles:
    ;; util random draws twice; hex decode's text branch needs a second xxd.
    (let ((cl-weave:*property-test-count* 20))
      (funcall next)))
  (define-row-property (45 "base64 is util encode base64" :foreign ("base64")) (ws)
    ((bytes (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255) :min-length 1 :max-length 40)))
    (util-check-base64-encode ws (util-octets bytes) nil))
  (define-row-property (45 "base64 -d > file is util decode --to" :foreign ("base64")) (ws)
    ((bytes (cl-weave:gen-vector (cl-weave:gen-integer :min 0 :max 255) :min-length 1 :max-length 40)))
    (util-check-base64-decode ws (util-octets bytes)))
  (define-row-property (45 "xxd -r -p is util decode hex on UTF-8 input" :foreign ("xxd")) (ws)
    ((octets (cl-weave:gen-map #'octets (cl-weave:gen-string :min-length 0 :max-length 20
                                                             :alphabet "abcXYZ09 &/?#=~+-_.é日"))))
    (util-check-hex-decode ws octets))
  (define-row-property (45 "hex decode rejects a lone continuation byte" :foreign ("xxd")) (ws)
    ((bytes (cl-weave:gen-vector (cl-weave:gen-integer :min #x80 :max #xBF) :min-length 1 :max-length 8)))
    (util-check-hex-decode ws (util-octets bytes)))
  (define-row-property (45 "hex decode rejects a truncated sequence" :foreign ("xxd")) (ws)
    ((lead (cl-weave:gen-integer :min #xC2 :max #xF4))
     (extra (cl-weave:gen-integer :min 0 :max 2))
     (bytes (cl-weave:gen-vector (cl-weave:gen-integer :min #x80 :max #xBF) :min-length 2 :max-length 2)))
    (let ((needed (cond ((<= lead #xDF) 2) ((<= lead #xEF) 3) (t 4))))
      (util-check-hex-decode ws (util-octets
                                 (concatenate 'vector (vector lead)
                                              (subseq bytes 0 (mod extra (1- needed))))))))
  ;; Each input carries all three overlong lengths: C0 80, a 3-byte and a 4-byte form.
  (define-row-property (45 "hex decode rejects an overlong encoding" :foreign ("xxd")) (ws)
    ((cp3 (cl-weave:gen-integer :min 0 :max #x7FF))
     (cp4 (cl-weave:gen-integer :min 0 :max #xFFFF)))
    (util-check-hex-decode
     ws (util-octets
         (concatenate 'vector #(192 128)
                      (vector #xE0 (logior #x80 (ash cp3 -6)) (logior #x80 (logand cp3 #x3F)))
                      (vector #xF0 (logior #x80 (ash cp4 -12)) (logior #x80 (logand (ash cp4 -6) #x3F))
                              (logior #x80 (logand cp4 #x3F)))))))
  (define-row-property (45 "hex decode rejects a surrogate" :foreign ("xxd")) (ws)
    ((second (cl-weave:gen-integer :min #xA0 :max #xBF))
     (third (cl-weave:gen-integer :min #x80 :max #xBF)))
    (util-check-hex-decode ws (util-octets (vector #xED second third))))
  (define-row-property (45 "URL encoding as jq @uri does is util encode url" :foreign ("jq")) (ws)
    ((value (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abcXYZ09 &/?#=~+-_.é日")))
    (expect (format nil "~A~%" (jget (run-ok ws (list "util" "encode" "url" "--content" value)) "output"))
            :to-equal (oracle ws '("jq") "jq -rn --arg v \"$E2E_VALUE\" '$v | @uri'" nil
                              :env `(("E2E_VALUE" . ,value)))))
  (define-row-property (46 "expr is util calc" :foreign ("expr")) (ws)
    ((left (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 20) :min-length 2 :max-length 2))
     (right (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 20) :min-length 3 :max-length 3))
     (operators (cl-weave:gen-list (cl-weave:gen-character :alphabet "+-*") :min-length 4 :max-length 4)))
    (let* ((tokens (util-calc-tokens left right operators))
           (result (run-ok ws (list "util" "calc" (util-calc-text tokens))))
           ;; POSIX expr exits 1 when the result is zero.
           (expected (oracle ws '("expr") (util-calc-expr-script tokens) nil :expect-status '(0 1))))
      (expect (trimmed (jget result "result")) :to-equal (trimmed expected))))
  (define-row-property (46 "python3's integer arithmetic is util calc" :foreign ("python3")) (ws)
    ((left (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 20) :min-length 2 :max-length 2))
     ;; A right operand may be a divisor, so zero is excluded there only.
     (right (cl-weave:gen-list (cl-weave:gen-integer :min 1 :max 20) :min-length 3 :max-length 3))
     ;; The operator before the last group divides by that group, which may be zero.
     (outer (cl-weave:gen-list (cl-weave:gen-character :alphabet "+-*%") :min-length 3 :max-length 3))
     (middle (cl-weave:gen-character :alphabet "+-*")))
    (let* ((operators (list (first outer) (second outer) middle (third outer)))
           (expression (util-calc-text (util-calc-tokens left right operators)))
           (result (run-ok ws (list "util" "calc" expression)))
           ;; Python's % takes the divisor's sign, as this calc's MOD does.
           (expected (oracle ws '("python3") (format nil "python3 -c 'print(~A)'" expression) nil)))
      (expect (trimmed (jget result "result")) :to-equal (trimmed expected))))
  ;; bc writes `^` where util calc writes `**`; the ranges stay inside the budget.
  (define-row-property (46 "bc's integer powers are util calc's **" :foreign ("bc")) (ws)
    ((base (cl-weave:gen-integer :min 0 :max 99))
     (exponent (cl-weave:gen-integer :min 0 :max 200)))
    (util-check-bc ws (format nil "~D**~D" base exponent) (format nil "~D^~D" base exponent)))
  ;; The old fixed example's shape: a large power inside a compound expression.
  (define-row-property (46 "bc is util calc on a compound power" :foreign ("bc")) (ws)
    ((base (cl-weave:gen-integer :min 0 :max 20))
     (exponent (cl-weave:gen-integer :min 0 :max 20))
     (factor (cl-weave:gen-integer :min 0 :max 20))
     (offset (cl-weave:gen-integer :min 0 :max 20))
     (right (cl-weave:gen-integer :min 0 :max 20)))
    (util-check-bc ws (format nil "~D**~D - ~D*(~D+~D)" base exponent factor offset right)
                   (format nil "~D^~D - ~D*(~D+~D)" base exponent factor offset right)))
  ;; A divisor of 2^a * 5^b divides 10^4, so every quotient here has at most
  ;; four fractional digits and is exact; Decimal avoids float's "2.0".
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
  ;; The output is random, so no reference tool can supply a value: check the
  ;; length, alphabet membership, and that two draws differ.  The length is 16
  ;; or more so an accidental match is negligible.
  (define-row-property (47 "util random honors --length and --alphabet") (ws)
    ((size (cl-weave:gen-integer :min 16 :max 64))
     (alphabet-name (cl-weave:gen-member (mapcar #'car +util-random-alphabet-table+))))
    (let* ((alphabet (cdr (assoc alphabet-name +util-random-alphabet-table+ :test #'string=)))
           (first (util-random-string ws size alphabet-name))
           (second (util-random-string ws size alphabet-name)))
      (expect (length first) :to-be size)
      (expect (every (lambda (character) (find character alphabet)) first) :to-be t)
      (expect (equal first second) :to-be nil))))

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

;; The power budget is checked before EXPT: 2**65537 exceeds 65536 bits and is
;; refused as input.syntax-error, while 2**65535 (exactly at the budget) is accepted.
(define-row-case (46 "util calc's power result budget" :foreign ("bc")) (ws)
  (expect (jget (aitools-envelope (aitools ws '("util" "calc" "2**65537"))) "error" "code")
          :to-equal "input.syntax-error")
  (util-check-bc ws "2**65535" "2^65535"))

;; A shape check, not a value comparison: both commands return 32 hex
;; characters, but the values are independent random draws.
(define-row-case (47 "openssl rand -hex 16's shape is util random --length 32 --alphabet hex"
                     :foreign ("openssl")) (ws)
  (expect (util-hex-string-p (jget (run-ok ws '("util" "random" "--length" "32" "--alphabet" "hex")) "values" 0) 32)
          :to-be t)
  (expect (util-hex-string-p (trimmed (oracle ws '("openssl") "openssl rand -hex 16" nil)) 32)
          :to-be t))

;; `util uuid` takes no input, so the assertion is the shape of the one value
;; it returns; `util random`'s --length and --alphabet are generated above.
(define-row-case (47 "uuidgen's format is util uuid's" :foreign ("uuidgen")) (ws)
  (expect (uuid-shape (jget (run-ok ws '("util" "uuid")) "values" 0))
          :to-equal (uuid-shape (oracle ws '("uuidgen") "uuidgen" nil))))
