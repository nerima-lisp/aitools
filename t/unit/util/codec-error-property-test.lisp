(in-package #:aitools.util.test)

(defun complete-base64-prefix (raw)
  (subseq raw 0 (* 4 (floor (length raw) 4))))

(defun assert-codec-error (scheme prefix suffix offset reason)
  (expect (decode-text scheme (string-bytes (concatenate 'string prefix suffix))
                       :on-decoded (constantly :decoded) :on-invalid #'list)
          :to-equal (list (+ (length prefix) offset) reason)))

(describe "aitools.util.domain generated codec error offsets"
  (it-property "reports a truncated base64 group after complete groups"
      ((raw (cl-weave:gen-string :min-length 0 :max-length 32
                                 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
       (digit (cl-weave:gen-character
               :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")))
    (let ((prefix (complete-base64-prefix raw)))
      (assert-codec-error "base64" prefix (string digit) 1 "truncated base64 group")))

  (it-property "reports truncated base64 padding after complete groups"
      ((raw (cl-weave:gen-string :min-length 0 :max-length 32
                                 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
       (digits (cl-weave:gen-string :min-length 2 :max-length 2
                                    :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")))
    (let ((prefix (complete-base64-prefix raw)))
      (assert-codec-error "base64" prefix (concatenate 'string digits "=") 3
                          "truncated base64 padding")))
  (it-property "reports the third base64 padding character after complete groups"
      ((raw (cl-weave:gen-string :min-length 0 :max-length 32
                                 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
       (digits (cl-weave:gen-string :min-length 2 :max-length 2
                                    :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")))
    (let ((prefix (complete-base64-prefix raw)))
      (assert-codec-error "base64" prefix (concatenate 'string digits "===") 4
                          "misplaced '=' padding")))

  (it-property "reports excess base64 padding after complete groups"
      ((raw (cl-weave:gen-string :min-length 0 :max-length 32
                                 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
       (digits (cl-weave:gen-string :min-length 3 :max-length 3
                                    :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")))
    (let ((prefix (complete-base64-prefix raw)))
      (assert-codec-error "base64" prefix (concatenate 'string digits "==") 5
                          "excess base64 padding")))

  (it-property "reports base64 data after padding after complete groups"
      ((raw (cl-weave:gen-string :min-length 0 :max-length 32
                                 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
       (digits (cl-weave:gen-string :min-length 3 :max-length 3
                                    :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
       (digit (cl-weave:gen-character
               :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")))
    (let ((prefix (complete-base64-prefix raw)))
      (assert-codec-error "base64" prefix (concatenate 'string digits "=" (string digit)) 4
                          "data after '=' padding")))

  (it-property "reports misplaced base64 padding after complete groups"
      ((raw (cl-weave:gen-string :min-length 0 :max-length 32
                                 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")))
    (let ((prefix (complete-base64-prefix raw)))
      (assert-codec-error "base64" prefix "=" 0 "misplaced '=' padding")))

  (it-property "reports an invalid hex digit after a generated high nibble"
      ((raw (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "0123456789abcdefABCDEF"))
       (digit (cl-weave:gen-character :alphabet "0123456789abcdefABCDEF"))
       (invalid (cl-weave:gen-character :alphabet "gh!?")))
    (let ((prefix (subseq raw 0 (* 2 (floor (length raw) 2)))))
      (assert-codec-error "hex" prefix (coerce (list digit invalid) 'string) 1 "byte is not a hex digit")))

  (it-property "reports the end of an odd hex digit sequence"
      ((raw (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "0123456789abcdefABCDEF"))
       (digits (cl-weave:gen-string :min-length 1 :max-length 9 :alphabet "0123456789abcdefABCDEF")))
    (let* ((prefix (subseq raw 0 (* 2 (floor (length raw) 2))))
           (length (if (oddp (length digits)) (length digits) (1- (length digits))))
           (suffix (subseq digits 0 length)))
      (assert-codec-error "hex" prefix suffix length "odd number of hex digits")))

  (it-property "reports an incomplete URL escape at its percent sign"
      ((prefix (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "abcXYZ09-._~"))
       (digit (cl-weave:gen-character :alphabet "0123456789abcdefABCDEF")))
    (assert-codec-error "url" prefix (concatenate 'string "%" (string digit)) 0
                        "'%' is not followed by two hex digits")))
