(in-package #:aitools.inspect.test)

(defun %run-contexts (&rest chunks)
  "A list of (TEXT CONTEXT) for each run of four or more characters in CHUNKS,
octet vectors that follow each other."
  (let* ((found '()) (scan nil) (base 0) (carry (%octets-of)))
    (setf scan (make-strings-scan
                :emit (lambda (offset text cut-offset)
                        (declare (ignore offset cut-offset))
                        (push (list text (strings-scan-context scan)) found)
                        nil)))
    (loop for (chunk . more) on chunks
          for octets = (%octets-of carry chunk)
          for consumed = (scan-strings-chunk scan octets base :final (null more))
          do (setf carry (subseq octets consumed))
             (incf base consumed))
    (nreverse found)))

(describe "the text before a run of read --as strings"
  (it "decodes what stands before each run on the same line"
    (expect (%run-contexts (%octets-of "key=　value" '(#x83) "Atail" '(10) "next"))
            :to-equal (list '("key=" "") '("value" "key=　")
                            (list "Atail" (format nil "key=　value~C" (code-char #xFFFD)))
                            '("next" ""))))
  (it "looks back into earlier chunks, however they cut the text"
    (let ((octets (%octets-of "key=　value" '(#x83) "Atail and more")))
      (loop with whole = (%run-contexts octets)
            for first from 0 to (length octets)
            do (loop for second from first to (length octets)
                     do (expect (list first second
                                      (%run-contexts (subseq octets 0 first)
                                                     (subseq octets first second)
                                                     (subseq octets second)))
                                :to-equal (list first second whole))))))
  (it "looks back 64 octets and starts at a whole character"
    (flet ((context (&rest parts)
             (second (second (%run-contexts (apply #'%octets-of (append parts '((#xFF) "tail"))))))))
      (let ((unknown (string (code-char #xFFFD))))
        (expect (context (make-string 70 :initial-element #\x))
                :to-equal (concatenate 'string (make-string 63 :initial-element #\x) unknown))
        (expect (context "鍵" (make-string 62 :initial-element #\x))
                :to-equal (concatenate 'string (make-string 62 :initial-element #\x) unknown))
        (expect (context "long" (make-list 70 :initial-element #x80))
                :to-equal (make-string 61 :initial-element (char unknown 0)))))))
