;;;; Inputs that once left a key line unmasked. Every key here is made up.
(in-package #:aitools.protocol.test)

(defun expect-pem-masked (lines indices)
  "Each entry point masks the whole of the lines INDICES of LINES."
  (dolist (entry (pem-entries))
    (let ((shown (coerce (funcall entry lines) 'list)))
      (expect (loop for index in indices collect (nth index shown))
              :to-equal (make-list (length indices) :initial-element "[REDACTED_SECRET]")))))

(describe "aitools.protocol.domain PEM lines an entry point used to leave"
  (it "masks a short line after a diff hunk header in an unclosed block"
    (expect-pem-masked (list *pem-begin* *made-up-body* "@@ -5 +5 @@" "Qx9=") '(3)))

  (it "masks a short line before a long one, with only the END line"
    (expect-pem-masked (list "abcd" *made-up-body* *pem-end*) '(0 1)))

  (it "masks a short line with a sign character, with only the END line"
    (expect-pem-masked (list "Qx9=" *pem-end*) '(0)))

  (it "masks a body on the BEGIN line inside an open block"
    (dolist (entry (pem-entries))
      (let ((shown (coerce (funcall entry (list *pem-begin* *made-up-body* (format nil "~A Zm9v=" *pem-begin*))) 'list)))
        (expect (nth 2 shown) :to-equal "[REDACTED_SECRET]"))))

  (it "takes a signed line with an escape as evidence before an END line"
    (expect-pem-masked (list "+Zm9vYmFyMTIzNDU\\n" *pem-end*) '(0)))

  (it "keeps the state of a block across an empty line"
    (expect-pem-masked (list *pem-begin* *made-up-body* "" "-Qx9=") '(3)))

  (it "keeps the state of a block across a quoted BEGIN constant inside it"
    (expect-pem-masked (list *pem-begin* *made-up-body* (format nil "x = \"AAAA\" + \"~A\"" *pem-begin*) "-Qx9=")
                       '(3)))

  (it "masks a header line that holds held-back text inside a block"
    (expect (redact-secret-sequence (list *pem-begin* "k: \"utf8\""))
            :to-equal '("[REDACTED_SECRET]" "[REDACTED_SECRET]"))))
