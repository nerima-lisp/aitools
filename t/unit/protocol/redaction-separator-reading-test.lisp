(in-package #:aitools.protocol.test)

;;; The separator reading and the text before a string. The helpers and the
;;; made-up secrets are those of redaction-separators-test.lisp.

(defun %all-token-spans (text)
  (aitools.protocol.domain::%merge-spans
   (aitools.protocol.domain::%extra-token-spans (coerce text 'simple-string) (%token-spans text))))

(defun %token-spans-without-readings (text)
  "The merged spans of TEXT when only ASCII separators and boundaries count."
  (cl-weave:with-mocked-functions
      (((symbol-function 'aitools.protocol.domain::%separator-reading) (constantly nil))
       ((symbol-function 'aitools.protocol.domain::%garbled-text-p) (constantly nil)))
    (%all-token-spans text)))

(defun %readings-only-add-spans-p (text reader)
  "True when with READER as the separator reading all that is masked without one still is."
  (let ((before (%token-spans-without-readings text)))
    (cl-weave:with-mocked-functions
        (((symbol-function 'aitools.protocol.domain::%assigned-value-span) reader))
      (%spans-cover-p (%all-token-spans text) before))))

(defun %reading-keeps-length-p (text reader)
  (let ((reading (funcall reader (coerce text 'simple-string))))
    (or (null reading) (= (length reading) (length text)))))

(describe "aitools.protocol.domain separator characters"
  (it "names the ASCII separator of a single character only"
    (let ((separator (symbol-function 'aitools.protocol.domain:separator-character)))
      (loop for (texts expected) in (list (list *wide-colons* #\:) (list *wide-equals* #\=)
                                          (list *wide-spaces* #\Space)
                                          (list (list "x" ":" (%codes #x81) (%codes #xFFFD)) nil))
            do (dolist (text texts)
                 (expect (list text (funcall separator (char text 0)))
                         :to-equal (list text expected)))))))

(describe "aitools.protocol.domain text before a string"
  (it "masks the part of a secret that lies in the string and counts it"
    (expect (multiple-value-list
             (redact-secret-sequence '("CANARYPAYLOAD123456 end" "plain") '("password=　" "password=")))
            :to-equal '(("[REDACTED_SECRET] end" "[REDACTED_SECRET]") 2)))
  (it "leaves alone a string whose secret lies in the text before it"
    (expect (multiple-value-list
             (redact-secret-sequence '("plain text" "[REDACTED_SECRET] end")
                                     '("password=CANARYPAYLOAD123456 " "password=")))
            :to-equal '(("plain text" "[REDACTED_SECRET] end") 0))))

(describe "aitools.protocol.domain values inside values"
  (it-each (("password=token=x end" "password=[REDACTED_SECRET] end")
            ("password=token=x" "password=[REDACTED_SECRET]")
            ("password：token：x、y　end" "password：[REDACTED_SECRET]　end")
            ("password=token=\"x y\" end" "password=[REDACTED_SECRET]\" end")
            ("password=\"token=x\"more end" "password=\"[REDACTED_SECRET] end"))
      "masks ~A as one value" (text masked)
    (expect (multiple-value-list (redact-secrets text)) :to-equal (list masked 1)))
  (it-each (("token：x、") ("token:x,"))
      "looks for the end of the value once in a line of ~A" (piece)
    (let ((calls 0) (bounds #'aitools.protocol.domain::%assignment-value-bounds))
      (cl-weave:with-mocked-functions
          (((symbol-function 'aitools.protocol.domain::%assignment-value-bounds)
            (lambda (text index)
              (incf calls)
              (funcall bounds text index))))
        (redact-secrets (format nil "~{~A~}" (loop repeat 100 collect piece))))
      (expect calls :to-be 1))))

(describe "aitools.protocol.domain separator reading properties"
  (aitools.test.support:with-reached-classes ((reach :masked-by-reading))
    (cl-weave:it-property
        "a separator reading keeps the length, only adds masks, and a second pass changes nothing"
        ((pieces (cl-weave:gen-vector
                  (cl-weave:gen-member
                   (append (list " " "\"" "'" "=" ":" "x" "A" "鍵" "　" "4b825dc642cb6eb9a060e54bf8d69288fbee4904")
                           *garbled-signs* *garbled-spaces* *garbled-katakana*
                           *wide-colons* *wide-equals*
                           (loop repeat 6
                                 append (list "password" "Bearer" "Authorization: Basic" *separator-value*
                                              (second (first *boundary-secrets*))))))
                  :min-length 1 :max-length 10)))
      (let* ((text (format nil "~{~A~}" (coerce pieces 'list)))
             (before (%token-spans-without-readings text))
             (after (%all-token-spans text)))
        (unless (equal before after) (reach '(:masked-by-reading)))
        (expect (list text (%reading-keeps-length-p
                            text #'aitools.protocol.domain::%separator-reading))
                :to-equal (list text t))
        (expect (list text (%spans-cover-p after before)) :to-equal (list text t))
        (%expect-unmasked (redact-secrets text)))))
  (it "a separator reading keeps the length, only adds masks, and a second pass changes nothing broken reading drops a character"
    (let* ((reader (function aitools.protocol.domain::%separator-reading))
           (broken (lambda (text) (subseq (funcall reader text) 1)))
           (text "password：値"))
      (expect (%reading-keeps-length-p text reader) :to-be t)
      (expect (%reading-keeps-length-p text broken) :to-be-falsy)))
  (it "a separator reading keeps the length, only adds masks, and a second pass changes nothing broken reading replaces the text"
    (let* ((text "password=x　y")
           (bounds (function aitools.protocol.domain::%assigned-value-span))
           (broken (lambda (text reading garbled-p index known)
                     (declare (ignore garbled-p))
                     (funcall bounds (or reading text) nil (constantly nil) index known))))
      (expect (%readings-only-add-spans-p text bounds) :to-be t)
      (expect (%readings-only-add-spans-p text broken) :to-be-falsy)))
  (it "a separator reading keeps the length, only adds masks, and a second pass changes nothing broken marker is a second secret"
    (let* ((text "password：CANARYPAYLOAD123456 end")
           (marker-p (function aitools.protocol.domain::%marker-at-p))
           (broken (constantly nil)))
      (expect (%second-pass-changes-nothing-p text marker-p) :to-be t)
      (expect (%second-pass-changes-nothing-p text broken) :to-be-falsy))))
