(in-package #:aitools.util.test)

(describe "aitools.util.application codec secret redaction"
  (it "masks encoded output when the source contains a secret"
    (let* ((secret (concatenate 'string "AK" "IA" (make-string 16 :initial-element #\A)))
           (fields (nth-value 1 (run-flow #'util-encode-flow (test-boundaries)
                                          "hex" (request :content secret)))))
      (expect (field fields "output") :to-equal "[REDACTED_SECRET]")
      (expect (field fields "redactions") :to-be 1)))

  (it "keeps base64 output for ordinary input"
    (let ((fields (nth-value 1 (run-flow #'util-encode-flow (test-boundaries)
                                         "base64" (request :content "hi")))))
      (expect (field fields "output") :to-equal "aGk=")
      (expect (field fields "redactions") :to-be nil))))

(describe "aitools.util.infrastructure read-file-octets boundary errors"
  (it "reports a directory as a failure"
    (aitools.test.support:call-with-workspace
     (lambda (root state)
       (declare (ignore state))
       (let ((directory (concatenate 'string root "/dir")))
         (sb-posix:mkdir directory #o755)
         (multiple-value-bind (kind detail)
             (aitools.util.infrastructure::read-file-octets directory 10)
           (expect kind :to-be :failure)
           (expect (search "not a regular file" detail) :to-be-truthy))))))

  (it "reports a symlink loop as a failure"
    (aitools.test.support:call-with-workspace
     (lambda (root state)
       (declare (ignore state))
       (let ((first (concatenate 'string root "/a"))
             (second (concatenate 'string root "/b")))
         (sb-posix:symlink "b" first)
         (sb-posix:symlink "a" second)
         (multiple-value-bind (kind detail)
             (aitools.util.infrastructure::read-file-octets first 10)
           (expect kind :to-be :failure)
           (expect (stringp detail) :to-be t))))))

  (it "returns missing for an absent path and for a path below a file"
    (aitools.test.support:call-with-workspace
     (lambda (root state)
       (declare (ignore state))
       (with-open-file (out (concatenate 'string root "/file")
                            :direction :output)
         (write-string "x" out))
       (multiple-value-bind (kind detail)
           (aitools.util.infrastructure::read-file-octets
            (concatenate 'string root "/absent") 10)
         (expect kind :to-be :missing)
         (expect detail :to-be nil))
       (multiple-value-bind (kind detail)
           (aitools.util.infrastructure::read-file-octets
            (concatenate 'string root "/file/child") 10)
         (expect kind :to-be :missing)
         (expect detail :to-be nil))))))
