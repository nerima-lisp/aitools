;;;;
;;;; `util` CLI integration coverage spans dispatch, effects, output envelopes,
;;;; exit status, and standard input redirected from a file.
(in-package #:cl-user)

(defpackage #:aitools.integration.util-cli-test
  (:use #:cl)
  (:shadowing-import-from #:cl-weave #:describe)
  (:import-from #:cl-weave #:it #:expect))

(in-package #:aitools.integration.util-cli-test)

(defun run-util-command (&rest arguments)
  (aitools.test.support:run-aitools (uiop:native-namestring (uiop:getcwd)) arguments))

(describe "aitools util decode --to"
  (cl-weave:it-property "journals and undoes decoded files at generated paths"
      ((name (cl-weave:gen-string :min-length 1 :max-length 20
                                  :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (aitools.test.support:with-workspace (root workspace-state)
      (declare (ignore workspace-state))
      (let* ((relative (concatenate (quote string) name ".bin"))
             (out (concatenate (quote string) root "/" relative)))
        (multiple-value-bind (code envelope stream)
            (aitools.test.support:run-aitools
             root (list "util" "decode" "base64" "--content" "AP8B/g==" "--to" out))
          (expect (list code stream) :to-equal (list 0 :stdout))
          (expect (aitools.test.support:envelope-value envelope "bytes") :to-be 4)
          (expect (aitools.test.support:envelope-value envelope "output") :to-be nil)
          (let ((change (aref (aitools.test.support:envelope-value envelope "changes") 0)))
            (expect (aitools.test.support:envelope-value change "path") :to-equal relative)
            (expect (aitools.test.support:envelope-value change "action") :to-equal "created"))
          (expect (coerce (aitools.test.support:read-bytes out) (quote list))
                  :to-equal (list 0 255 1 254))
          (let ((op (aitools.test.support:envelope-value envelope "op_id")))
            (expect (stringp op) :to-be t)
            (multiple-value-bind (history-code history)
                (aitools.test.support:run-aitools root (list "history"))
              (expect history-code :to-be 0)
              (expect (aitools.test.support:envelope-value
                       (aref (aitools.test.support:envelope-value history "items") 0) "op_id")
                      :to-equal op))
            (expect (aitools.test.support:run-aitools root (list "undo" op)) :to-be 0)
            (expect (probe-file out) :to-be nil))))))

  (cl-weave:it-property "refuses existing targets without changing their contents"
      ((content (cl-weave:gen-string :min-length 0 :max-length 32
                                     :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (aitools.test.support:with-workspace (root workspace-state)
      (declare (ignore workspace-state))
      (let ((out (concatenate (quote string) root "/out.txt")))
        (with-open-file (stream out :direction :output) (write-string content stream))
        (multiple-value-bind (code envelope stream)
            (aitools.test.support:run-aitools
             root (list "util" "decode" "hex" "--content" "6869" "--to" out))
          (expect (list code stream) :to-equal (list 1 :stderr))
          (expect (aitools.test.support:envelope-value envelope "error" "code")
                  :to-equal "refusal.exists")
          (expect (plusp (length (aitools.test.support:envelope-value envelope "error" "repairs")))
                  :to-be t))
        (expect (coerce (aitools.test.support:read-bytes out) (quote list))
                :to-equal (map (quote list) (function char-code) content)))))
  (cl-weave:it-property "writes decoded bytes at generated paths below mktemp"
      ((name (cl-weave:gen-string :min-length 1 :max-length 20
                                  :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (aitools.test.support:with-workspace (root workspace-state)
      (declare (ignore workspace-state))
      (multiple-value-bind (tmp-code tmp-envelope tmp-stream)
          (aitools.test.support:run-aitools root (list "mktemp" "--dir"))
        (expect (list tmp-code tmp-stream) :to-equal (list 0 :stdout))
        (let ((out (concatenate (quote string)
                                (aitools.test.support:envelope-value tmp-envelope "path")
                                "/" name ".bin")))
          (multiple-value-bind (code envelope stream)
              (aitools.test.support:run-aitools
               root (list "util" "decode" "base64" "--content" "AP8B/g==" "--to" out))
            (expect (list code stream) :to-equal (list 0 :stdout))
            (expect (aitools.test.support:envelope-value envelope "bytes") :to-be 4)
            (expect (coerce (aitools.test.support:read-bytes out) (quote list))
                    :to-equal (list 0 255 1 254)))))))

  (cl-weave:it-property "dry-run writes nothing and transactions commit decoded content"
      ((content (cl-weave:gen-string :min-length 1 :max-length 32
                                     :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (aitools.test.support:with-workspace (root workspace-state)
      (declare (ignore workspace-state))
      (let* ((out (concatenate (quote string) root "/sub/hi.txt"))
             (hex (coerce (loop for char across content
                                for byte = (char-code char)
                                append (list (char "0123456789abcdef" (ash byte -4))
                                             (char "0123456789abcdef" (logand byte 15))))
                          (quote string))))
        (multiple-value-bind (code envelope)
            (aitools.test.support:run-aitools
             root (list "util" "decode" "hex" "--content" hex "--to" out "--dry-run"))
          (expect code :to-be 0)
          (expect (aitools.test.support:envelope-value envelope "dry_run") :to-be t)
          (expect (aitools.test.support:envelope-value envelope "op_id") :to-be nil))
        (expect (probe-file out) :to-be nil)
        (let ((tx (aitools.test.support:envelope-value
                   (nth-value 1 (aitools.test.support:run-aitools root (list "tx" "begin"))) "tx")))
          (multiple-value-bind (code envelope)
              (aitools.test.support:run-aitools
               root (list "util" "decode" "hex" "--content" hex "--to" out "--tx" tx))
            (expect code :to-be 0)
            (expect (aitools.test.support:envelope-value envelope "tx") :to-equal tx)
            (expect (aitools.test.support:envelope-value envelope "tx_op") :to-be 1))
          (expect (probe-file out) :to-be nil)
          (expect (aitools.test.support:run-aitools root (list "tx" "commit" tx)) :to-be 0)
          (expect (coerce (aitools.test.support:read-bytes out) (quote list))
                  :to-equal (map (quote list) (function char-code) content))))))

  (it "refuses an outside target and write-only options without --to"
    (aitools.test.support:with-workspace (root workspace-state)
      (declare (ignore workspace-state))
      (multiple-value-bind (code envelope)
          (aitools.test.support:run-aitools
           root (list "util" "decode" "hex" "--content" "6869"
                      "--to" (concatenate (quote string) root "/../escape.txt")))
        (expect code :to-be 1)
        (expect (aitools.test.support:envelope-value envelope "error" "code")
                :to-equal "refusal.outside-workspace"))
      (expect (probe-file (concatenate (quote string) root "/../escape.txt")) :to-be nil)
      (dolist (options (list (list "--dry-run") (list "--tx" "example")))
        (multiple-value-bind (code envelope)
            (aitools.test.support:run-aitools
             root (append (list "util" "decode" "hex" "--content" "6869") options))
          (expect code :to-be 1)
          (expect (aitools.test.support:envelope-value envelope "error" "code")
                  :to-equal "argument.invalid"))))))

(defun reader-outcome (reader &rest arguments)
  (multiple-value-bind (status result)
      (apply reader arguments)
    (case status
      (:octets (list status (coerce result (quote list))))
      (:failure (list status (stringp result)))
      (otherwise (list status)))))

(describe "aitools util production input readers"
  (cl-weave:it-property "read file and standard input octets at their supplied limit"
      ((bytes (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 255)
                                  :min-length 0 :max-length 64)))
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((file (uiop:native-namestring (merge-pathnames "in.bin" directory)))
             (file-reader (function aitools.util.infrastructure::read-file-octets))
             (stdin-reader (function aitools.util.infrastructure::read-stdin-octets))
             (size (length bytes)))
         (aitools.test.support:write-bytes file
           (coerce bytes (quote (vector (unsigned-byte 8)))))
         (expect (reader-outcome file-reader file size) :to-equal (list :octets bytes))
         (aitools.test.support:with-stdin-from (file)
           (expect (reader-outcome stdin-reader size) :to-equal (list :octets bytes)))
         (when (plusp size)
           (expect (reader-outcome file-reader file (1- size)) :to-equal (list :too-large))
           (aitools.test.support:with-stdin-from (file)
             (expect (reader-outcome stdin-reader (1- size)) :to-equal (list :too-large))))))
     :prefix "aitools-process"))
  (it "reports missing files and unreadable file and standard input"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((file-reader (function aitools.util.infrastructure::read-file-octets))
             (stdin-reader (function aitools.util.infrastructure::read-stdin-octets)))
         (expect (reader-outcome file-reader
                  (uiop:native-namestring (merge-pathnames "none" directory)) 3)
                 :to-equal (list :missing))
         (expect (reader-outcome file-reader (uiop:native-namestring directory) 3)
                 :to-equal (list :failure t))
         (aitools.test.support:with-stdin-from ((uiop:native-namestring directory))
           (expect (reader-outcome stdin-reader 3) :to-equal (list :failure t)))))
     :prefix "aitools-process")))

(describe "aitools util --stdin and redact through dispatch"
  (cl-weave:it-property "encodes and evaluates generated text read from standard input"
      ((number (cl-weave:gen-integer :min 0 :max 10000)))
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let* ((file (uiop:native-namestring (merge-pathnames "in.txt" directory)))
              (content (format nil "~D * 7~%" number))
              (bytes (map (quote list) (function char-code) content))
              (hex (coerce (loop for byte in bytes
                                 append (list (char "0123456789abcdef" (ash byte -4))
                                              (char "0123456789abcdef" (logand byte 15))))
                           (quote string))))
         (aitools.test.support:write-bytes file
           (coerce bytes (quote (vector (unsigned-byte 8)))))
         (aitools.test.support:with-stdin-from (file)
           (expect (aitools.test.support:envelope-value
                    (nth-value 1 (run-util-command "util" "calc" "--stdin")) "result")
                   :to-equal (write-to-string (* number 7))))
         (aitools.test.support:with-stdin-from (file)
           (expect (aitools.test.support:envelope-value
                    (nth-value 1 (run-util-command "util" "encode" "hex" "--stdin")) "output")
                   :to-equal hex))))
     :prefix "aitools-process"))

  (cl-weave:it-property "masks secrets while preserving surrounding generated text"
      ((prefix (cl-weave:gen-string :min-length 0 :max-length 20
                                    :alphabet "abcdefghijklmnopqrstuvwxyz"))
       (secret (cl-weave:gen-string :min-length 7 :max-length 20
                                    :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((leading (if (zerop (length prefix)) "" (concatenate (quote string) prefix " ")))
           (input (concatenate (quote string) leading "password=" secret))
           (expected (concatenate (quote string) leading "password=" "[REDACTED" "_SECRET]")))
      (multiple-value-bind (code envelope) (run-util-command "util" "redact" "--content" input)
        (expect code :to-be 0)
        (expect (aitools.test.support:envelope-value envelope "text") :to-equal expected)
        (expect (aitools.test.support:envelope-value envelope "redactions") :to-be 1)))))

(describe "aitools util bounded file reader"
  (it "enforces limits on both sides of the 64 KiB chunk boundary"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((file (uiop:native-namestring (merge-pathnames "large.bin" directory)))
             (reader (function aitools.util.infrastructure::read-file-octets)))
         (loop for size from 65535 to 65537
               for contents = (make-array size :element-type (quote (unsigned-byte 8))
                                               :initial-element #xa5)
               do (aitools.test.support:write-bytes file contents)
                  (multiple-value-bind (status octets) (funcall reader file size)
                    (expect status :to-be :octets)
                    (expect octets :to-equalp contents))
                  (expect (reader-outcome reader file (1- size))
                          :to-equal (list :too-large)))))
     :prefix "aitools-process")))
