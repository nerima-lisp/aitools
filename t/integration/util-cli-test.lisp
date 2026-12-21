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
  (progn
    (flet ((decode-undo-p (name parent undo)
             (aitools.test.support:with-workspace (root workspace-state)
               (declare (ignore workspace-state))
               (let* ((relative (concatenate 'string parent name ".bin"))
                      (out (concatenate 'string root "/" relative)))
                 (ensure-directories-exist out)
                 (multiple-value-bind (code envelope stream)
                     (aitools.test.support:run-aitools root (list "util" "decode" "base64" "--content" "AP8B/g==" "--to" out))
                   (let ((change (and (= code 0) (aref (aitools.test.support:envelope-value envelope "changes") 0)))
                         (op (aitools.test.support:envelope-value envelope "op_id")))
                     (and (= code 0) (eq stream :stdout)
                          (eql (aitools.test.support:envelope-value envelope "bytes") 4)
                          (null (aitools.test.support:envelope-value envelope "output"))
                          (equal (aitools.test.support:envelope-value change "path") relative)
                          (equal (aitools.test.support:envelope-value change "action") "created")
                          (equal (coerce (aitools.test.support:read-bytes out) 'list) (list 0 255 1 254))
                          (stringp op)
                          (multiple-value-bind (history-code history) (aitools.test.support:run-aitools root (list "history"))
                            (and (= history-code 0)
                                 (equal (aitools.test.support:envelope-value
                                         (aref (aitools.test.support:envelope-value history "items") 0) "op_id") op)))
                          (= (funcall undo root op) 0) (null (probe-file out)))))))))
      (cl-weave:it-property "journals and undoes decoded files at generated paths"
          ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyz  日本"))
           (parent (cl-weave:gen-member '("" "sub dir/" "日本/"))))
        (expect (decode-undo-p name parent (lambda (root op) (aitools.test.support:run-aitools root (list "undo" op))))
                :to-be-truthy))
      (it "journals and undoes decoded files at generated paths broken skips undo"
        (let ((broken (decode-undo-p "out" ""
                        (lambda (root op) (declare (ignore op)) (aitools.test.support:run-aitools root (list "history"))))))
          (expect broken :to-be-falsy)))))

  (progn
    (flet ((existing-target-p (content after)
             (aitools.test.support:with-workspace (root workspace-state)
               (declare (ignore workspace-state))
               (let ((out (concatenate 'string root "/out.txt")))
                 (with-open-file (stream out :direction :output) (write-string content stream))
                 (multiple-value-bind (code envelope stream)
                     (aitools.test.support:run-aitools root (list "util" "decode" "hex" "--content" "6869" "--to" out))
                   (and (= code 1) (eq stream :stderr)
                        (equal (aitools.test.support:envelope-value envelope "error" "code") "refusal.exists")
                        (plusp (length (aitools.test.support:envelope-value envelope "error" "repairs")))
                        (equal (funcall after (coerce (aitools.test.support:read-bytes out) 'list))
                               (map 'list #'char-code content))))))))
      (cl-weave:it-property "refuses existing targets without changing their contents"
          ((content (cl-weave:gen-string :min-length 0 :max-length 32 :alphabet "abcdefghijklmnopqrstuvwxyz")))
        (expect (existing-target-p content #'identity) :to-be-truthy))
      (it "refuses existing targets without changing their contents broken overwrites target"
        (let ((broken (existing-target-p "old" (lambda (bytes) (cons 104 (cdr bytes))))))
          (expect broken :to-be-falsy)))))
  (progn
    (flet ((temporary-decode-p (name parent alter)
             (aitools.test.support:with-workspace (root workspace-state)
               (declare (ignore workspace-state))
               (multiple-value-bind (tmp-code tmp-envelope tmp-stream)
                   (aitools.test.support:run-aitools root (list "mktemp" "--dir"))
                 (let ((out (concatenate 'string (aitools.test.support:envelope-value tmp-envelope "path")
                                         "/" parent name ".bin")))
                   (ensure-directories-exist out)
                   (multiple-value-bind (code envelope stream)
                       (aitools.test.support:run-aitools root (list "util" "decode" "base64" "--content" "AP8B/g==" "--to" out))
                     (and (= tmp-code 0) (eq tmp-stream :stdout) (= code 0) (eq stream :stdout)
                          (eql (aitools.test.support:envelope-value envelope "bytes") 4)
                          (equal (funcall alter (coerce (aitools.test.support:read-bytes out) 'list))
                                 (list 0 255 1 254)))))))))
      (cl-weave:it-property "writes decoded bytes at generated paths below mktemp"
          ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyz  日本"))
           (parent (cl-weave:gen-member '("" "sub dir/" "日本/"))))
        (expect (temporary-decode-p name parent #'identity) :to-be-truthy))
      (it "writes decoded bytes at generated paths below mktemp broken drops a decoded byte"
        (let ((broken (temporary-decode-p "out" "" #'butlast)))
          (expect broken :to-be-falsy)))))

  (progn
    (flet ((dry-transaction-p (content dry-run)
             (aitools.test.support:with-workspace (root workspace-state)
               (declare (ignore workspace-state))
               (let* ((out (concatenate 'string root "/sub/hi.txt"))
                      (hex (aitools.util.test::hex-oracle (map 'list #'char-code content))))
                 (multiple-value-bind (code envelope)
                     (funcall dry-run root (list "util" "decode" "hex" "--content" hex "--to" out "--dry-run"))
                   (and (= code 0) (eq (aitools.test.support:envelope-value envelope "dry_run") t)
                        (null (aitools.test.support:envelope-value envelope "op_id")) (null (probe-file out))
                        (let ((tx (aitools.test.support:envelope-value
                                   (nth-value 1 (aitools.test.support:run-aitools root (list "tx" "begin"))) "tx")))
                          (multiple-value-bind (tx-code tx-envelope)
                              (aitools.test.support:run-aitools root (list "util" "decode" "hex" "--content" hex "--to" out "--tx" tx))
                            (and (= tx-code 0) (equal (aitools.test.support:envelope-value tx-envelope "tx") tx)
                                 (eql (aitools.test.support:envelope-value tx-envelope "tx_op") 1)
                                 (null (probe-file out))
                                 (= (aitools.test.support:run-aitools root (list "tx" "commit" tx)) 0)
                                 (equal (coerce (aitools.test.support:read-bytes out) 'list)
                                        (map 'list #'char-code content)))))))))))
      (cl-weave:it-property "dry-run writes nothing and transactions commit decoded content"
          ((content (cl-weave:gen-string :min-length 1 :max-length 32 :alphabet "abcdefghijklmnopqrstuvwxyz")))
        (expect (dry-transaction-p content #'aitools.test.support:run-aitools) :to-be-truthy))
      (it "dry-run writes nothing and transactions commit decoded content broken ignores dry-run"
        (let ((broken (dry-transaction-p "hi"
                        (lambda (root arguments)
                          (aitools.test.support:run-aitools root (remove "--dry-run" arguments :test #'string=))))))
          (expect broken :to-be-falsy)))))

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
  (progn
    (flet ((read-limits-p (bytes read-file)
             (aitools.test.support:call-with-temporary-directory
              (lambda (directory)
                (let ((file (uiop:native-namestring (merge-pathnames "in.bin" directory)))
                      (file-reader #'aitools.util.infrastructure::read-file-octets)
                      (stdin-reader #'aitools.text.infrastructure:read-stdin-octets)
                      (size (length bytes)))
                  (aitools.test.support:write-bytes file (coerce bytes '(vector (unsigned-byte 8))))
                  (and (equal (funcall read-file file-reader file size) (list :octets bytes))
                       (aitools.test.support:with-stdin-from (file)
                         (equal (reader-outcome stdin-reader size) (list :octets bytes)))
                       (or (zerop size)
                           (and (equal (reader-outcome file-reader file (1- size)) (list :too-large))
                                (aitools.test.support:with-stdin-from (file)
                                  (equal (reader-outcome stdin-reader (1- size)) (list :too-large))))))))
              :prefix "aitools-process")))
      (cl-weave:it-property "read file and standard input octets at their supplied limit"
          ((bytes (cl-weave:gen-list (cl-weave:gen-integer :min 0 :max 255) :min-length 0 :max-length 64)))
        (expect (read-limits-p bytes #'reader-outcome) :to-be-truthy))
      (it "read file and standard input octets at their supplied limit broken uses limit one byte smaller"
        (let ((broken (read-limits-p '(1 2 3) (lambda (reader file size) (reader-outcome reader file (1- size))))))
          (expect broken :to-be-falsy)))))
  (it "reports missing files and unreadable file and standard input"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((file-reader (function aitools.util.infrastructure::read-file-octets))
             (stdin-reader (function aitools.text.infrastructure:read-stdin-octets)))
         (expect (reader-outcome file-reader
                  (uiop:native-namestring (merge-pathnames "none" directory)) 3)
                 :to-equal (list :missing))
         (expect (reader-outcome file-reader (uiop:native-namestring directory) 3)
                 :to-equal (list :failure t))
         (aitools.test.support:with-stdin-from ((uiop:native-namestring directory))
           (expect (reader-outcome stdin-reader 3) :to-equal (list :failure t)))))
     :prefix "aitools-process")))

(describe "aitools util --stdin and redact through dispatch"
  (progn
    (flet ((stdin-cli-p (number calc-args)
             (aitools.test.support:call-with-temporary-directory
              (lambda (directory)
                (let* ((file (uiop:native-namestring (merge-pathnames "in.txt" directory)))
                       (content (format nil "~D * 7~%" number))
                       (bytes (map 'list #'char-code content))
                       (hex (aitools.util.test::hex-oracle bytes)))
                  (aitools.test.support:write-bytes file (coerce bytes '(vector (unsigned-byte 8))))
                  (and (aitools.test.support:with-stdin-from (file)
                         (equal (aitools.test.support:envelope-value
                                 (nth-value 1 (apply #'run-util-command (funcall calc-args))) "result")
                                (write-to-string (* number 7))))
                       (aitools.test.support:with-stdin-from (file)
                         (equal (aitools.test.support:envelope-value
                                 (nth-value 1 (run-util-command "util" "encode" "hex" "--stdin")) "output")
                                hex)))))
              :prefix "aitools-process")))
      (cl-weave:it-property "encodes and evaluates generated text read from standard input"
          ((number (cl-weave:gen-integer :min 0 :max 10000)))
        (expect (stdin-cli-p number (lambda () (list "util" "calc" "--stdin"))) :to-be-truthy))
      (it "encodes and evaluates generated text read from standard input broken omits stdin flag"
        (let ((broken (stdin-cli-p 2 (lambda () (list "util" "calc")))))
          (expect broken :to-be-falsy)))))

  (progn
    (flet ((cli-mask-p (prefix secret alter)
             (let* ((leading (if (zerop (length prefix)) "" (concatenate 'string prefix " ")))
                    (assignment (concatenate 'string "pass" "word="))
                    (input (concatenate 'string leading assignment secret))
                    (expected (concatenate 'string leading assignment "[REDACTED" "_SECRET]")))
               (multiple-value-bind (code envelope) (run-util-command "util" "redact" "--content" input)
                 (and (= code 0)
                      (equal (funcall alter (aitools.test.support:envelope-value envelope "text") input) expected)
                      (eql (aitools.test.support:envelope-value envelope "redactions") 1))))))
      (cl-weave:it-property "masks secrets while preserving surrounding generated text"
          ((prefix (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyz"))
           (secret (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
        (expect (cli-mask-p prefix secret (lambda (actual input) (declare (ignore input)) actual)) :to-be-truthy))
      (it "masks secrets while preserving surrounding generated text broken omits masking"
        (let ((broken (cli-mask-p "before" "fakevalue"
                        (lambda (actual input) (concatenate 'string (subseq actual 0 0) input)))))
          (expect broken :to-be-falsy))))))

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
