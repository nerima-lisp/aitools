;;;;
;;;; Run-command flows use the fake world.
(in-package #:aitools.process.test)

(defun run-request (&rest arguments &key (argv '("make")) &allow-other-keys)
  (apply #'aitools.process.application:make-run-request :argv argv
         (loop for (key value) on arguments by #'cddr unless (eq key :argv) append (list key value))))

(defun run-with (behavior &rest request-arguments)
  (let ((world (make-fake-world :run-behavior behavior)))
    (multiple-value-bind (kind fields)
        (run-flow #'aitools.process.application:run-command/k (make-fake-process-boundaries world)
                  (apply #'run-request request-arguments))
      (values kind fields world))))

(describe "aitools.process.application run-command/k"
  (it "reports the child's exit code as data with exit status ok"
    (multiple-value-bind (kind fields)
        (run-with (list :exited :exit-code 3 :stdout (format nil "a~%b~%") :duration-ms 12))
      (expect kind :to-be :ok)
      (expect (field fields "exit_code") :to-be 3)
      (expect (field fields "timed_out") :to-be json-kit:+json-false+)
      (expect (json-alist-value (field fields "stdout") "head") :to-equal '("a" "b"))))

  (it "reports a timeout as a successful result with timed_out true"
    (multiple-value-bind (kind fields) (run-with (list :timed-out :signal 15))
      (expect kind :to-be :ok)
      (expect (field fields "timed_out") :to-be t)
      (expect (field fields "signal") :to-be 15)
      (expect (field fields "exit_code") :to-be json-kit:+json-null+)))

  (it "passes the parsed --timeout to the runner"
    (multiple-value-bind (kind fields world) (run-with (list :exited :exit-code 0) :timeout "2s")
      (declare (ignore kind fields))
      (expect (fake-world-run-calls world) :to-equal '((("make") 2000)))))

  (it "is partial (exit 3) when --grep matches more lines than --grep-limit"
    (multiple-value-bind (kind fields)
        (run-with (list :exited :exit-code 1 :stderr (format nil "E1~%E2~%E3~%")) :grep "^E" :grep-limit 2)
      (expect kind :to-be :partial)
      (expect (json-alist-value (field fields "stderr") "total_matches") :to-be 3)))

  (it "forwards explicit input, child directory, and environment without rewriting them"
    (multiple-value-bind (kind fields world)
        (run-with (list :exited :exit-code 0) :stdin-data "" :cwd "child"
                  :env '("A=" "A=a=b"))
      (declare (ignore fields))
      (expect kind :to-be :ok)
      (expect (fake-world-run-options world) :to-equal
              '((:stdin nil :stdin-data "" :stdin-file nil :cwd "child" :env ("A=" "A=a=b"))))))

  (it "masks secrets in stderr and counts them"
    (multiple-value-bind (kind fields)
        (run-with (list :exited :exit-code 0 :stderr (format nil "auth: Bearer ~A~%" *dummy-token*)))
      (expect kind :to-be :ok)
      (expect (json-alist-value (field fields "stderr") "head") :to-equal '("auth: Bearer [REDACTED_SECRET]"))
      (expect (field fields "redactions") :to-be 1)))

  (it "rejects NUL in environment or cwd before launching without echoing the input"
    (dolist (arguments (list (list :env (list (format nil "KEY=private~Cvalue" #\Null)))
                            (list :cwd (format nil "private~Cpath" #\Null))))
      (multiple-value-bind (kind fields world)
          (apply #'run-with (list :exited :exit-code 0) arguments)
        (expect kind :to-be :error)
        (expect (field fields :code) :to-equal "argument.invalid")
        (expect (search "private" (field fields :message)) :to-be nil)
        (expect (fake-world-run-calls world) :to-equal nil))))

  (it "reports a program that cannot start as environment.unavailable with a sys tools repair"
    (multiple-value-bind (kind fields) (run-with (list :unavailable) :argv '("no-such-tool"))
      (expect kind :to-be :error)
      (expect (field fields :code) :to-equal "environment.unavailable")
      (expect (repair-commands fields) :to-equal '("aitools sys tools no-such-tool"))))

  (it "refuses --stdout-to with environment.unavailable when no workspace host is wired"
    (multiple-value-bind (kind fields world) (run-with (list :exited :exit-code 0) :stdout-to "out.txt")
      (expect kind :to-be :error)
      (expect (field fields :code) :to-equal "environment.unavailable")
      (expect (fake-world-run-calls world) :to-equal '())))

  (it-each (((:argv nil) "argument.invalid")
            ((:timeout "10") "argument.invalid")
            ((:timeout "0s") "argument.invalid")
            ((:stdin t :stdin-data "") "argument.invalid")
            ((:stdin t :stdin-file "input") "argument.invalid")
            ((:stdin-data "" :stdin-file "input") "argument.invalid")
            ((:env ("NO_SEPARATOR")) "argument.invalid")
            ((:env ("=value")) "argument.invalid")
            ((:cwd "") "argument.invalid")
            ((:grep "(") "input.syntax-error"))
      "rejects ~S with ~A before running anything"
      (arguments code)
    (multiple-value-bind (kind fields world)
        (apply #'run-with (list :exited :exit-code 0) arguments)
      (expect kind :to-be :error)
      (expect (field fields :code) :to-equal code)
      (expect (repair-commands fields) :not :to-equal nil)
      (expect (fake-world-run-calls world) :to-equal '())))

  (it "reports input.syntax-error when --grep exhausts the matcher's step budget on a line"
    (multiple-value-bind (kind fields)
        (run-with (list :exited :exit-code 0 :stdout (format nil "~Ab~%" (make-string 40 :initial-element #\a)))
                  :grep "^(a+)+\\1$")
      (expect kind :to-be :error)
      (expect (field fields :code) :to-equal "input.syntax-error")
      (expect (repair-commands fields) :to-equal '("aitools schema run")))))

;;; ------------------------------------------------------------------ bg

(describe "aitools.process.application run-request report policy"
  (it "keeps zero tail and raw terminal text when stripping is disabled"
    (let* ((ansi (format nil "~C[31mred~C[0m" (code-char 27) (code-char 27)))
           (result (multiple-value-list
                    (run-with (list :exited :exit-code 0 :stdout ansi)
                              :head 1 :tail 0 :strip-ansi nil)))
           (fields (second result)))
      (expect (first result) :to-be :ok)
      (expect (json-alist-value (field fields "stdout") "head") :to-equal (list ansi))
      (expect (json-alist-value (field fields "stdout") "tail") :to-equal nil))))

(describe "aitools.process.infrastructure borrowed binary stdin"
  (it "copies all binary bytes to the child and leaves the caller stream open"
    (aitools.test.support:call-with-temporary-directory
     (lambda (directory)
       (let ((path (merge-pathnames "stdin.bin" directory)))
         (with-open-file (output path :direction :output
                                       :element-type (quote (unsigned-byte 8)))
           (write-sequence (make-array 3 :element-type (quote (unsigned-byte 8))
                                     :initial-contents (list 65 0 255))
                           output))
         (with-open-file (*standard-input* path :direction :input
                                             :element-type (quote (unsigned-byte 8)))
           (multiple-value-bind (kind fields)
               (run-flow (function aitools.process.application:run-command/k)
                         (aitools.process.composition::make-process-dependencies)
                         (aitools.process.application:make-run-request
                          :argv (list "sh" "-c" "od -An -tx1 | tr -d '[:space:]'") :stdin t))
             (expect kind :to-be :ok)
             (expect (json-alist-value (field fields "stdout") "head")
                     :to-equal (list "4100ff")))
           (expect (open-stream-p *standard-input*) :to-be t)))))))

(describe "aitools.process.application run-request slot types"
  (it-each (((:argv 3)) ((:timeout 1)) ((:head -1)) ((:tail -1))
            ((:grep 3)) ((:grep-limit -1)) ((:strip-ansi 1))
            ((:stdout-to 3)) ((:stdin 1)) ((:stdin-data 3))
            ((:stdin-file 3)) ((:cwd 3)) ((:env 3)) ((:root 3)))
      "rejects invalid run-request fields ~S"
      (arguments)
    (signals type-error
      (apply (function aitools.process.application:make-run-request) arguments))))

(describe "aitools process non-fd binary stdin"
  (it "feeds available octets without waiting for an fd or closing the caller stream"
    (let* ((input (make-fake-binary-input
                   (make-array 3 :element-type (quote (unsigned-byte 8))
                                 :initial-contents (list 65 0 255))))
           (*standard-input* input))
      (multiple-value-bind (kind fields)
          (run-flow (function aitools.process.application:run-command/k)
                    (aitools.process.composition::make-process-dependencies)
                    (aitools.process.application:make-run-request
                     :argv (list "sh" "-c" "od -An -tx1 | tr -d '[:space:]'") :stdin t))
        (expect kind :to-be :ok)
        (expect (json-alist-value (field fields "stdout") "head")
                :to-equal (list "4100ff"))
        (expect (fake-binary-input-position input) :to-be 3)
        (expect (open-stream-p input) :to-be t)))))
