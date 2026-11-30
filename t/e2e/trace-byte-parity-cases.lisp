(in-package #:aitools.e2e.test)

(defun trace-byte-parity-compare (binary plain-ws traced-ws arguments &optional input)
  "Run ARGUMENTS in PLAIN-WS and TRACED-WS, the second with --trace, and assert
the raw output bytes agree. Returns the (PLAIN TRACED) results."
  (let* ((plain (run-process binary arguments
                             :directory (ws-path plain-ws "")
                             :environment (workspace-environment plain-ws)
                             :input (and input (octets input))))
         (traced (run-process binary (cons "--trace" arguments)
                              :directory (ws-path traced-ws "")
                              :environment (workspace-environment traced-ws)
                              :input (and input (octets input)))))
    (expect (%trace-byte-parity-same-output-p plain traced) :to-be t)
    (list plain traced)))

(defun trace-byte-parity-envelope (result)
  (json-kit:parse (utf8 (result-stdout result)) :false-value nil :null-value nil))

(defun trace-byte-parity-fixed (binary plain-ws traced-ws shape)
  "The four fixed invocation shapes: each pair runs with and without --trace."
  (flet ((put-fixture ()
           (put plain-ws "trace-parity-read.txt" "read fixture")
           (put traced-ws "trace-parity-read.txt" "read fixture")))
    (ecase shape
      (:read
       (put-fixture)
       (let ((pair (trace-byte-parity-compare binary plain-ws traced-ws
                                              '("read" "trace-parity-read.txt"))))
         (expect (result-exit-code (first pair)) :to-be 0)))
      (:write
       (let ((pair (trace-byte-parity-compare binary plain-ws traced-ws
                                              '("write" "trace-parity-write.txt" "--stdin")
                                              "write fixture")))
         (expect (result-exit-code (first pair)) :to-be 0)
         (expect (file-octets plain-ws "trace-parity-write.txt") :to-equalp (octets "write fixture"))
         (expect (file-octets traced-ws "trace-parity-write.txt") :to-equalp (octets "write fixture"))))
      (:run
       (let ((pair (trace-byte-parity-compare binary plain-ws traced-ws
                                              '("run" "--" "sh" "-c" "printf trace-parity-child"))))
         (expect (result-exit-code (first pair)) :to-be 0)))
      (:missing
       (put-fixture)
       (let ((pair (trace-byte-parity-compare binary plain-ws traced-ws
                                              '("read" "trace-parity-missing.txt"))))
         (expect (not (zerop (result-exit-code (first pair)))) :to-be t))))))

(describe "aitools e2e trace byte parity"
  (cl-weave:it-each ((:read) (:write) (:run) (:missing))
      "compares raw command output on the ~(~A~) path" (shape)
    (let ((binary (native (aitools-binary))))
      (call-with-workspace
       (lambda (plain-ws)
         (call-with-workspace
          (lambda (traced-ws)
            (trace-byte-parity-fixed binary plain-ws traced-ws shape)))))))

  (it "the comparator rejects one mutated output byte"
    (let ((binary (native (aitools-binary))))
      (call-with-workspace
       (lambda (plain-ws)
         (call-with-workspace
          (lambda (traced-ws)
            (put plain-ws "trace-parity-read.txt" "read fixture")
            (put traced-ws "trace-parity-read.txt" "read fixture")
            (let* ((pair (trace-byte-parity-compare binary plain-ws traced-ws
                                                    '("read" "trace-parity-read.txt")))
                   (mutated (%trace-byte-parity-mutate-output-key (first pair))))
              (expect (%trace-byte-parity-same-output-p mutated (second pair)) :to-be nil))))))))

  (describe "generated read, write and run content"
    (cl-weave:around-each (next)
      ;; Each trial runs six aitools processes: read, write --stdin and
      ;; run --stdin -- cat, each with and without --trace. Measured on
      ;; 2026-12-01: 10,156 ms for the spec.
      (let ((cl-weave:*property-test-count* 12))
        (funcall next)))
    (cl-weave:it-property "matches raw bytes for generated read, write and run content"
        ((content (cl-weave:gen-string :min-length 0 :max-length 32
                                       :alphabet (format nil "abé日 ~%")))
         (stdin (cl-weave:gen-string :min-length 0 :max-length 32
                                     :alphabet (format nil "abé日 ~%"))))
      (let ((binary (native (aitools-binary))))
        (call-with-workspace
         (lambda (plain-ws)
           (call-with-workspace
            (lambda (traced-ws)
              (put plain-ws "trace-parity-read.txt" content)
              (put traced-ws "trace-parity-read.txt" content)
              (let* ((read-pair (trace-byte-parity-compare binary plain-ws traced-ws
                                                           '("read" "trace-parity-read.txt")))
                     (write-pair (trace-byte-parity-compare binary plain-ws traced-ws
                                                            '("write" "trace-parity-write.txt" "--stdin")
                                                            stdin))
                     (run-pair (trace-byte-parity-compare binary plain-ws traced-ws
                                                          '("run" "--stdin" "--" "cat")
                                                          stdin)))
                (expect (result-exit-code (first read-pair)) :to-be 0)
                (expect (result-exit-code (first write-pair)) :to-be 0)
                (expect (result-exit-code (first run-pair)) :to-be 0)
                (expect (jlist (jget (trace-byte-parity-envelope (first read-pair)) "lines"))
                        :to-equal (text-lines content))
                (expect (jlist (jget (trace-byte-parity-envelope (first run-pair))
                                     "stdout" "head"))
                        :to-equal (text-lines stdin))
                (expect (file-octets plain-ws "trace-parity-write.txt") :to-equalp (octets stdin))
                (expect (file-octets traced-ws "trace-parity-write.txt") :to-equalp (octets stdin)))))))))))
