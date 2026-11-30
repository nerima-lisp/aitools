;;;;
;;;; Correspondence table rows 38-39: running commands, background processes,
;;;; and waiting.
(in-package #:aitools.e2e.test)

(describe "aitools child-process trace spans (e2e)"
  (it "records process.run with outcomes and the command parent"
    (:tags (quote (:trace-positive)))
    (aitools-binary)
    (call-with-workspace
     (lambda (ws)
       (put ws "occupied.out" "occupied")
       (let* ((success (aitools ws '("--trace" "run" "--" "sh" "-c" "printf child")
                               :expect-trace t))
              (stdin (aitools ws '("--trace" "run" "--stdin" "--" "cat")
                              :stdin "stream input"
                              :expect-trace t))
              (timeout (aitools ws '("--trace" "run" "--stdin" "--timeout" "100ms" "--" "sleep" "2")
                                :stdin ""
                                :expect-trace t))
              (unavailable (aitools ws '("--trace" "run" "--" "aitools-no-such-program-fr014")
                                    :expect-trace t))
              (error (aitools ws '("--trace" "run" "--stdout-to" "occupied.out" "--" "sh" "-c" "printf overwrite")
                              :expect-trace t)))
         (expect (aitools-exit-code success) :to-be 0)
         (expect (jget (aitools-envelope success) "stdout" "head" 0) :to-equal "child")
         (expect-child-process-span (aitools-envelope success) "process.run" "ok")
         (expect (aitools-exit-code stdin) :to-be 0)
         (expect (jget (aitools-envelope stdin) "stdout" "head" 0) :to-equal "stream input")
         (expect-child-process-span (aitools-envelope stdin) "process.run" "ok")
         (expect (aitools-exit-code timeout) :to-be 0)
         (expect (jget (aitools-envelope timeout) "timed_out") :to-be t)
         (expect-child-process-span (aitools-envelope timeout) "process.run" "timeout")
         (expect-child-process-span (aitools-envelope unavailable) "process.run" "unavailable")
         (expect-child-process-span (aitools-envelope error) "process.run" "error")))))

  ;; This spec stays an example: its subject is the process lifecycle (a
  ;; detached 30-second child and the stop grace period), not an input value
  ;; the assertion reads, and a generated trial would pay that lifecycle cost.
  (it "records process.launch-detached and stops the started child"
    (:tags (quote (:trace-positive)))
    (aitools-binary)
    (call-with-workspace
     (lambda (ws)
       (let* ((started (aitools ws '("--trace" "bg" "start" "--" "sh" "-c" "sleep 30")
                                 :expect-trace t))
              (id (jget (aitools-envelope started) "id")))
         (unwind-protect
              (progn
                (expect (aitools-exit-code started) :to-be 0)
                (expect id :to-be-truthy)
                (expect-child-process-span (aitools-envelope started)
                                           "process.launch-detached" "ok"))
           (when id
             (let ((stopped (aitools ws (list "--trace" "bg" "stop" id "--grace" "1s")
                                     :expect-trace t)))
               (expect (aitools-exit-code stopped) :to-be 0)))))))))

(describe "aitools e2e row 38 generated run output"
  (cl-weave:around-each (next)
    ;; Two aitools processes (--grep unanchored and anchored) and two oracles.
    (let ((cl-weave:*property-test-count* 20))
      (funcall next)))

  ;; Both tools read these as POSIX BRE; the patterns use only ^ $ and literal digits.
  (define-row-property (38 "cmd | grep is run --grep" :foreign ("grep")) (ws)
    ((count (cl-weave:gen-integer :min 10 :max 40))
     (digit (cl-weave:gen-integer :min 0 :max 9))
     (pick (cl-weave:gen-integer :min 0 :max 39)))
    (let* ((substring (princ-to-string digit))
           (anchored-line (1+ (mod pick count)))
           (anchored (format nil "^~D$" anchored-line)))
      ;; COUNT is at least 10, so one digit matches some but not all lines.
      (dolist (pattern (list substring anchored))
        (let* ((envelope (run-ok ws (list "run" "--grep" pattern "--" "seq" "1"
                                          (princ-to-string count))))
               (matches (jlist (jget envelope "stdout" "matches")))
               (actual (lines-text (mapcar (lambda (match) (jget match "text"))
                                           matches)))
               (expected (oracle ws '("seq" "grep")
                                 (format nil "seq 1 ~D | grep -- '~A'; test $? -le 1"
                                         count pattern)
                                 nil)))
          ;; grep exits 1 on no match; `test` keeps that an oracle success.
          (expect actual :to-equal expected)
          (expect (jget envelope "stdout" "total_matches")
                  :to-be (length (text-lines expected)))))))

  (define-row-property (38 "cmd | head -n is run --head --tail 0" :foreign ("head")) (ws)
    ((count (cl-weave:gen-integer :min 1 :max 40))
     (head (cl-weave:gen-integer :min 1 :max 43)))
    (let ((envelope (run-ok ws (list "run" "--head" (princ-to-string head)
                                     "--tail" "0" "--" "seq" "1"
                                     (princ-to-string count)))))
      (expect (lines-text (jget envelope "stdout" "head"))
              :to-equal (oracle ws '("seq" "head")
                                (format nil "seq 1 ~D | head -n ~D" count head) nil))
      (expect (jget envelope "stdout" "total_lines") :to-be count)
      (expect (jget envelope "stdout" "truncated") :to-be (< head count))))

  (define-row-property (38 "cmd | tail -n is run --head 0 --tail" :foreign ("tail")) (ws)
    ((count (cl-weave:gen-integer :min 1 :max 40))
     (tail (cl-weave:gen-integer :min 1 :max 43)))
    (let ((envelope (run-ok ws (list "run" "--head" "0"
                                     "--tail" (princ-to-string tail)
                                     "--" "seq" "1" (princ-to-string count)))))
      (expect (lines-text (jget envelope "stdout" "tail"))
              :to-equal (oracle ws '("seq" "tail")
                                (format nil "seq 1 ~D | tail -n ~D" count tail) nil))
      (expect (jget envelope "stdout" "total_lines") :to-be count)
      (expect (jget envelope "stdout" "truncated") :to-be (< tail count))))

  (define-row-property (38 "cmd > file is run --stdout-to" :foreign ()) (ws)
    ((count (cl-weave:gen-integer :min 1 :max 40)))
    (let ((expected (oracle ws '("seq")
                            (format nil "seq 1 ~D > o.txt && cat o.txt" count) nil)))
      (run-ok ws (list "run" "--stdout-to" "a.txt" "--" "seq" "1"
                       (princ-to-string count)))
      (expect (file-text ws "a.txt") :to-equal expected)))

  (define-row-property (38 "stripping ANSI colors with perl is run's default" :foreign ("perl")) (ws)
    ((text (cl-weave:gen-string :min-length 1 :max-length 20
                                :alphabet "abcXYZ 09"))
     (color (cl-weave:gen-integer :min 0 :max 7)))
    (let* ((script (format nil "printf '\\033[1;3~Dm~A\\033[0m plain\\n'" color text))
           (envelope (run-ok ws (list "run" "--" "sh" "-c" script))))
      (expect (lines-text (jget envelope "stdout" "head"))
              :to-equal (oracle ws '("perl")
                                (format nil "~A | perl -pe 's/\\e\\[[0-9;]*m//g'" script)
                                nil)))))

;; The finite zero/boundary count domain: head and tail counts of zero, of the
;; whole output, past the end, and split so head + tail is exactly the line
;; count. The empty child prints nothing without relying on `seq 1 0`, whose
;; result differs between GNU and BSD seq.
(define-row-case (38 "run --head and --tail at zero and whole-output counts" :foreign ("head" "tail")) (ws)
  (flet ((check (count head tail &key head-fixed tail-fixed)
           (let* ((child (if (zerop count) (list "true")
                             (list "seq" "1" (princ-to-string count))))
                  (envelope (run-ok ws (list* "run" "--head" (princ-to-string head)
                                              "--tail" (princ-to-string tail) "--" child)))
                  (head-text (lines-text (jget envelope "stdout" "head")))
                  (tail-text (lines-text (jget envelope "stdout" "tail"))))
             ;; BSD head rejects `-n 0`; a zero count is the definitional empty.
             (if (or (zerop count) (zerop head))
                 (expect head-text :to-equal "")
                 (expect head-text :to-equal (oracle ws '("seq" "head")
                                                     (format nil "seq 1 ~D | head -n ~D" count head)
                                                     head-fixed)))
             (if (or (zerop count) (zerop tail))
                 (expect tail-text :to-equal "")
                 (expect tail-text :to-equal (oracle ws '("seq" "tail")
                                                     (format nil "seq 1 ~D | tail -n ~D" count tail)
                                                     tail-fixed)))
             (expect (jget envelope "stdout" "total_lines") :to-be count)
             (expect (jget envelope "stdout" "truncated") :to-be (< (+ head tail) count)))))
    ;; The original counts keep fixed expected values as the oracle cross-check.
    (check 12 2 0 :head-fixed (format nil "1~%2~%"))
    (check 12 0 2 :tail-fixed (format nil "11~%12~%"))
    (dolist (count (list 0 1 2 12))
      (check count 0 0) (check count (1+ count) 0) (check count 0 (1+ count)))
    (dolist (count (list 1 2 12))
      (loop for head from 0 to count do (check count head (- count head))))))

;; Row 39's fixed case is the process lifecycle (start, wait, logs shape, stop
;; with grace); the property owns the generated byte-exact log and slice.
(defmacro with-bg ((id-var workspace argv) &body body)
  "Start ARGV with bg start, bind its id, and stop it on the way out."
  (let ((ws (gensym "WS")))
    `(let* ((,ws ,workspace)
            (,id-var (jget (run-ok ,ws (list* "bg" "start" "--" ,argv)) "id")))
       (unwind-protect (progn ,@body)
         (aitools ,ws (list "bg" "stop" ,id-var "--grace" "1s"))))))

(define-row-case (39 "background command output is available through bg start, wait --bg, and bg logs" :foreign ("sleep")) (ws)
  (with-bg (id ws (list "sh" "-c" "echo one; echo two; sleep 30"))
    (expect (jget (run-ok ws (list "wait" "--bg" id "--pattern" "two" "--timeout" "10s")) "matched") :to-be t)
    (expect (jlist (jget (run-ok ws (list "bg" "logs" id)) "lines")) :to-be-truthy)))

(describe "aitools e2e row 39 generated background output"
  (cl-weave:around-each (next)
    ;; Each trial: five CLI processes (bg start, wait --bg, bg logs, bg logs
    ;; --from, bg stop), one tail oracle, stop's 1s grace.
    (let ((cl-weave:*property-test-count* 3))
      (funcall next)))

  (define-row-property (39 "bg logs returns generated output and slices it at a byte offset"
                           :foreign ("tail")) (ws)
    ((lines (cl-weave:gen-list
             (cl-weave:gen-string :min-length 0 :max-length 16
                                  :alphabet "abcXYZ 09")
             :min-length 0 :max-length 3))
     (marker (cl-weave:gen-string :min-length 1 :max-length 8
                                  :alphabet "abcdefghijklmnopqrstuvwxyz0123456789"))
     (offset-seed (cl-weave:gen-integer :min 0 :max 255)))
    (let* ((marker-line (format nil "BG-DONE-~A" marker))
           (text (format nil "~{~A~%~}" (append lines (list marker-line))))
           (offset (mod offset-seed (length text))))
      (put ws "bg-log.txt" text)
      (with-bg (id ws (list "sh" "-c" "cat bg-log.txt; sleep 30"))
        (expect (jget (run-ok ws (list "wait" "--bg" id "--pattern" marker-line
                                       "--timeout" "10s"))
                      "matched")
                :to-be t)
        (expect (lines-text (jget (run-ok ws (list "bg" "logs" id)) "lines"))
                :to-equal text)
        (expect (lines-text (jget (run-ok ws (list "bg" "logs" id "--from"
                                                   (princ-to-string offset)))
                                  "lines"))
                :to-equal (oracle ws '("tail")
                                  (format nil "tail -c +~D bg-log.txt" (1+ offset))
                                  nil))))))

;; Fixed EOF offsets 0, size, size+1, size+4096: one bg start, one wait --exit,
;; four bg logs, four tail oracles; no generated integer.
(define-row-case (39 "bg logs --from at and past EOF" :foreign ("tail")) (ws)
  (let* ((text (format nil "alpha~%beta~%gamma~%")) (size (length text)))
    (put ws "bg-log.txt" text)
    (let ((id (jget (run-ok ws '("bg" "start" "--" "sh" "-c" "cat bg-log.txt")) "id")))
      (run-ok ws (list "wait" "--bg" id "--exit" "--timeout" "10s"))
      (dolist (offset (list 0 size (1+ size) (+ size 4096)))
        (let ((expected (oracle ws '("tail")
                                (format nil "tail -c +~D bg-log.txt" (1+ offset)) nil))
              (envelope (aitools-envelope
                         (aitools ws (list "bg" "logs" id "--from" (princ-to-string offset))))))
          (expect (jget envelope "status") :to-equal (if (> offset size) "error" "ok"))
          (when (> offset size) (expect (jget envelope "error" "code") :to-equal "argument.invalid"))
          (expect (lines-text (jget envelope "lines")) :to-equal expected))))))

(define-row-case (39 "sleep is wait --duration" :foreign ("sleep")) (ws)
  (let ((envelope (run-ok ws '("wait" "--duration" "300ms"))))
    (expect (jget envelope "matched") :to-be t)
    (expect (>= (jget envelope "elapsed_ms") 300) :to-be t)))

(define-row-case (39 "waiting for a port as nc -z sees it is wait --port" :foreign ("nc")) (ws)
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
           (sb-bsd-sockets:socket-listen socket 5)
           (let ((port (nth-value 1 (sb-bsd-sockets:socket-name socket))))
             (expect (trimmed (oracle ws '("nc") (format nil "nc -z 127.0.0.1 ~D; echo $?" port) (format nil "0~%")))
                     :to-equal "0")
             (expect (jget (run-ok ws (list "wait" "--port" (princ-to-string port) "--timeout" "5s")) "matched")
                     :to-be t)))
      (sb-bsd-sockets:socket-close socket))))

(define-row-case (39 "timeout's 124 is run --timeout's timed_out" :foreign ("timeout")) (ws)
  (expect (if (jget (run-ok ws '("run" "--timeout" "1s" "--" "sleep" "5")) "timed_out") "124" "0")
          :to-equal (trimmed (oracle ws '("timeout") "timeout 1 sleep 5; echo $?" (format nil "124~%")))))
