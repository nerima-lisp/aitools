;;;;
;;;; Fixture text follows the formats documented in proc(5) (Linux) and the
;;;; output captured from Darwin 25 `vm_stat`, `ps`, and `lsof`.
(in-package #:aitools.env.test)

(defparameter *network-linux-text*
  "Inter-| Receive | Transmit
 face |bytes packets errs drop fifo frame compressed multicast|bytes packets errs drop fifo colls carrier compressed

 z0: 100 2 3 0 0 0 0 0 400 5 6 0 0 0 0 0
 a0: 700 8 9 0 0 0 0 0 1000 11 12 0 0 0 0 0
")

(defparameter *network-darwin-text*
  "Name Mtu Network Address Ipkts Ierrs Ibytes Opkts Oerrs Obytes Coll
z0 1500 <Link#2> 00:00:00:00:00:00 2 3 100 5 6 400 0
z0 1500 192.0.2 192.0.2.1 2 - 100 5 - 400 -
a0* 16384 <Link#1> 8 9 700 11 12 1000 0
")

(describe "aitools.env.domain metrics parsers"
  #+linux
  (cl-weave:it-property "computes CPU utilization from generated counters"
    ((base (cl-weave:gen-integer :min 0 :max 100000))
     (user (cl-weave:gen-integer :min 1 :max 100000))
     (system (cl-weave:gen-integer :min 0 :max 100000))
     (idle (cl-weave:gen-integer :min 0 :max 100000))
     (wait (cl-weave:gen-integer :min 0 :max 100000)))
  (let* ((before (parse-cpu-counters
                  (format nil "cpu ~D 0 ~D ~D ~D 0 0 0 8 0" base base base base)))
         (after (parse-cpu-counters
                 (format nil "cpu ~D 0 ~D ~D ~D 0 0 0 20 0"
                         (+ base user) (+ base system) (+ base idle) (+ base wait)))))
    (expect (cpu-busy-percent before after)
            :to-equal (float (* 100 (/ (+ user system) (+ user system idle wait))) 1d0))))
  #+linux
  (it "handles missing, unchanged, and reversed CPU samples"
    (let* ((before (parse-cpu-counters "cpu 10 0 10 70 10 0 0 0"))
           (after (parse-cpu-counters "cpu 30 0 20 120 30 0 0 0")))
      (expect (length before) :to-be 8)
      (expect (cpu-busy-percent nil after) :to-be nil)
      (expect (cpu-busy-percent before before) :to-be nil)
      (expect (cpu-busy-percent after before) :to-be nil)))
  #+linux
  (it-each (("") ("cpu 1") ("cpu x 0 0 0 0 0 0 0") ("cpu0 1 2 3 4 5 6 7 8"))
      "rejects malformed aggregate CPU input ~S" (text)
    (expect (parse-cpu-counters text) :to-be nil))
  (it "accepts idle and saturated CPU intervals and rejects wrapped counters"
    (expect (cpu-busy-percent '(0 0 0 0 0 0 0 0) '(0 0 0 10 0 0 0 0)) :to-equal 0d0)
    (expect (cpu-busy-percent '(0 0 0 0 0 0 0 0) '(10 0 0 0 0 0 0 0)) :to-equal 100d0)
    (expect (cpu-busy-percent '(4294967295 0 0 0 0 0 0 0) '(0 0 0 10 0 0 0 0)) :to-be nil))
  (it "only allows the iowait counter to decrease"
    (loop for index below 8
          for before = (make-list 8 :initial-element 10)
          for after = (copy-list before)
          do (decf (nth index after))
             (incf (nth (if (zerop index) 1 0) after) 2)
             (expect (cpu-busy-percent before after) :to-be nil)
             (expect (cpu-busy-percent before after :iowait-may-decrease t)
                     :to-equal (if (= index 4) 100d0 nil)))
    (expect (cpu-busy-percent (list 10 0 0 0 10 0 0 0)
                              (list 10 0 0 0 9 0 0 0)
                              :iowait-may-decrease t)
            :to-be nil))
  (cl-weave:it-property "converts generated process metrics to bytes and basename"
    ((pid (cl-weave:gen-integer :min 1 :max 99999))
     (cpu (cl-weave:gen-integer :min 0 :max 999))
     (rss (cl-weave:gen-integer :min 0 :max 1000000))
     (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
  (let ((record (first (parse-process-metrics
                        (format nil "~D ~D.5 ~D /usr/bin/~A" pid cpu rss name)))))
    (expect (getf record :pid) :to-be pid)
    (expect (getf record :cpu-percent) :to-equal (float (+ cpu 1/2) 1d0))
    (expect (getf record :rss-bytes) :to-be (* rss 1024))
    (expect (getf record :command) :to-equal name)))
  (it "reads every decimal digit in process CPU percentages"
    (loop for fraction from 0 to 9
          for record = (first (parse-process-metrics (format nil "1 0.~D 1 a" fraction)))
          do (expect (getf record :cpu-percent) :to-equal (float (/ fraction 10) 1d0))))
  (cl-weave:it-property "keeps generated process metrics when an adjacent ps row is incomplete"
    ((pid (cl-weave:gen-integer :min 1 :max 99999))
     (rss (cl-weave:gen-integer :min 0 :max 1000000))
     (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
  (let ((records (parse-process-metrics
                  (format nil "~D 125.5 ~D /usr/bin/~A~%43 0~%" pid rss name))))
    (expect records :to-equal
            (list (list :pid pid :cpu-percent 125.5d0 :rss-bytes (* rss 1024)
                        :command name)))))
  (it-each (("")
            ("   ")
            ("42")
            ("42 0")
            ("42 x 10 worker")
            ("42 0 -1 worker")
            ("42 0 10")
            ("0 0 10"))
      "rejects malformed process metrics ~S" (text)
    (expect (parse-process-metrics text) :to-be nil))
  (it "does not invent available memory from missing page counters"
    (expect (parse-vm-stat "Mach Virtual Memory Statistics: (page size of 16384 bytes)" :strict t) :to-be nil)
    (expect (nth-value 1 (parse-meminfo (format nil "MemTotal: 1024 kB~%MemFree: 12 kB~%") :strict t)) :to-be nil))

  (describe "aitools.env.domain split-fields property"
    (cl-weave:around-each (next)
      (let ((cl-weave:*property-seed* 20261020)
            (cl-weave:*property-test-count* 64))
        (funcall next)))
    (cl-weave:it-property "round-trips generated non-whitespace field sequences"
        ((tokens (cl-weave:gen-list
                  (cl-weave:gen-string :min-length 1 :max-length 12
                                       :alphabet "abcXYZ09_-./")
                  :min-length 1 :max-length 12)))
      (expect (split-fields (format nil "~{~A~^ ~}" tokens))
              :to-equal tokens))))

(describe "aitools.env.domain host values at their edges"
  (cl-weave:it-property "joins generated command names onto an empty directory"
    ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
  (expect (join-directory "" name) :to-equal (concatenate (quote string) "/" name)))

  (cl-weave:it-property "accepts generated bare tool names and rejects embedded slashes"
    ((name (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789 _-")))
  (expect (valid-tool-name-p name) :to-be-truthy)
  (expect (valid-tool-name-p (format nil "~A/x" name)) :to-be nil))
  (it "rejects an empty tool name"
    (expect (valid-tool-name-p "") :to-be nil))

  (it "checks tool NUL and every zone-name length boundary"
    (expect (valid-tool-name-p (format nil "git~C" (code-char 0))) :to-be nil)
    (dolist (length (list 0 1 2 64 127 128 129))
      (expect (not (null (valid-zone-name-p (make-string length :initial-element #\A))))
              :to-be (and (<= 1 length 128) t))))

  (cl-weave:it-property "searches a generated TZDIR before default zoneinfo directories"
    ((directory (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789/_-")))
  (expect (zoneinfo-directories directory)
          :to-equal (cons directory (zoneinfo-directories nil))))
  (it "uses default zoneinfo directories when TZDIR is absent or empty"
    (expect (zoneinfo-directories "") :to-equal (zoneinfo-directories nil))
    (expect (zoneinfo-directories nil)
            :to-equal (list "/usr/share/zoneinfo" "/usr/lib/zoneinfo"
                            "/usr/share/lib/zoneinfo" "/etc/zoneinfo")))

  (it "recognizes every built-in UTC name and rejects malformed TZ values"
    (dolist (name (list "UTC" "Etc/UTC" "Z" "Zulu" "Etc/Zulu" "UCT" "Etc/UCT"))
      (expect (zone-name-from-tz-variable name) :to-equal name)
      (expect (zone-name-from-tz-variable (format nil ":~A" name)) :to-equal name))
    (dolist (value (list "" "EST5EDT,M3.2.0,M11.1.0" "Europe/../x"))
      (expect (zone-name-from-tz-variable value) :to-be nil))))
(describe "aitools.env.domain mutation and benchmark"
  (it "meets an 80 percent mutation score for network counter parsing"
    (let* ((source-path
             (asdf:system-relative-pathname
              "aitools" "packages/feature/env/src/domain/host-parsers.lisp"))
           (source-form
             (with-open-file (stream source-path)
               (let ((*package* (find-package "AITOOLS.ENV.DOMAIN")))
                 (loop for form = (read stream nil :eof)
                       until (eq form :eof)
                       when (and (consp form)
                                 (eq (first form) 'defun)
                                 (eq (second form) 'parse-network-counters))
                         return (list 'lambda (third form)
                                      (cons 'block
                                            (cons (second form) (cddddr form))))))))
           (expected '(("a0" 700 8 9 1000 11 12)
                       ("z0" 100 2 3 400 5 6))))
      (expect (not (null source-form)) :to-be t)
      (cl-weave:assert-mutation-score
       (cl-weave:run-mutations
        source-form
        (lambda (mutant mutation)
          (declare (ignore mutation))
          (let ((candidate (compile nil mutant)))
            (labels ((summary (rows)
                       (mapcar
                        (lambda (row)
                          (mapcar
                           (lambda (key)
                             (cdr (assoc key row :test #'equal)))
                           '("name" "rx_bytes" "rx_packets" "rx_errors"
                             "tx_bytes" "tx_packets" "tx_errors")))
                        rows))
                     (matches-p
                       (input os &optional (expected-rows expected))
                       (handler-case
                           (multiple-value-bind (rows valid)
                               (funcall candidate input os)
                             (and valid (equal (summary rows) expected-rows)))
                         (error () nil)))
                     (rejects-p (input os)
                       (handler-case
                           (multiple-value-bind (rows valid)
                               (funcall candidate input os)
                             (and (null rows) (null valid)))
                         (error () nil))))
              (and (matches-p
                (concatenate
                 'string *network-linux-text*
                 " eth0:1: 50 1 0 0 0 0 0 0 60 2 0 0 0 0 0 0~%")
                :linux
                (append
                 (list (first expected) '("eth0:1" 50 1 0 60 2 0))
                 (rest expected)))
                   #+darwin (matches-p *network-darwin-text* :darwin)
                   (rejects-p
                    (concatenate
                     'string *network-linux-text*
                     " a0: 1 2 3 0 0 0 0 0 4 5 6 0 0 0 0 0~%")
                    :linux)
                   #+darwin (rejects-p
                    (concatenate
                     'string
                     "Name Mtu Network Address Ipkts Ierrs Ibytes Opkts Oerrs Obytes Coll~%"
                     "z0 1500 <Link#2> 00:00:00:00:00:00 2 3 invalid 5 6 400 0~%")
                    :darwin)
                   (rejects-p *network-linux-text* :other))))))
       0.80)))
  (it "records one benchmark sample without using timing as a test threshold"
    (let ((result
            (cl-weave:benchmark (:warmup 0 :samples 1 :iterations 1)
              (parse-network-counters *network-linux-text* :linux))))
      (expect (cl-weave:benchmark-result-iterations result) :to-be 1)
      (expect (length (cl-weave:benchmark-result-samples result)) :to-be 1))))
