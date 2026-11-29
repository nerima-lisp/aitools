(in-package #:aitools.env.test)

(describe "aitools.env.domain network counters"
  (cl-weave:it-property "sorts generated Linux counters and preserves each field"
    ((rx-bytes (cl-weave:gen-integer :min 0 :max 1000000))
     (rx-packets (cl-weave:gen-integer :min 0 :max 1000000))
     (rx-errors (cl-weave:gen-integer :min 0 :max 1000000))
     (tx-bytes (cl-weave:gen-integer :min 0 :max 1000000))
     (tx-packets (cl-weave:gen-integer :min 0 :max 1000000))
     (tx-errors (cl-weave:gen-integer :min 0 :max 1000000)))
  (let ((text (format nil "Inter-| Receive | Transmit~% face |bytes~% z0: ~D ~D ~D 0 0 0 0 0 ~D ~D ~D 0 0 0 0 0~% a0: ~D ~D ~D 0 0 0 0 0 ~D ~D ~D 0 0 0 0 0~%"
                      rx-bytes rx-packets rx-errors tx-bytes tx-packets tx-errors
                      tx-bytes tx-packets tx-errors rx-bytes rx-packets rx-errors)))
    (multiple-value-bind (items valid) (parse-network-counters text :linux)
      (expect valid :to-be t)
      (expect (mapcar (lambda (row) (field row "name")) items) :to-equal (list "a0" "z0"))
      (expect (mapcar (lambda (key) (field (first items) key))
                      (list "rx_bytes" "rx_packets" "rx_errors" "tx_bytes" "tx_packets" "tx_errors"))
              :to-equal (list tx-bytes tx-packets tx-errors rx-bytes rx-packets rx-errors))
      (expect (mapcar (lambda (key) (field (second items) key))
                      (list "rx_bytes" "rx_packets" "rx_errors" "tx_bytes" "tx_packets" "tx_errors"))
              :to-equal (list rx-bytes rx-packets rx-errors tx-bytes tx-packets tx-errors)))))
  #+darwin
(cl-weave:it-property "extracts generated Darwin link counters without duplicating address rows"
    ((rx (cl-weave:gen-integer :min 0 :max 1000000))
     (tx (cl-weave:gen-integer :min 0 :max 1000000))
     (packets (cl-weave:gen-integer :min 0 :max 1000000)))
  (let ((text (format nil "Name Mtu Network Address Ipkts Ierrs Ibytes Opkts Oerrs Obytes Coll~%z0 1500 <Link#2> 00:00:00:00:00:00 ~D 3 ~D 5 6 ~D 0~%z0 1500 192.0.2 192.0.2.1 ~D - ~D 5 - ~D -~%a0* 16384 <Link#1> ~D 9 ~D 11 12 ~D 0~%"
                      packets rx tx packets rx tx packets rx tx)))
    (multiple-value-bind (items valid) (parse-network-counters text :darwin)
      (expect valid :to-be t)
      (expect (mapcar (lambda (row) (field row "name")) items) :to-equal (list "a0" "z0"))
      (expect (mapcar (lambda (row) (field row "rx_bytes")) items) :to-equal (list rx rx))
      (expect (mapcar (lambda (row) (field row "tx_bytes")) items) :to-equal (list tx tx))
      (expect (mapcar (lambda (row) (field row "rx_packets")) items)
              :to-equal (list packets packets)))))
  (it-each (("") ("Inter-| Receive | Transmit
 face |bytes
") ("Inter-| Receive | Transmit
 face |bytes
 a0: -1 2 3 0 0 0 0 0 4 5 6 0 0 0 0 0
") ("Inter-| Receive | Transmit
 face |bytes
 a0: 1 2
"))
      "rejects missing or malformed Linux network counters ~S" (text)
    (expect (nth-value 1 (parse-network-counters text :linux)) :to-be nil))
  (it-each ((:missing-separator) (:empty-interface-name) (:non-numeric-counter))
      "rejects malformed Linux counter rows: ~S" (kind)
    (let ((row
            (case kind
              (:missing-separator
               (format nil " a0 1 2 3 0 0 0 0 0 4 5 6 0 0 0 0 0~%"))
              (:empty-interface-name
               (format nil " : 1 2 3 0 0 0 0 0 4 5 6 0 0 0 0 0~%"))
              (:non-numeric-counter
               (format nil " a0: 1 2 invalid 0 0 0 0 0 4 5 6 0 0 0 0 0~%")))))
      (expect (nth-value 1
                         (parse-network-counters
                          (concatenate (quote string) *network-linux-text* row)
                          :linux))
              :to-be nil)))
  #+darwin (it-each (("a0 1500") ("a0 1500 192.0.2")
            ("a0 1500 192.0.2 192.0.2.1 x - 100 5 - 400 -"))
      "rejects malformed Darwin rows mixed with valid counters ~S" (row)
    (expect (nth-value 1 (parse-network-counters
                         (concatenate 'string *network-darwin-text* row) :darwin))
            :to-be nil))
  (it "rejects duplicate interfaces and malformed network headers or link rows"
    (expect (multiple-value-list
             (parse-network-counters
              (concatenate 'string *network-linux-text*
                           " a0: 1 2 3 0 0 0 0 0 4 5 6 0 0 0 0 0")
              :linux))
            :to-equal '(nil nil))
    #+darwin (expect (multiple-value-list
             (parse-network-counters "Name Mtu Network Address" :darwin))
            :to-equal '(nil nil))
    (expect (multiple-value-list
             (parse-network-counters
              (format nil "~A~% ~A~A~% ~A~%"
                      "Inter-| Missing | Transmit"
                      "face |bytes packets errs drop fifo frame compressed multicast|"
                      "bytes packets errs drop fifo colls carrier compressed"
                      "a0: 1 2 3 0 0 0 0 0 4 5 6 0 0 0 0 0")
              :linux))
            :to-equal '(nil nil))
    #+darwin (expect (multiple-value-list
             (parse-network-counters
              (format nil "~A~%~A~%"
                      "Alias Mtu Network Address Ipkts Ierrs Ibytes Opkts Oerrs Obytes Coll"
                      "z0 1500 <Link#2> 00:00:00:00:00:00 2 3 100 5 6 400 0")
              :darwin))
            :to-equal '(nil nil))
    #+darwin (expect (multiple-value-list
             (parse-network-counters
              (format nil "~A~%~A~%"
                      "Name Mtu Network Address Ipkts Ierrs Ibytes Opkts Oerrs Obytes Coll"
                      "a0* 16384 <Link#1> 8 9 700 11 12 1000 0 extra more")
              :darwin))
            :to-equal '(nil nil)))
  (it "rejects unsupported network counter operating systems"
    (expect (multiple-value-list
             (parse-network-counters *network-linux-text* :other))
            :to-equal '(nil nil)))
  (cl-weave:it-property "preserves generated Linux interface aliases and their counters"
    ((suffix (cl-weave:gen-integer :min 0 :max 9999))
     (received (cl-weave:gen-integer :min 0 :max 1000000))
     (sent (cl-weave:gen-integer :min 0 :max 1000000)))
  (let ((name (format nil "eth0:~D" suffix)))
    (multiple-value-bind (items valid)
        (parse-network-counters
         (concatenate (quote string) *network-linux-text*
                      (format nil " ~A: ~D 1 0 0 0 0 0 0 ~D 2 0 0 0 0 0 0~%"
                              name received sent))
         :linux)
      (expect valid :to-be t)
      (let ((row (find name items :key (lambda (item) (field item "name"))
                                  :test (function string=))))
        (expect row :to-be-truthy)
        (expect (field row "rx_bytes") :to-be received)
        (expect (field row "tx_bytes") :to-be sent)))))
  (it "preserves alias suffix and counters at small and large boundaries"
    (dolist (n (list 0 1 2 500000 1000000))
      (let ((name (format nil "eth0:~D" n)))
        (multiple-value-bind (items valid)
            (parse-network-counters
             (concatenate (quote string) *network-linux-text*
                          (format nil " ~A: ~D ~D ~D 0 0 0 0 0 ~D ~D ~D 0 0 0 0 0~%"
                                  name n n n n n n))
             :linux)
          (expect valid :to-be t)
          (let ((row (find name items :key (lambda (item) (field item "name"))
                                      :test (function string=))))
            (expect row :to-be-truthy)
            (dolist (key (list "rx_bytes" "rx_packets" "rx_errors"
                               "tx_bytes" "tx_packets" "tx_errors"))
              (expect (field row key) :to-be n))))))))

(describe "aitools.env.application network and disk"
  #+linux
(cl-weave:it-property "applies generated network limits to sorted interfaces"
    ((limit (cl-weave:gen-integer :min 1 :max 1000)))
  (multiple-value-bind (kind fields)
      (run-flow (function sys-network/k)
                (make-fake-env-boundaries
                 :identity (list "Linux" "test" "generic")
                 :files (list (cons "/proc/net/dev" *network-linux-text*)))
                :limit limit)
    (expect kind :to-be (if (< limit 2) :partial :ok))
    (expect (field fields "total") :to-be 2)
    (expect (field fields "limit") :to-be limit)
    (expect (field fields "truncated") :to-be (if (< limit 2) t json-kit:+json-false+))
    (expect (field fields "basis") :to-equal "cumulative_interface_counters")
    (expect (object-field (field fields "units") "bytes") :to-equal "bytes")
    (expect (length (field fields "items")) :to-be (min limit 2))
    (expect (object-field (first (field fields "items")) "name") :to-equal "a0")))
  #+linux
(it "uses the default limit and accepts the network limit boundaries"
  (let ((boundaries (make-fake-env-boundaries
                     :identity *linux-identity*
                     :files (list (cons "/proc/net/dev" *network-linux-text*)))))
    (multiple-value-bind (kind fields) (run-flow (function sys-network/k) boundaries)
      (expect kind :to-be :ok)
      (expect (field fields "limit") :to-be 100)
      (expect (field fields "total") :to-be 2)
      (expect (field fields "truncated") :to-be json-kit:+json-false+))
    (dolist (limit (list 1 2 3 999 1000))
      (multiple-value-bind (kind fields) (run-flow (function sys-network/k) boundaries :limit limit)
        (expect kind :to-be (if (= limit 1) :partial :ok))
        (expect (length (field fields "items")) :to-be (min 2 limit))))))

  #+darwin
(cl-weave:it-property "ignores a generated PATH containing a counterfeit netstat"
    ((directory (cl-weave:gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-")))
  (let* ((path (format nil "/~A" directory))
         (counterfeit (format nil "~A/netstat" path))
         (host (make-fake-host
                :programs (list (cons "/usr/sbin/netstat" (exits-with *network-darwin-text*))
                                (cons counterfeit (exits-with "invalid"))))))
    (expect (run-flow (function sys-network/k)
                      (make-fake-env-boundaries :host host :environment (list (cons "PATH" path))
                                                :executables (list counterfeit)))
            :to-be :ok)
    (expect (find counterfeit (fake-host-runs host) :key (function first) :test (function equal))
            :to-be nil)
    (expect (fake-host-runs host) :to-equal (list (list "/usr/sbin/netstat" (list "-ibn"))))))
  #+darwin
(cl-weave:it-property "applies generated Darwin network limits using trusted netstat"
    ((limit (cl-weave:gen-integer :min 1 :max 1000)))
  (let ((host (make-fake-host :programs (list (cons "/usr/sbin/netstat"
                                                   (exits-with *network-darwin-text*))))))
    (multiple-value-bind (kind fields)
        (run-flow (function sys-network/k) (make-fake-env-boundaries :host host) :limit limit)
      (expect kind :to-be (if (= limit 1) :partial :ok))
      (expect (field fields "source") :to-equal "netstat -ibn")
      (expect (field fields "total") :to-be 2)
      (expect (field fields "limit") :to-be limit)
      (expect (length (field fields "items")) :to-be (min limit 2))
      (expect (object-field (first (field fields "items")) "name") :to-equal "a0")
      (expect (object-field (first (field fields "items")) "rx_bytes") :to-be 700)
      (expect (fake-host-runs host) :to-equal (list (list "/usr/sbin/netstat" (list "-ibn")))))))
  #+darwin
(it "accepts Darwin network limit boundaries"
  (dolist (limit (list 1 2 3 999 1000))
    (let ((host (make-fake-host :programs (list (cons "/usr/sbin/netstat"
                                                     (exits-with *network-darwin-text*))))))
      (multiple-value-bind (kind fields)
          (run-flow (function sys-network/k) (make-fake-env-boundaries :host host) :limit limit)
        (expect kind :to-be (if (= limit 1) :partial :ok))
        (expect (length (field fields "items")) :to-be (min limit 2))))))
  (it-each ((0) (1001) (-1) (1.5)) "rejects out of range network limit ~S" (limit)
    (multiple-value-bind (kind error) (run-flow #'sys-network/k (make-fake-env-boundaries) :limit limit)
      (expect kind :to-be :error)
      (expect (first error) :to-equal "argument.invalid")))
  (it "does not turn unavailable or unsupported counters into an empty success"
    (dolist (identity '(("Other" "1" "generic") ("Linux" "1" "generic") ("Darwin" "1" "generic")))
      (multiple-value-bind (kind error) (run-flow #'sys-network/k (make-fake-env-boundaries :identity identity))
        (expect kind :to-be :error)
        (expect (first error) :to-equal "environment.unavailable"))))
  (cl-weave:it-property "reports generated filesystem capacity and available bytes"
    ((available (cl-weave:gen-integer :min 0 :max 1000000000))
     (used (cl-weave:gen-integer :min 0 :max 1000000000)))
  (let ((total (+ available used)))
    (multiple-value-bind (kind fields)
        (run-flow (function sys-disk/k) (make-fake-env-boundaries :space (list total available)))
      (expect kind :to-be :ok)
      (expect (field fields "path") :to-equal "/work")
      (expect (field fields "scope") :to-equal "filesystem_containing_path")
      (expect (field fields "total_bytes") :to-be total)
      (expect (field fields "available_bytes") :to-be available)
      (expect (field fields "available_basis") :to-equal "unprivileged_available_blocks"))))
  (it "accepts disk capacity boundaries and rejects inconsistent values"
    (dolist (space (list (list 0 0) (list 1 0) (list 1 1) (list 100 100)))
      (multiple-value-bind (kind fields)
          (run-flow (function sys-disk/k) (make-fake-env-boundaries :space space))
        (expect kind :to-be :ok)
        (expect (field fields "total_bytes") :to-be (first space))
        (expect (field fields "available_bytes") :to-be (second space))))
    (dolist (space (list nil (list 100 101) (list 100 -1)))
      (multiple-value-bind (kind error)
          (run-flow (function sys-disk/k) (make-fake-env-boundaries :space space))
        (expect kind :to-be :error)
        (expect (first error) :to-equal "environment.unavailable")))))
