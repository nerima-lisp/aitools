(in-package #:aitools.env.test)

(in-package #:aitools.env.test)

(describe "aitools.env.domain network counters"
  (flet ((linux-network-p (rx-bytes rx-packets rx-errors tx-bytes tx-packets tx-errors alter)
         (let ((text (format nil "Inter-| Receive | Transmit~% face |bytes~% z0: ~D ~D ~D 0 0 0 0 0 ~D ~D ~D 0 0 0 0 0~% a0: ~D ~D ~D 0 0 0 0 0 ~D ~D ~D 0 0 0 0 0~%"
                             rx-bytes rx-packets rx-errors tx-bytes tx-packets tx-errors
                             tx-bytes tx-packets tx-errors rx-bytes rx-packets rx-errors)))
           (multiple-value-bind (items valid) (parse-network-counters text :linux)
             (let ((rows (funcall alter items))
                   (keys '("rx_bytes" "rx_packets" "rx_errors" "tx_bytes" "tx_packets" "tx_errors")))
               (and (eq valid t) (equal (mapcar (lambda (row) (field row "name")) rows) '("a0" "z0"))
                    (equal (mapcar (lambda (key) (field (first rows) key)) keys)
                           (list tx-bytes tx-packets tx-errors rx-bytes rx-packets rx-errors))
                    (equal (mapcar (lambda (key) (field (second rows) key)) keys)
                           (list rx-bytes rx-packets rx-errors tx-bytes tx-packets tx-errors))))))))
  (cl-weave:it-property "sorts generated Linux counters and preserves each field"
      ((rx-bytes (cl-weave:gen-integer :min 0 :max 1000000))
       (rx-packets (cl-weave:gen-integer :min 0 :max 1000000))
       (rx-errors (cl-weave:gen-integer :min 0 :max 1000000))
       (tx-bytes (cl-weave:gen-integer :min 0 :max 1000000))
       (tx-packets (cl-weave:gen-integer :min 0 :max 1000000))
       (tx-errors (cl-weave:gen-integer :min 0 :max 1000000)))
    (expect (linux-network-p rx-bytes rx-packets rx-errors tx-bytes tx-packets tx-errors #'identity) :to-be-truthy))
  (it "sorts generated Linux counters and preserves each field broken reverse ordering"
    (let ((broken (linux-network-p 1 2 3 4 5 6 #'reverse)))
      (expect broken :to-be-falsy))))
  #+darwin
(flet ((darwin-network-p (rx tx packets alter)
         (let ((text (format nil "Name Mtu Network Address Ipkts Ierrs Ibytes Opkts Oerrs Obytes Coll~%z0 1500 <Link#2> 00:00:00:00:00:00 ~D 3 ~D 5 6 ~D 0~%z0 1500 192.0.2 192.0.2.1 ~D - ~D 5 - ~D -~%a0* 16384 <Link#1> ~D 9 ~D 11 12 ~D 0~%"
                             packets rx tx packets rx tx packets rx tx)))
           (multiple-value-bind (items valid) (parse-network-counters text :darwin)
             (let ((rows (funcall alter items)))
               (and (eq valid t) (equal (mapcar (lambda (row) (field row "name")) rows) '("a0" "z0"))
                    (equal (mapcar (lambda (row) (field row "rx_bytes")) rows) (list rx rx))
                    (equal (mapcar (lambda (row) (field row "tx_bytes")) rows) (list tx tx))
                    (equal (mapcar (lambda (row) (field row "rx_packets")) rows) (list packets packets))))))))
  (cl-weave:it-property "extracts generated Darwin link counters without duplicating address rows"
      ((rx (cl-weave:gen-integer :min 0 :max 1000000))
       (tx (cl-weave:gen-integer :min 0 :max 1000000))
       (packets (cl-weave:gen-integer :min 0 :max 1000000)))
    (expect (darwin-network-p rx tx packets #'identity) :to-be-truthy))
  (it "extracts generated Darwin link counters without duplicating address rows broken includes address row"
    (let ((broken (darwin-network-p 1 2 3 (lambda (rows) (append rows (list (first rows)))))))
      (expect broken :to-be-falsy))))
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
  (progn
    (flet ((alias-p (suffix received sent name-of)
             (let ((name (format nil "eth0:~D" suffix)))
               (multiple-value-bind (items valid)
                   (parse-network-counters
                    (concatenate 'string *network-linux-text*
                                 (format nil " ~A: ~D 1 0 0 0 0 0 0 ~D 2 0 0 0 0 0 0~%" name received sent))
                    :linux)
                 (let ((row (find name items :key name-of :test #'string=)))
                   (and (eq valid t) row (eql (field row "rx_bytes") received)
                        (eql (field row "tx_bytes") sent)))))))
      (cl-weave:it-property "preserves generated Linux interface aliases and their counters"
          ((suffix (cl-weave:gen-integer :min 0 :max 9999))
           (received (cl-weave:gen-integer :min 0 :max 1000000))
           (sent (cl-weave:gen-integer :min 0 :max 1000000)))
        (expect (alias-p suffix received sent (lambda (row) (field row "name"))) :to-be-truthy))
      (it "preserves generated Linux interface aliases and their counters broken strips alias suffix"
        (let ((broken (alias-p 3 8 9
                        (lambda (row)
                          (let* ((name (field row "name")) (colon (position #\: name)))
                            (if colon (subseq name 0 colon) name))))))
          (expect broken :to-be-falsy)))))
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

#+darwin
(describe "aitools.env.domain Darwin network counter layout"
  (it "skips a blank netstat line"
    (multiple-value-bind (items valid)
        (parse-network-counters
         (format nil "~A~%~%~A~%"
                 "Name Mtu Network Address Ipkts Ierrs Ibytes Opkts Oerrs Obytes"
                 "lo0 16384 <Link#1> 10 0 100 20 0 200")
         :darwin)
      (expect valid :to-be t)
      (expect (mapcar (lambda (item) (cdr (assoc "rx_bytes" item :test #'equal))) items)
              :to-equal '(100)))))
