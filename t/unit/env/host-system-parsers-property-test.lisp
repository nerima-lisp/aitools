(in-package #:aitools.env.test)

(describe "aitools.env.domain host parsers"
  (cl-weave:it-property "converts generated meminfo totals and available memory to bytes"
    ((total (cl-weave:gen-integer :min 0 :max 20000000))
     (available (cl-weave:gen-integer :min 0 :max 20000000)))
  (let ((text (format nil "MemTotal: ~D kB~%MemAvailable: ~D kB~%" total available)))
    (expect (multiple-value-list (parse-meminfo text))
            :to-equal (list (* total 1024) (* available 1024)))))
  (it "handles small generated-value boundaries"
    (dolist (n (list 0 1 2 30 59))
      (expect (multiple-value-list
               (parse-meminfo (format nil "MemTotal: ~D kB~%MemAvailable: ~D kB~%" n n)))
              :to-equal (list (* n 1024) (* n 1024)))
      (expect (parse-socket-inode (format nil "socket:[~D]" n)) :to-be n)
      (expect (parse-etime (format nil "00:~2,'0D" n)) :to-be n))
    (dolist (n (list 1 2 32768 65535 65536))
      (expect (parse-vm-stat (format nil "page size of ~D bytes~%Pages free: 1.~%Pages inactive: 0.~%Pages speculative: 0.~%" n)
                             :strict t)
              :to-be n)))
  (it "parses both protocol sources at port boundaries"
    (dolist (port (list 0 1 2 32768 65534 65535))
      (let* ((local (format nil "0100007F:~4,'0X" port))
             (tcp (parse-proc-net-tcp (tcp-table (tcp-row local)) :ipv4))
             (lsof (parse-lsof-listen (format nil "p1~%ca~%f3~%tIPv4~%n127.0.0.1:~D~%" port))))
        (expect tcp :to-equal (list (list :address "127.0.0.1" :port port :inode 7)))
        (expect lsof :to-equal (list (list :address "127.0.0.1" :port port :pid 1 :command "a"))))))

  (cl-weave:it-property "sums generated free, buffer, and cached memory when available is absent"
    ((free (cl-weave:gen-integer :min 0 :max 100000))
     (buffers (cl-weave:gen-integer :min 0 :max 100000))
     (cached (cl-weave:gen-integer :min 0 :max 100000)))
  (let ((text (format nil "MemTotal: 100 kB~%MemFree: ~D kB~%Buffers: ~D kB~%Cached: ~D kB~%"
                      free buffers cached))
        (expected (* 1024 (+ free buffers cached))))
    (expect (nth-value 1 (parse-meminfo text)) :to-be expected)
    (expect (nth-value 1 (parse-meminfo text :strict t)) :to-be expected)))
  (it "strict memory parsing rejects missing fallback counters"
    (dolist (text (list (format nil "MemTotal: 100 kB~%MemFree: 10 kB~%Buffers: 2 kB~%")
                        (format nil "MemTotal: 100 kB~%MemFree: 10 kB~%Cached: 3 kB~%")))
      (expect (nth-value 1 (parse-meminfo text :strict t)) :to-be nil)))

  (cl-weave:it-property "computes generated vm_stat page totals in bytes"
    ((page-size (cl-weave:gen-integer :min 1 :max 65536))
     (free (cl-weave:gen-integer :min 0 :max 1000000))
     (inactive (cl-weave:gen-integer :min 0 :max 1000000))
     (speculative (cl-weave:gen-integer :min 0 :max 1000000)))
  (let ((text (format nil "Mach Virtual Memory Statistics: (page size of ~D bytes)~%Pages free: ~D.~%Pages inactive: ~D.~%Pages speculative: ~D.~%"
                      page-size free inactive speculative))
        (expected (* page-size (+ free inactive speculative))))
    (expect (parse-vm-stat text) :to-be expected)
    (expect (parse-vm-stat text :strict t) :to-be expected)))
  (it "rejects a zero vm_stat page size"
    (expect (parse-vm-stat (format nil "Mach Virtual Memory Statistics: (page size of 0 bytes)~%Pages free: 1.~%Pages inactive: 1.~%Pages speculative: 1.~%"))
            :to-be nil))

  (it "counts every processor count from zero through 32 for both field layouts"
    (loop for count from 0 to 32
          for tabbed = (with-output-to-string (out)
                         (dotimes (index count)
                           (format out "processor~C: ~D~%model name~C: x~%~%" #\Tab index #\Tab)))
          for spaced = (with-output-to-string (out)
                         (dotimes (index count) (format out "processor : ~D~%" index)))
          do (expect (count-cpuinfo-processors tabbed) :to-be count)
             (expect (count-cpuinfo-processors spaced) :to-be count)))
  (cl-weave:it-property "converts generated ps elapsed times to seconds"
    ((days (cl-weave:gen-integer :min 0 :max 99))
     (hours (cl-weave:gen-integer :min 0 :max 23))
     (minutes (cl-weave:gen-integer :min 0 :max 59))
     (seconds (cl-weave:gen-integer :min 0 :max 59)))
  (expect (parse-etime (format nil "~2,'0D:~2,'0D" minutes seconds))
          :to-be (+ (* minutes 60) seconds))
  (expect (parse-etime (format nil "~2,'0D:~2,'0D:~2,'0D" hours minutes seconds))
          :to-be (+ (* hours 3600) (* minutes 60) seconds))
  (expect (parse-etime (format nil "~2,'0D-~2,'0D:~2,'0D:~2,'0D"
                               days hours minutes seconds))
          :to-be (+ (* days 86400) (* hours 3600) (* minutes 60) seconds)))

  (cl-weave:it-property "reads generated ps fields and preserves command spacing"
    ((pid (cl-weave:gen-integer :min 1 :max 99999))
     (ppid (cl-weave:gen-integer :min 0 :max 99999))
     (seconds (cl-weave:gen-integer :min 0 :max 59))
     (user (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"))
     (command (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
  (let* ((text (format nil "~D ~D ~A 00:~2,'0D /usr/bin/~A  tool --flag~%" pid ppid user seconds command))
         (row (first (parse-ps-output text))))
    (expect (getf row :pid) :to-be pid)
    (expect (getf row :ppid) :to-be ppid)
    (expect (getf row :user) :to-equal user)
    (expect (getf row :elapsed-seconds) :to-be seconds)
    (expect (getf row :command) :to-equal (format nil "/usr/bin/~A  tool --flag" command))))

  (cl-weave:it-property "reads generated proc stat fields when the command contains a closing parenthesis"
    ((pid (cl-weave:gen-integer :min 1 :max 99999))
     (ppid (cl-weave:gen-integer :min 0 :max 99999))
     (ticks (cl-weave:gen-integer :min 0 :max 1000000))
     (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
  (let ((command (format nil "~A) prog" name)))
    (expect (multiple-value-list
             (parse-proc-stat-process
              (format nil "~D (~A) S ~D 4242 4242 0 -1 4194560 100 0 0 0 1 2 0 0 20 0 1 0 ~D 1000 10"
                      pid command ppid ticks)))
            :to-equal (list pid command ppid ticks))))

  (progn
    (cl-weave:it-property "reads generated proc boot times"
        ((boot (cl-weave:gen-integer :min 0 :max 2000000000)))
      (expect (parse-proc-boot-time (format nil "cpu 1 2 3~%btime ~D~%processes 5~%" boot))
              :to-be boot))
    (cl-weave:it-property "reads the real UID from four distinct generated status fields"
        ((real (cl-weave:gen-integer :min 0 :max 99999))
         (effective-delta (cl-weave:gen-integer :min 1 :max 99999))
         (saved-delta (cl-weave:gen-integer :min 1 :max 99999))
         (filesystem-delta (cl-weave:gen-integer :min 1 :max 99999)))
      (let* ((effective (+ real effective-delta))
             (saved (+ effective saved-delta))
             (filesystem (+ saved filesystem-delta)))
        (expect (parse-proc-status-uid
                 (format nil "Name: x~%Uid: ~D ~D ~D ~D~%" real effective saved filesystem))
                :to-be real)))
    (cl-weave:it-property "reads generated user names and IDs from passwd"
        ((uid (cl-weave:gen-integer :min 1 :max 99999))
         (name (cl-weave:gen-string :min-length 1 :max-length 12
                                    :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
      (expect (parse-passwd
               (format nil "root:x:0:0:root:/root:/bin/sh~%~A:x:~D:100::/home/x:/bin/sh~%"
                       name uid))
              :to-equal (list (cons 0 "root") (cons uid name))))
    (cl-weave:it-property "joins generated NUL-separated command arguments"
        ((name (cl-weave:gen-string :min-length 1 :max-length 12
                                    :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"))
         (argument (cl-weave:gen-string :min-length 1 :max-length 12
                                        :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
      (expect (proc-cmdline-command (format nil "~A~C~A~C" name (code-char 0) argument (code-char 0)) name)
              :to-equal (format nil "~A ~A" name argument))))
  (cl-weave:it-property "uses a generated bracketed command for an empty proc cmdline"
    ((name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
  (expect (proc-cmdline-command "" name) :to-equal (format nil "[~A]" name)))

  (cl-weave:it-property "reads generated LISTEN ports and inode numbers from IPv4 and IPv6 tables"
    ((port (cl-weave:gen-integer :min 0 :max 65535))
     (inode (cl-weave:gen-integer :min 0 :max 1000000))
     (octet (cl-weave:gen-integer :min 0 :max 255)))
  (let* ((local4 (format nil "~2,'0X00007F:~4,'0X" octet port))
         (local6 (format nil "00000000000000000000000001000000:~4,'0X" port))
         (any6 (format nil "00000000000000000000000000000000:~4,'0X" port))
         (inode-text (format nil "~D" inode)))
    (expect (parse-proc-net-tcp
             (tcp-table (tcp-row local4 :state "01" :inode inode-text)
                        (tcp-row local4 :inode inode-text)) :ipv4)
            :to-equal (list (list :address (format nil "127.0.0.~D" octet) :port port :inode inode)))
    (expect (parse-proc-net-tcp (tcp-table (tcp-row local6 :inode inode-text)
                                           (tcp-row any6 :inode inode-text)) :ipv6)
            :to-equal (list (list :address "::1" :port port :inode inode)
                            (list :address "::" :port port :inode inode)))))

  (it "does not compress any single zero group and compresses eight zero groups"
    (loop for index below 8
          for groups = (make-list 8 :initial-element 1)
          do (setf (nth index groups) 0)
             (expect (format-ipv6 groups) :to-equal (format nil "~(~{~X~^:~}~)" groups)))
    (expect (format-ipv6 (make-list 8 :initial-element 0)) :to-equal "::"))

  (cl-weave:it-property "reads generated socket inode numbers"
    ((inode (cl-weave:gen-integer :min 0 :max 1000000)))
  (expect (parse-socket-inode (format nil "socket:[~D]" inode)) :to-be inode))
  (it "rejects non-socket fd links"
    (dolist (link (list "pipe:[1]" "/dev/null" "socket:[]" "socket:[x]"))
      (expect (parse-socket-inode link) :to-be nil)))

  (cl-weave:it-property "reads generated lsof ports and processes for wildcard and bracketed addresses"
    ((pid (cl-weave:gen-integer :min 0 :max 100000))
     (next-pid (cl-weave:gen-integer :min 0 :max 100000))
     (port (cl-weave:gen-integer :min 0 :max 65535))
     (name (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
  (let ((text (format nil "p~D~%c~A~%f13~%tIPv4~%n*:~D~%p~D~%c~A~%f20~%tIPv4~%n127.0.0.1:~D~%f21~%tIPv6~%n[::1]:~D~%f22~%tIPv6~%n*:~D~%"
                      pid name port next-pid name port port port)))
    (expect (parse-lsof-listen text)
            :to-equal (list (list :address "0.0.0.0" :port port :pid pid :command name)
                            (list :address "127.0.0.1" :port port :pid next-pid :command name)
                            (list :address "::1" :port port :pid next-pid :command name)
                            (list :address "::" :port port :pid next-pid :command name)))))

  (cl-weave:it-property "sorts generated ports and removes duplicate socket records"
    ((low (cl-weave:gen-integer :min 0 :max 65534))
     (pid (cl-weave:gen-integer :min 0 :max 100000)))
  (let ((first (list :address "0.0.0.0" :port low :pid pid :command "b"))
        (second (list :address "::" :port (1+ low) :pid pid :command "a")))
    (expect (sort-and-deduplicate-ports (list second first (copy-list second)))
            :to-equal (list first second))))
  #+linux
  (cl-weave:it-property "reads generated uptime and load averages"
    ((a (cl-weave:gen-integer :min 0 :max 100000))
     (b (cl-weave:gen-integer :min 0 :max 100000))
     (c (cl-weave:gen-integer :min 0 :max 100000)))
  (flet ((decimal (n) (format nil "~D.~2,'0D" (floor n 100) (mod n 100)))
         (decimal-three (n) (format nil "~D.~3,'0D" (floor n 1000) (mod n 1000))))
    (expect (parse-proc-uptime (format nil "~A ~A" (decimal a) (decimal b)))
            :to-equal (float (/ a 100) 1d0))
    (expect (parse-proc-load-average
             (format nil "~A ~A ~A 1/120 99" (decimal a) (decimal b) (decimal-three c)))
            :to-equal (list (float (/ a 100) 1d0) (float (/ b 100) 1d0)
                            (float (/ c 1000) 1d0)))))
  #+linux
  (it "rejects malformed uptime and load averages"
  (expect (parse-proc-uptime "100.25") :to-be nil)
  (expect (parse-proc-uptime "-1.0 2.0") :to-be nil)
  (expect (parse-proc-load-average nil) :to-be nil)
  (dolist (text (list "0.75 bad 2.125 1/120 99" "0.75 1.0 2.5 1/120"
                      "0.75 1.0 2.5 bad 99" "0.75 1.0 2.5 bad/120 99"
                      "0.75 1.0 2.5 3/2 99" "0.75 1.0 2.5 1/bad 99"
                      "0.75 1.0 2.5 1/120 bad" "-0.75 1.0 2.5 1/120 99"))
    (expect (parse-proc-load-average text) :to-be nil)))

  (it "accepts leading spaces and tabs before ps fields"
    (dolist (prefix (list " " (string #\Tab) (format nil " ~C " #\Tab)))
      (let ((row (first (parse-ps-output (format nil "~A42 1 user 00:05 /bin/tool~%" prefix)))))
        (expect (getf row :pid) :to-be 42)
        (expect (getf row :ppid) :to-be 1)
        (expect (getf row :command) :to-equal "/bin/tool"))))

  (it "reads the first of four distinct UID fields at real-ID boundaries"
    (dolist (real (list 0 1 99999))
      (expect (parse-proc-status-uid
               (format nil "Uid: ~D ~D ~D ~D~%" real (+ real 1) (+ real 2) (+ real 3)))
              :to-be real))))
