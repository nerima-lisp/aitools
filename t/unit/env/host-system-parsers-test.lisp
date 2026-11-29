(in-package #:aitools.env.test)

(defparameter *meminfo-text*
  "MemTotal:       16318212 kB
MemFree:         1022468 kB
MemAvailable:   11240304 kB
Buffers:          532124 kB
Cached:          9312724 kB
")

(defparameter *vm-stat-text*
  "Mach Virtual Memory Statistics: (page size of 16384 bytes)
Pages free:                                  2508908.
Pages active:                                2436202.
Pages inactive:                              2336582.
Pages speculative:                             97304.
Pages throttled:                                   0.
")

(defparameter *ps-text*
  "    1     0 root             03-16:08:45 /sbin/launchd
  262     1 take             01-03:29:29 /usr/bin/some  tool --flag
  900   262 take                   05:07 zsh
")

(defparameter *proc-net-tcp-text*
  "  sl  local_address rem_address   st tx_queue rx_queue tr tm->when retrnsmt   uid  timeout inode
   0: 0100007F:0277 00000000:0000 0A 00000000:00000000 00:00000000 00000000     0        0 21342 1 0000000000000000 100 0 0 10 0
   1: 00000000:1F90 00000000:0000 0A 00000000:00000000 00:00000000 00000000  1000        0 55501 1 0000000000000000 100 0 0 10 0
   2: 0100007F:0277 0100007F:D2A4 01 00000000:00000000 00:00000000 00000000     0        0 0 1 0000000000000000 20 4 30 10 -1
")

(defparameter *proc-net-tcp6-text*
  "  sl  local_address                         remote_address                        st tx_queue rx_queue tr tm->when retrnsmt   uid  timeout inode
   0: 00000000000000000000000001000000:0277 00000000000000000000000000000000:0000 0A 00000000:00000000 00:00000000 00000000     0        0 21343 1 0000000000000000 100 0 0 10 0
   1: 00000000000000000000000000000000:1F90 00000000000000000000000000000000:0000 0A 00000000:00000000 00:00000000 00000000  1000        0 55502 1 0000000000000000 100 0 0 10 0
")

(defparameter *lsof-text*
  "p23148
cqemu-system-aarch64
f13
tIPv4
n*:31022
p31635
cworkerd
f20
tIPv4
n127.0.0.1:8799
f21
tIPv6
n[::1]:8799
f22
tIPv6
n*:8800
")

(defun tcp-row (local &key (state "0A") (inode "7"))
  "A /proc/net/tcp row whose local address is LOCAL."
  (format nil "   0: ~A 00000000:0000 ~A 00000000:00000000 00:00000000 00000000     0        0 ~A 1 0 100 0 0 10 0"
          local state inode))

(defun tcp-table (&rest rows)
  (format nil "  sl  local_address rem_address   st~%~{~A~%~}" rows))

(describe "aitools.env.domain host parsers on malformed input"
  (cl-weave:it-property "keeps a generated valid ps row while skipping malformed rows"
    ((pid (cl-weave:gen-integer :min 1 :max 99999))
     (seconds (cl-weave:gen-integer :min 0 :max 59)))
  (expect (mapcar (lambda (row) (list (getf row :pid) (getf row :elapsed-seconds)))
                  (parse-ps-output
                   (format nil " 12~%x 1 u 00:01 cmd~%7 y u 00:01 cmd~%8 1 u later cmd~%~D 1 u 00:~2,'0D ok~%"
                           pid seconds)))
          :to-equal (list (list pid seconds))))

  (it-each (("1 systemd S 0 1") ("1 )systemd( S 0 1") ("x (init) S 0 1 1 0 -1 4194560 1 0 0 0 1 1 0 0 20 0 1 0 5 1 1")
            ("1 (init) S 0 1"))
      "ignores the /proc/<pid>/stat text ~S"
      (text)
    (expect (parse-proc-stat-process text) :to-be nil))

  (it-each (("00000000:1F9G" "a non-hex port")
            ("0000000:1F90" "a short IPv4 address")
            ("0000000Z:1F90" "a non-hex IPv4 word")
            ("0000000１:1F90" "a fullwidth digit, which DIGIT-CHAR-P would accept")
            ("000000001F90" "no port separator"))
      "skips a LISTEN row with ~S (~A)"
      (local reason)
    (declare (ignore reason))
    (expect (parse-proc-net-tcp (tcp-table (tcp-row local) (tcp-row "0100007F:0050")) :ipv4)
            :to-equal '((:address "127.0.0.1" :port 80 :inode 7))))

  (cl-weave:it-property "keeps a generated valid TCP row while skipping short and invalid inode rows"
    ((port (cl-weave:gen-integer :min 0 :max 65535))
     (inode (cl-weave:gen-integer :min 0 :max 1000000)))
  (let ((local (format nil "0100007F:~4,'0X" port)))
    (expect (parse-proc-net-tcp
             (tcp-table "   0: 0100007F:0050 00000000:0000 0A"
                        (tcp-row local :inode "x")
                        (tcp-row local :inode (format nil "~D" inode))) :ipv4)
            :to-equal (list (list :address "127.0.0.1" :port port :inode inode)))))

  (it-each (("0000000000000000000000000100000:0050" "a short IPv6 address")
            ("000000000000000000000000010000ZZ:0050" "a non-hex IPv6 word"))
      "skips an IPv6 LISTEN row with ~S (~A)"
      (local reason)
    (declare (ignore reason))
    (expect (parse-proc-net-tcp (tcp-table (tcp-row local)) :ipv6) :to-equal '()))

  (cl-weave:it-property "keeps a generated lsof host and port while skipping malformed addresses"
    ((pid (cl-weave:gen-integer :min 1 :max 99999))
     (port (cl-weave:gen-integer :min 0 :max 65535))
     (host (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "abcxyz")))
  (expect (parse-lsof-listen
           (format nil "p~D~%cd~%~%f3~%tIPv4~%n~A:~D~%nlocalhost~%nhost:port~%"
                   pid host port))
          :to-equal (list (list :address host :port port :pid pid :command "d")))))
