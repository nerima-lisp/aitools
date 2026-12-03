(in-package #:aitools.text.integration-test)

(describe "aitools text production source ranged read"
  (cl-weave:it-property "reads generated windows from sparse files"
    ((offset (cl-weave:gen-integer :min 1024 :max 67108864))
     (payload (cl-weave:gen-string :min-length 1 :max-length 32 :alphabet "abcXYZ012")))
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate 'string scratch "/sparse.bin"))
              (size (+ offset 64))
              (bytes (sb-ext:string-to-octets payload :external-format :utf-8))
              (read-range (cl-boundary-kit:boundary-context-require
                           (aitools.text.infrastructure:make-host-text-source)
                           :text-read-range)))
         (write-file path "")
         (sb-posix:truncate path size)
         (with-open-file (out (sb-ext:parse-native-namestring path) :direction :output
                              :element-type '(unsigned-byte 8) :if-exists :overwrite)
           (file-position out offset)
           (write-sequence bytes out))
         (multiple-value-bind (octets reported)
             (funcall read-range path offset (+ offset (length bytes)))
           (expect octets :to-equalp bytes)
           (expect reported :to-be size))
         (multiple-value-bind (octets reported) (funcall read-range path 0 6)
           (expect (length octets) :to-be 6)
           (expect (every #'zerop octets) :to-be t)
           (expect reported :to-be size))
         (multiple-value-bind (octets reported) (funcall read-range path (- size 2) (+ size 100))
           (expect octets :to-equalp #(0 0))
           (expect reported :to-be size)))))))
(describe "aitools text host source bounded reads"
  (cl-weave:it-property "bounds generated file growth after fstat"
    ((limit (cl-weave:gen-integer :min 150 :max 200000)))
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate 'string scratch "/changing"))
              (bytes (make-array (+ limit 50) :element-type '(unsigned-byte 8)))
              (head nil))
         (dotimes (i (length bytes)) (setf (aref bytes i) (mod (* i 7) 256)))
         (setf head (subseq bytes 0 100))
         (flet ((read-bounded (size prefix max-bytes)
                  (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
                    (unwind-protect
                         (progn
                           (when prefix (sb-posix:lseek fd (length prefix) sb-posix:seek-set))
                           (multiple-value-bind (octets problem)
                               (aitools.text.infrastructure::%read-all fd size prefix :max-bytes max-bytes)
                             (values octets problem (sb-posix:lseek fd 0 sb-posix:seek-cur))))
                      (sb-posix:close fd)))))
           (write-file path (subseq bytes 0 (1- limit)))
           (multiple-value-bind (octets problem offset) (read-bounded 100 head limit)
             (expect octets :to-equalp (subseq bytes 0 (1- limit)))
             (expect problem :to-be-falsy)
             (expect offset :to-be (1- limit)))
           (write-file path bytes)
           (expect (multiple-value-list (read-bounded 100 head limit))
                   :to-equal (list nil :too-large (1+ limit))))))))
  (cl-weave:it-property "bounds the boundary octet read before a whole-file allocation for generated lengths"
    ((size (cl-weave:gen-integer :min 1 :max 512)))
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate 'string scratch "/bounded"))
              (bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65))
              (reader (cl-boundary-kit:boundary-context-require
                       (aitools.text.infrastructure:make-host-text-source)
                       :text-read-octets)))
         (write-file path bytes)
         (expect (multiple-value-list (funcall reader path :max-bytes (1- size)))
                 :to-equal '(nil :too-large))
         (expect (funcall reader path :max-bytes size) :to-equalp bytes)))))
  (cl-weave:it-property "bounds the direct sniffed read at the first excess byte for generated lengths"
    ((size (cl-weave:gen-integer :min 1 :max 512)))
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate 'string scratch "/bounded"))
              (bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65))
              (reader (cl-boundary-kit:boundary-context-require
                       (aitools.text.infrastructure:make-host-text-source)
                       :text-read-sniffed)))
         (write-file path bytes)
         (expect (multiple-value-list (funcall reader path 8192 (constantly t) :max-bytes (1- size)))
                 :to-equal '(nil :too-large))
         (expect (funcall reader path 8192 (constantly t) :max-bytes size) :to-equalp bytes)))))
  (cl-weave:it-each ((8191) (8192) (8193))
      "bounds sniffed whole-file reads at size ~A"
      (size)
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate (quote string) scratch "/bounded"))
              (bytes (make-array size :element-type (quote (unsigned-byte 8)) :initial-element 65))
              (reader (cl-boundary-kit:boundary-context-require
                       (aitools.text.infrastructure:make-host-text-source)
                       :text-read-sniffed)))
         (write-file path bytes)
         (expect (multiple-value-list (funcall reader path 4096 (constantly t) :max-bytes (1- size)))
                 :to-equal (quote (nil :too-large)))
         (expect (funcall reader path 4096 (constantly t) :max-bytes size) :to-equalp bytes)))))
  (cl-weave:it-property "detects a whole-file growth after fstat for generated lengths"
    ((size (cl-weave:gen-integer :min 1 :max 512)))
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate 'string scratch "/grown"))
              (bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65)))
         (write-file path bytes)
         (expect
          (multiple-value-list
           (aitools.text.infrastructure::%call-with-regular-file
            path
            (lambda (fd original-size)
              (with-open-file (out (sb-ext:parse-native-namestring path)
                                   :direction :output :element-type '(unsigned-byte 8)
                                   :if-exists :append)
                (write-byte 66 out))
              (multiple-value-bind (octets problem)
                  (aitools.text.infrastructure::%read-all fd original-size nil :max-bytes original-size)
                (values octets problem original-size (sb-posix:lseek fd 0 sb-posix:seek-cur))))))
          :to-equal (list nil :too-large size (1+ size)))
         (expect (sb-posix:stat-size (sb-posix:stat path)) :to-be (1+ size))))))
  (cl-weave:it-property "does not read past a generated limit in the grown helper"
    ((limit (cl-weave:gen-integer :min 1 :max 512)))
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate 'string scratch "/grown"))
              (bytes (make-array (+ limit 50) :element-type '(unsigned-byte 8) :initial-element 65)))
         (write-file path bytes)
         (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
           (unwind-protect
                (progn
                  (expect (sb-posix:lseek fd (1+ limit) sb-posix:seek-set) :to-be (1+ limit))
                  (multiple-value-bind (octets problem)
                      (aitools.text.infrastructure::%read-grown
                       (subseq bytes 0 limit) fd (aref bytes limit) limit)
                    (expect octets :to-be-falsy)
                    (expect problem :to-be :too-large)
                    (expect (sb-posix:lseek fd 0 sb-posix:seek-cur) :to-be (1+ limit))))
             (sb-posix:close fd)))))))
  (it "accepts and rejects the small size-limit boundaries"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/small")))
         (loop for size from 0 to 2 do
           (let ((bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65)))
             (write-file path bytes)
             (dolist (key '(:text-read-octets :text-read-sniffed))
               (let ((reader (cl-boundary-kit:boundary-context-require
                              (aitools.text.infrastructure:make-host-text-source) key)))
                 (flet ((read-with-limit (limit)
                          (if (eq key :text-read-sniffed)
                              (funcall reader path 8192 (constantly t) :max-bytes limit)
                              (funcall reader path :max-bytes limit))))
                   (expect (read-with-limit size) :to-equalp bytes)
                   (when (plusp size)
                     (expect (multiple-value-list (read-with-limit (1- size)))
                             :to-equal '(nil :too-large))))))))))))
  (it "stops at the first excess byte around the buffer limit"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/boundary")))
         (dolist (limit '(65535 65536 65537))
           (let ((bytes (make-array (1+ limit) :element-type '(unsigned-byte 8) :initial-element 65)))
             (write-file path bytes)
             (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
               (unwind-protect
                    (multiple-value-bind (octets problem)
                        (aitools.text.infrastructure::%read-all fd 0 nil :max-bytes limit)
                      (expect octets :to-be nil)
                      (expect problem :to-be :too-large)
                      (expect (sb-posix:lseek fd 0 sb-posix:seek-cur) :to-be (1+ limit)))
                 (sb-posix:close fd))))))))))

