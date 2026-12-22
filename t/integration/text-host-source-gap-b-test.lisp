(in-package #:aitools.text.integration-test)

(defun gap-b-sniffed-prefix (path size count mutate)
  (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
    (unwind-protect
         (progn
           (funcall mutate path)
           (aitools.text.infrastructure::%read-sniff-prefix fd size count))
      (sb-posix:close fd))))

(describe "coverage gap b text host source sniff prefix"
  (it "shrinks a prefix when the file is shorter than its fstat size"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/shrunk")))
         (write-file path (make-array 100 :element-type '(unsigned-byte 8)
                                          :initial-element 65))
         (expect (let ((prefix
                         (gap-b-sniffed-prefix
                          path 100 8192
                          (lambda (path) (sb-posix:truncate path 50)))))
                   (and (= (length prefix) 50)
                        (every (lambda (byte) (= byte 65)) prefix))))
                 :to-be-truthy))))
  (it "returns the fstat-size prefix when EOF comes before COUNT"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/eof")))
         (write-file path (make-array 100 :element-type '(unsigned-byte 8)
                                          :initial-element 66))
         (expect (let ((prefix (gap-b-sniffed-prefix path 100 200 #'identity)))
                   (and (= (length prefix) 100)
                        (every (lambda (byte) (= byte 66)) prefix)))
                 :to-be-truthy)))))
  (it "grows the prefix after fstat until a short read returns"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/grown")))
         (write-file path (make-array 100 :element-type '(unsigned-byte 8)
                                          :initial-element 67))
         (expect (let ((prefix
                         (gap-b-sniffed-prefix
                          path 100 200
                          (lambda (path)
                            (with-open-file (out (sb-ext:parse-native-namestring path)
                                                 :direction :output :if-exists :append
                                                 :element-type '(unsigned-byte 8))
                              (write-sequence (make-array 50 :element-type '(unsigned-byte 8)
                                                             :initial-element 68) out))))))
                   (and (= (length prefix) 150)
                        (every (lambda (byte) (= byte 67)) (subseq prefix 0 100))
                        (every (lambda (byte) (= byte 68)) (subseq prefix 100))))
                 :to-be-truthy)))))
  (it "fills a grown prefix up to COUNT and exits the growth loop"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/full")))
         (write-file path (make-array 100 :element-type '(unsigned-byte 8)
                                          :initial-element 69))
         (expect (let ((prefix
                         (gap-b-sniffed-prefix
                          path 100 200
                          (lambda (path)
                            (with-open-file (out (sb-ext:parse-native-namestring path)
                                                 :direction :output :if-exists :append
                                                 :element-type '(unsigned-byte 8))
                              (write-sequence (make-array 100 :element-type '(unsigned-byte 8)
                                                              :initial-element 70) out))))))
                   (and (= (length prefix) 200)
                        (every (lambda (byte) (= byte 69)) (subseq prefix 0 100))
                        (every (lambda (byte) (= byte 70)) (subseq prefix 100))))
                 :to-be-truthy)))))
  (it "doubles a one-byte prefix repeatedly while the file grows"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/doubling")))
         (write-file path (make-array 1 :element-type '(unsigned-byte 8)
                                        :initial-element 71))
         (expect (let ((prefix
                         (gap-b-sniffed-prefix
                          path 1 20
                          (lambda (path)
                            (with-open-file (out (sb-ext:parse-native-namestring path)
                                                 :direction :output :if-exists :append
                                                 :element-type '(unsigned-byte 8))
                              (write-sequence
                               (let ((bytes (make-array 10 :element-type '(unsigned-byte 8))))
                                 (dotimes (index 10 bytes)
                                   (setf (aref bytes index) (+ 72 index))))
                               out))))))
                   (and (= (length prefix) 11)
                        (= (aref prefix 0) 71)
                        (every (lambda (index) (= (aref prefix (1+ index)) (+ 72 index)))
                               (loop for index below 10 collect index))))
                 :to-be-truthy)))))
)
