(in-package #:aitools.text.integration-test)

(describe "aitools text production source generated reads"
  (cl-weave:it-property "reads generated sizes, prefixes, whole files, and chunks"
    ((input (cl-weave:gen-string :min-length 0 :max-length 100 :alphabet "0123456789"))
     (count (cl-weave:gen-integer :min 1 :max 16)))
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/a*[b].txt")))
         (write-file path input)
         (expect (funcall (cl-boundary-kit:boundary-context-require (source) :text-file-size) path)
                 :to-be (length input))
         (expect (text (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-prefix) path count))
                 :to-equal (subseq input 0 (min count (length input))))
         (expect (text (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-octets) path))
                 :to-equal input)
         (let ((chunks '()))
           (expect (funcall (cl-boundary-kit:boundary-context-require (source) :text-call-with-chunks)
                            path count (lambda (chunk) (push (text chunk) chunks) nil))
                   :to-be-truthy)
           (expect (apply #'concatenate 'string (reverse chunks)) :to-equal input)
           (expect (mapcar #'length (reverse chunks))
                   :to-equal (loop for offset from 0 below (length input) by count
                                   collect (min count (- (length input) offset)))))))))
  (it "reads each size around the host buffer boundary"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/boundary")))
         (dolist (size '(65535 65536 65537))
           (let ((bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65)))
             (write-file path bytes)
             (expect (funcall (cl-boundary-kit:boundary-context-require (source) :text-read-octets) path)
                     :to-equalp bytes)))))))
  (it "does not invoke the chunk callback for an empty file"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/empty"))
             (calls 0))
         (write-file path "")
         (expect (funcall (cl-boundary-kit:boundary-context-require (source) :text-call-with-chunks)
                          path 4 (lambda (chunk) (declare (ignore chunk)) (incf calls)))
                 :to-be t)
         (expect calls :to-be 0)))))
  (it "classifies empty, directory and unreadable sniffed reads"
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate 'string scratch "/empty"))
              (reader (cl-boundary-kit:boundary-context-require (source) :text-read-sniffed)))
         (write-file path "")
         (expect (funcall reader path 8192 (constantly t)) :to-equalp #())
         (expect (multiple-value-list (funcall reader scratch 8192 (constantly t))) :to-equal '(nil))
         (sb-posix:chmod path 0)
         (unwind-protect
              (expect (multiple-value-list (funcall reader path 8192 (constantly t)))
                      :to-equal '(nil :unreadable))
           (sb-posix:chmod path #o600))))))
  (it "reads prefixes at each sniff boundary"
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate 'string scratch "/prefix"))
              (bytes (make-array 8193 :element-type '(unsigned-byte 8) :initial-element 65))
              (reader (cl-boundary-kit:boundary-context-require (source) :text-read-sniffed)))
         (write-file path bytes)
         (dolist (count '(8191 8192 8193))
           (expect (funcall reader path count (constantly nil))
                   :to-equalp (subseq bytes 0 count))
           (expect (funcall reader path count (constantly t))
                   :to-equalp bytes))))))
  (cl-weave:it-property "classifies generated CRLF text through the host source"
    ((input (cl-weave:gen-string :min-length 0 :max-length 40 :alphabet "abcXYZ")))
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate 'string scratch "/text"))
              (content (format nil "~A~C~%" input #\Return)))
         (write-file path content)
         (expect (aitools.text.application:call-with-text-file/k
                  (source) path
                  :on-text (lambda (bytes layout) (list :text (length bytes) (text-layout-line-ending layout)))
                  :on-binary (lambda (prefix size) (declare (ignore prefix size)) :binary)
                  :on-missing (lambda (missing) (declare (ignore missing)) :missing))
                 :to-equal (list :text (length content) :crlf))))))
  (cl-weave:it-property "classifies generated binary data through the host source"
    ((bytes (cl-weave:gen-map
             (lambda (v) (map '(simple-array (unsigned-byte 8) (*)) #'identity v))
             (cl-weave:gen-vector (cl-weave:gen-integer :min 1 :max 255) :min-length 1 :max-length 128)))
     (position (cl-weave:gen-integer :min 0 :max 127)))
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/binary"))
             (size (length bytes))
             (bytes (copy-seq bytes)))
         ;; Prevent MIME signatures at offsets zero and four while varying the other bytes.
         (setf (aref bytes 0) 1)
         (when (> size 1)
           (setf (aref bytes 1) 1))
         (when (> size 4)
           (setf (aref bytes 4) 1))
         (setf (aref bytes (mod position size)) 0)
         (write-file path bytes)
         (expect (aitools.text.application:call-with-text-file/k
                  (source) path
                  :on-text (lambda (octets layout) (declare (ignore octets layout)) :text)
                  :on-binary (lambda (prefix length) (list :binary (guess-mime prefix) length))
                  :on-missing (lambda (missing) (declare (ignore missing)) :missing))
                 :to-equal (list :binary "application/octet-stream" size))))))
  (it "classifies a missing host source path"
    (call-with-scratch-directory
     (lambda (scratch)
       (expect (aitools.text.application:call-with-text-file/k
                (source) (concatenate 'string scratch "/absent")
                :on-text (lambda (bytes layout) (declare (ignore bytes layout)) :text)
                :on-binary (lambda (prefix size) (declare (ignore prefix size)) :binary)
                :on-missing (lambda (path) (declare (ignore path)) :missing))
               :to-be :missing))))
  (it "classifies small binary inputs and known MIME signatures"
    (call-with-scratch-directory
     (lambda (scratch)
       (let ((path (concatenate 'string scratch "/binary")))
         (dolist (case (list (list #(0) "application/octet-stream")
                             (list #(1 0 2) "application/octet-stream")
                             (list #(31 139 0) "application/gzip")
                             (list #(0 0 0 12 102 116 121 112) "video/mp4")
                             (list #(0 97 115 109) "application/wasm")))
           (destructuring-bind (bytes mime) case
             (write-file path bytes)
             (expect (aitools.text.application:call-with-text-file/k
                      (source) path
                      :on-text (lambda (octets layout) (declare (ignore octets layout)) :text)
                      :on-binary (lambda (prefix size) (list :binary (guess-mime prefix) size))
                      :on-missing (lambda (missing) (declare (ignore missing)) :missing))
                     :to-equal (list :binary mime (length bytes)))))))))
  (cl-weave:it-property "reads generated files despite stale fstat sizes"
    ((size (cl-weave:gen-integer :min 0 :max 200000))
     (factor (cl-weave:gen-integer :min 1 :max 255))
     (stale-size (cl-weave:gen-integer :min 0 :max 300000))
     (prefix-size (cl-weave:gen-integer :min 0 :max 200000)))
    (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
      (dotimes (i size) (setf (aref bytes i) (mod (* i factor) 256)))
      (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate 'string scratch "/changing"))
              (head (subseq bytes 0 (min prefix-size (length bytes)))))
         (write-file path bytes)
         ;; A stale fstat size stands in for a file appended to or truncated
         ;; between fstat and read(2).
         (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
           (unwind-protect
                (progn
                  (sb-posix:lseek fd (length head) sb-posix:seek-set)
                  (expect (aitools.text.infrastructure::%read-all fd stale-size head) :to-equalp bytes))
             (sb-posix:close fd))))))))
  ;; Growth of exactly one chunk past the stale size and probe byte.
  (it "reads growth of exactly one buffer and one probe byte"
    (call-with-scratch-directory
     (lambda (scratch)
       (let* ((path (concatenate 'string scratch "/changing"))
              (bytes (make-array 65540 :element-type '(unsigned-byte 8))))
         (dotimes (i (length bytes)) (setf (aref bytes i) (mod (* i 7) 256)))
         (write-file path bytes)
         (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
           (unwind-protect
                (expect (aitools.text.infrastructure::%read-all fd 3) :to-equalp bytes)
             (sb-posix:close fd))))))))
