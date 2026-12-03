;;;;
;;;; The text read flow over an in-memory TEXT-SOURCE: binary decided from
;;;; the first 8 KiB, before the rest of the file is read.
(in-package #:aitools.text.test)

(defun fake-source (files &optional reads (unreadable-path "/locked"))
  "A direct text boundary context over FILES, an alist of (path . octets)."
  (flet ((lookup (path) (cdr (assoc path files :test (function string=))))
         (note (operation path) (when reads (push (list operation path) (car reads)))))
    (cl-boundary-kit:make-boundary-context
     :text-read-sniffed
     (lambda (path count continue-p &key max-bytes)
       (note :open path)
       (let ((bytes (lookup path)))
         (if (null bytes)
             (values nil (and (string= path unreadable-path) :unreadable))
             (let* ((read-count (if max-bytes (min count (1+ max-bytes)) count))
                    (prefix (subseq bytes 0 (min read-count (length bytes))))
                    (continue (funcall continue-p prefix (length bytes))))
               (cond ((not continue) prefix)
                     ((and max-bytes (> (length bytes) max-bytes))
                      (values nil :too-large))
                     ((= (length prefix) read-count)
                      (note :rest path)
                      bytes)
                     (t prefix)))))))))
(defun composed-source (file-size read-prefix read-octets)
  (cl-boundary-kit:make-boundary-context
   :text-file-size file-size
   :text-read-prefix read-prefix
   :text-read-octets read-octets))

(defun read-outcome (source path &key max-bytes)
  (call-with-text-file/k source path
                         :max-bytes max-bytes
                         :on-text (lambda (bytes layout) (list :text (length bytes) (text-layout-line-ending layout)))
                         :on-binary (lambda (prefix size) (list :binary (length prefix) size))
                         :on-missing (lambda (path) (list :missing path))
                         :on-unreadable (lambda (path) (list :unreadable path))
                         :on-too-large (lambda (size) (list :too-large size))))

(describe "aitools.text.application call-with-text-file/k"
  (it-property "returns generated text with its CRLF layout"
    ((text (cl-weave:gen-string :min-length 0 :max-length 128 :alphabet "abc XYZ")))
    (let* ((bytes (string-bytes (format nil "~A~C~%" text #\Return)))
           (outcome (read-outcome (fake-source `(("/a" . ,bytes))) "/a")))
      (expect outcome :to-equal (list :text (length bytes) :crlf))))

  (it-property "decides binary from generated prefix positions without reading the rest"
    ((size (gen-integer :min 8193 :max 20000))
     (position (gen-integer :min 0 :max 8191)))
    (let* ((bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65))
           (reads (list nil)))
      (setf (aref bytes position) 0)
      (expect (read-outcome (fake-source `(("/b" . ,bytes)) reads) "/b")
              :to-equal (list :binary 8192 size))
      (expect (car reads) :to-equal '((:open "/b")))))

  (it-property "reads generated text fully after sniffing"
    ((size (gen-integer :min 0 :max 16000)))
    (let ((reads (list nil))
          (bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65)))
      (expect (read-outcome (fake-source `(("/s" . ,bytes)) reads) "/s")
              :to-equal (list :text size :none))
      (expect (reverse (car reads))
              :to-equal (if (>= size 8192)
                            '((:open "/s") (:rest "/s"))
                            '((:open "/s"))))))

  (it-property "rejects generated text exceeding MAX-BYTES"
    ((size (gen-integer :min 1 :max 16000)))
    (let ((bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65)))
      (expect (read-outcome (fake-source `(("/c" . ,bytes))) "/c" :max-bytes (1- size))
              :to-equal (list :too-large size))
      (expect (read-outcome (fake-source `(("/c" . ,bytes))) "/c" :max-bytes size)
              :to-equal (list :text size :none))))

  (it-property "reports unreadable generated paths and falls back to missing"
    ((name (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abcxyz012")))
    (let* ((path (concatenate 'string "/locked-" name))
           (source (fake-source '() nil path)))
      (expect (read-outcome source path) :to-equal (list :unreadable path))
      (expect (call-with-text-file/k source path
                                    :on-text (lambda (octets layout) (declare (ignore octets layout)) :text)
                                    :on-binary (lambda (prefix size) (declare (ignore prefix size)) :binary)
                                    :on-missing (lambda (missing) (list :missing missing)))
              :to-equal (list :missing path))))
  (it "reads through each sniff boundary"
    (dolist (size '(0 1 8191 8192 8193))
      (let ((reads (list nil))
            (bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65)))
        (expect (read-outcome (fake-source `(("/s" . ,bytes)) reads) "/s")
                :to-equal (list :text size :none))
        (expect (reverse (car reads))
                :to-equal (if (>= size 8192)
                              '((:open "/s") (:rest "/s"))
                              '((:open "/s")))))))
  (it "reports an absent file"
    (expect (read-outcome (fake-source '()) "/none") :to-equal '(:missing "/none")))
  (it "accepts and rejects small size boundaries"
    (loop for size from 0 to 2 do
      (let ((bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65)))
        (expect (read-outcome (fake-source `(("/c" . ,bytes))) "/c" :max-bytes size)
                :to-equal (list :text size :none))
        (when (plusp size)
          (expect (read-outcome (fake-source `(("/c" . ,bytes))) "/c" :max-bytes (1- size))
                  :to-equal (list :too-large size)))))))

(defun sniffed-outcome (source path &key max-bytes)
  (call-with-sniffed-octets/k source path
                              :max-bytes max-bytes
                              :on-text (lambda (bytes) (list :text (length bytes)))
                              :on-binary (lambda (prefix size) (list :binary (length prefix) size))
                              :on-missing (lambda (path) (list :missing path))
                              :on-unreadable (lambda (path) (list :unreadable path))
                              :on-too-large (lambda (size) (list :too-large size))))

(describe "aitools.text.application bounded growth"
  (it-property "reports the first excess byte when generated text grows after fstat"
    ((limit (gen-integer :min 8192 :max 16000)))
    (let* ((bytes (make-array (1+ limit) :element-type '(unsigned-byte 8) :initial-element 65))
           (received-limit nil)
           (boundaries
             (cl-boundary-kit:make-boundary-context
              :text-read-sniffed
              (lambda (path count continue-p &key max-bytes)
                (declare (ignore path))
                (setf received-limit max-bytes)
                (let* ((prefix (subseq bytes 0 (min count (length bytes))))
                       (continue (funcall continue-p prefix limit)))
                  (cond ((not continue) prefix)
                        ((and max-bytes (> (length bytes) max-bytes))
                         (values nil :too-large))
                        ((= (length prefix) count) bytes)
                        (t prefix)))))))
      (expect (sniffed-outcome boundaries "/grown" :max-bytes limit)
              :to-equal (list :too-large (1+ limit)))
      (expect received-limit :to-be limit)))
  (it "reports growth at the sniff boundary"
    (let* ((limit 8192)
           (bytes (make-array (1+ limit) :element-type '(unsigned-byte 8) :initial-element 65))
           (boundary
             (cl-boundary-kit:make-boundary-context
              :text-read-sniffed
              (lambda (path count continue-p &key max-bytes)
                (declare (ignore path))
                (let ((prefix (subseq bytes 0 (min count (length bytes)))))
                  (if (funcall continue-p prefix limit)
                      (if (> (length bytes) max-bytes) (values nil :too-large) bytes)
                      prefix))))))
      (expect (sniffed-outcome boundary "/grown" :max-bytes limit)
              :to-equal (list :too-large (1+ limit))))))

(describe "aitools.text.infrastructure make-host-text-source"
  (it "provides all file operations as boundary keys"
    (let ((context (aitools.text.infrastructure:make-host-text-source)))
      (dolist (key (list :text-file-size
                         :text-read-prefix
                         :text-read-octets
                         :text-call-with-chunks
                         :text-read-sniffed
                         :text-read-range))
        (expect (cl-boundary-kit:boundary-context-present-p context key) :to-be t)))))

