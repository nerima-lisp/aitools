(in-package #:aitools.text.test)

(describe "aitools.text.application call-with-sniffed-octets/k"
  (it-property "reads generated text through READ-SNIFFED past the prefix"
    ((size (gen-integer :min 8193 :max 16000)))
    (let ((reads (list nil))
          (bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65)))
      (expect (sniffed-outcome (fake-source `(("/t" . ,bytes)) reads) "/t")
              :to-equal (list :text size))
      (expect (reverse (car reads)) :to-equal '((:open "/t") (:rest "/t")))))

  (it-property "stops binary and over-limit generated files at the prefix"
    ((size (gen-integer :min 8193 :max 20000))
     (position (gen-integer :min 0 :max 8191)))
    (let ((bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65))
          (reads (list nil)))
      (setf (aref bytes position) 0)
      (expect (sniffed-outcome (fake-source `(("/b" . ,bytes)) reads) "/b")
              :to-equal (list :binary 8192 size))
      (setf (aref bytes position) 65)
      (expect (sniffed-outcome (fake-source `(("/b" . ,bytes)) reads) "/b" :max-bytes (1- size))
              :to-equal (list :too-large size))
      (expect (sniffed-outcome (fake-source `(("/b" . ,bytes)) reads) "/b" :max-bytes size)
              :to-equal (list :text size))
      (expect (reverse (car reads))
              :to-equal '((:open "/b") (:open "/b") (:open "/b") (:rest "/b")))))

  (it-property "ignores generated binary positions beyond the sniff prefix"
    ((suffix-size (gen-integer :min 1 :max 8000))
     (position (gen-integer :min 0 :max 7999)))
    (let* ((size (+ 8192 suffix-size))
           (bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65))
           (offset (+ 8192 (mod position suffix-size))))
      (setf (aref bytes offset) 0)
      (expect (sniffed-outcome (fake-source `(("/n" . ,bytes))) "/n")
              :to-equal (list :text size))))

  (it-property "reports generated missing and unreadable paths"
    ((name (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "abcxyz012")))
    (let* ((missing (concatenate 'string "/missing-" name))
           (locked (concatenate 'string "/locked-" name))
           (reads (list nil))
           (source (fake-source '() reads locked)))
      (expect (sniffed-outcome source missing) :to-equal (list :missing missing))
      (expect (sniffed-outcome source locked) :to-equal (list :unreadable locked))
      (expect (reverse (car reads)) :to-equal (list (list :open missing) (list :open locked)))))

  (it "enumerates fake-source prefix lengths and continuation decisions"
    (let ((sample (string-bytes "tiny")))
      (loop for size from 0 to (length sample) do
        (dolist (count '(0 1 2 3 4 5 8192))
          (dolist (continue '(nil t))
            (let* ((bytes (subseq sample 0 size))
                   (reads (list nil))
                   (seen-prefix nil)
                   (seen-size nil)
                   (reader (cl-boundary-kit:boundary-context-require
                            (fake-source `(("/s" . ,bytes)) reads) :text-read-sniffed))
                   (result (funcall reader "/s" count
                                    (lambda (prefix length)
                                      (setf seen-prefix prefix seen-size length)
                                      continue)))
                   (prefix (subseq bytes 0 (min count size))))
              (expect seen-prefix :to-equalp prefix)
              (expect seen-size :to-be size)
              (expect result :to-equalp (if continue bytes prefix))
              (expect (reverse (car reads))
                      :to-equal (if (and continue (<= count size))
                                    '((:open "/s") (:rest "/s"))
                                    '((:open "/s"))))))))))

  (it-property "fails fast when a size limit lacks an on-too-large continuation for generated sizes"
    ((size (gen-integer :min 1 :max 1000)))
    (let* ((bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65))
           (result (handler-case
                       (call-with-sniffed-octets/k
                        (fake-source `(("/large" . ,bytes))) "/large"
                        :max-bytes (1- size)
                        :on-text (lambda (octets) (declare (ignore octets)) :text)
                        :on-binary (lambda (prefix length) (declare (ignore prefix length)) :binary)
                        :on-missing (lambda (path) (declare (ignore path)) :missing)
                        :on-unreadable (lambda (path) (declare (ignore path)) :unreadable))
                     (error (condition) (princ-to-string condition)))))
      (expect result :to-equal (format nil "No :ON-TOO-LARGE continuation was supplied for ~D bytes" size))))
  (it-property "fails fast when a text-file size limit lacks an on-too-large continuation for generated sizes"
    ((size (gen-integer :min 1 :max 1000)))
    (let* ((bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65))
           (result (handler-case
                       (call-with-text-file/k
                        (fake-source `(("/large" . ,bytes))) "/large"
                        :max-bytes (1- size)
                        :on-text (lambda (octets layout) (declare (ignore octets layout)) :text)
                        :on-binary (lambda (prefix length) (declare (ignore prefix length)) :binary)
                        :on-missing (lambda (path) (declare (ignore path)) :missing))
                     (error (condition) (princ-to-string condition)))))
      (expect result :to-equal (format nil "No :ON-TOO-LARGE continuation was supplied for ~D bytes" size))))
  (it "classifies bytes immediately before and after the sniff boundary"
    (dolist (position '(8191 8192))
      (let ((bytes (make-array 8193 :element-type '(unsigned-byte 8) :initial-element 65)))
        (setf (aref bytes position) 0)
        (expect (sniffed-outcome (fake-source `(("/n" . ,bytes))) "/n")
                :to-equal (if (= position 8191) '(:binary 8192 8193) '(:text 8193)))))))

(describe "aitools.text.application composed sniffed-read fallback"
  (it-property "forwards a generated limit when a file grows"
    ((limit (gen-integer :min 8192 :max 16000)))
    (let* ((bytes (make-array (1+ limit) :element-type '(unsigned-byte 8) :initial-element 65))
           (read-arguments nil)
           (boundaries
             (composed-source
              (lambda (path) (declare (ignore path)) limit)
              (lambda (path count) (declare (ignore path)) (subseq bytes 0 (min count (length bytes))))
              (lambda (path &rest arguments)
                (declare (ignore path))
                (setf read-arguments arguments)
                (values nil :too-large)))))
      (expect (sniffed-outcome boundaries "/grown" :max-bytes limit)
              :to-equal (list :too-large (1+ limit)))
      (expect read-arguments :to-equal (list :max-bytes limit))))
  (it-property "reads generated unbounded text after the prefix"
    ((size (gen-integer :min 8192 :max 16000)))
    (let* ((bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65))
           (arguments :not-called)
           (boundaries
             (composed-source
              (lambda (path) (declare (ignore path)) size)
              (lambda (path count) (declare (ignore path)) (subseq bytes 0 (min count size)))
              (lambda (path &rest received)
                (declare (ignore path))
                (setf arguments received)
                bytes))))
      (expect (sniffed-outcome boundaries "/unbounded") :to-equal (list :text size))
      (expect arguments :to-be nil)))
  (it "classifies short, binary, missing, and unreadable fallback reads"
    (let* ((file-size-value 4)
           (prefix-problem nil)
           (bytes (make-array 5 :element-type '(unsigned-byte 8) :initial-element 65))
           (read-arguments nil)
           (boundaries
             (composed-source
              (lambda (path) (declare (ignore path)) file-size-value)
              (lambda (path count)
                (declare (ignore path))
                (if prefix-problem
                    (values nil prefix-problem)
                    (subseq bytes 0 (min count (length bytes)))))
              (lambda (path &rest arguments)
                (declare (ignore path))
                (setf read-arguments arguments)
                bytes))))
      (expect (sniffed-outcome boundaries "/prefix-grown" :max-bytes 4)
              :to-equal (list :too-large 5))
      (expect read-arguments :to-be nil)
      (setf (aref bytes 0) 0 file-size-value 5)
      (expect (sniffed-outcome boundaries "/binary" :max-bytes 4)
              :to-equal (list :binary 5 5))
      (setf bytes (make-array 2 :element-type '(unsigned-byte 8) :initial-element 65)
            file-size-value 2)
      (expect (sniffed-outcome boundaries "/short" :max-bytes 4)
              :to-equal (list :text 2))
      (setf file-size-value nil)
      (expect (sniffed-outcome boundaries "/missing" :max-bytes 4)
              :to-equal (list :missing "/missing"))
      (setf file-size-value 2 prefix-problem :unreadable)
      (expect (sniffed-outcome boundaries "/unreadable" :max-bytes 4)
              :to-equal (list :unreadable "/unreadable"))))
  (it "handles composed reads at the sniff boundary"
    (dolist (limit '(8191 8192 8193))
      (let* ((bytes (make-array (1+ limit) :element-type '(unsigned-byte 8) :initial-element 65))
             (boundaries
               (composed-source
                (lambda (path) (declare (ignore path)) limit)
                (lambda (path count) (declare (ignore path)) (subseq bytes 0 (min count (length bytes))))
                (lambda (path &rest arguments)
                  (declare (ignore path arguments))
                  (values nil :too-large)))))
        (expect (sniffed-outcome boundaries "/grown" :max-bytes limit)
                :to-equal (list :too-large (1+ limit)))))))
