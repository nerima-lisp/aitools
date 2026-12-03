(in-package #:aitools.search.test)

(defun %production-stdin (limit)
  "The outcome of the production :SEARCH-READ-STDIN-OCTETS reader with LIMIT."
  (let* ((boundaries (aitools.search.composition::make-search-dependencies))
         (reader
           (cl-boundary-kit:boundary-context-require
            boundaries :search-read-stdin-octets))
         (outcome (funcall reader limit)))
    (ecase (first outcome)
      (:octets (list :octets (second outcome)))
      (:too-large (list :too-large))
      (:failure (list :failure (stringp (second outcome)))))))

(describe "aitools.search production boundaries"
  (it "reads stdin at empty, single-byte, and multi-read limits"
    (%with-temp-workspace (root)
      (let ((path (format nil "~A/in" root)))
        (dolist (size '(0 1 4095 4096 4097 10000))
          (dolist (octet '(0 255))
            (let ((bytes (make-array size :element-type '(unsigned-byte 8) :initial-element octet)))
              (%write-file path bytes)
              (aitools.test.support:with-stdin-from (path)
                (expect (%production-stdin size) :to-equalp (list :octets bytes)))
              (dolist (extra '(1 10 4096))
                (aitools.test.support:with-stdin-from (path)
                  (expect (%production-stdin (+ size extra)) :to-equalp (list :octets bytes))))
              (when (plusp size)
                (aitools.test.support:with-stdin-from (path)
                  (expect (%production-stdin (1- size)) :to-equal '(:too-large))))))))))
  (cl-weave:it-property
   "accepts generated cycling octets at the limit and rejects one byte below"
   ((size (cl-weave:gen-integer :min 1 :max 12000))
    (octet (cl-weave:gen-integer :min 0 :max 255)))
   (%with-temp-workspace (root)
     (let ((path (format nil "~A/in" root))
           (bytes (make-array size :element-type '(unsigned-byte 8))))
       (dotimes (index size)
         (setf (aref bytes index) (mod (+ octet index) 256)))
       (%write-file path bytes)
       (aitools.test.support:with-stdin-from (path)
         (expect (%production-stdin size) :to-equalp (list :octets bytes)))
       (aitools.test.support:with-stdin-from (path)
         (expect (%production-stdin (1- size)) :to-equal '(:too-large))))))
  (it "preserves cycling bytes across read boundaries"
    (%with-temp-workspace (root)
      (let ((path (format nil "~A/in" root))
            (bytes (make-array 10000 :element-type '(unsigned-byte 8))))
        (dotimes (index (length bytes))
          (setf (aref bytes index) (mod index 256)))
        (%write-file path bytes)
        (aitools.test.support:with-stdin-from (path)
          (expect (%production-stdin 10000) :to-equalp (list :octets bytes))))))
  (it "reports a standard input that cannot be read as a failure"
    (%with-temp-workspace (root)
      (aitools.test.support:with-stdin-from (root) (expect (%production-stdin 10) :to-equal '(:failure t)))))
  (it "provides raw universal time from its production clock"
    (let* ((boundaries
             (aitools.search.composition::make-search-dependencies))
           (now
             (funcall
              (cl-boundary-kit:boundary-context-require
               boundaries :search-universal-now)))
           (expected (get-universal-time)))
      (expect (<= (abs (- now expected)) 2) :to-be t))))
