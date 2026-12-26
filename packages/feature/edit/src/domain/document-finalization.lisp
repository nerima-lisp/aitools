(in-package #:aitools.edit.domain)

(defun document-with-eol (document eol)
  "Every terminator rewritten as EOL (`transform --op eol-lf|eol-crlf`)."
  (%make-text-document (text-document-lines document)
                       (map 'simple-vector
                            (lambda (terminator)
                              (if (plusp (length terminator))
                                  eol
                                  ""))
                            (text-document-terminators document))
                       (text-document-bom-p document)
                       eol))

(defun document-with-final-newline (document final-newline)
  (let ((count (document-line-count document)))
    (if (zerop count)
        document
        (let ((terminators (copy-seq (text-document-terminators document))))
          (setf (svref terminators (1- count)) (if final-newline
                                                   (text-document-eol document)
                                                   ""))
          (%rebuild document (text-document-lines document) terminators)))))

(defun document-without-bom (document)
  (%rebuild document (text-document-lines document) (text-document-terminators document) :bom-p nil))

(defun document-with-lines (document lines)
  "DOCUMENT with its lines replaced one for one by LINES (same count), every
terminator kept."
  (%rebuild document lines (text-document-terminators document)))

(defun %join-octets (blocks)
  (let ((octets (make-array (reduce #'+ blocks :key #'length) :element-type '(unsigned-byte 8)))
        (offset 0))
    (dolist (part blocks octets)
      (replace octets part :start1 offset)
      (incf offset (length part)))))

(defun render-document (document)
  "The document's bytes: BOM, then each line and its terminator. The text is
encoded through one bounded buffer, so neither a second string of the whole
text nor anything per line is allocated."
  (let* ((lines (text-document-lines document))
         (terminators (text-document-terminators document))
         (buffer (make-string (min 65536
                                   (+ (reduce #'+ lines :key #'length)
                                      (reduce #'+ terminators :key #'length)))))
         (used 0)
         (blocks (if (text-document-bom-p document)
                     (list +utf8-bom+)
                     '())))
    (declare (type (simple-array character (*)) buffer)
             (type (integer 0 65536) used))
    (labels ((flush ()
               (push (aitools.text.domain:encode-utf8 buffer :end used) blocks)
               (setf used 0))
             (put (string)
               (declare (type string string))
               (loop for char across string
                     do (when (= used (length buffer))
                          (flush))
                        (setf (schar buffer used) char)
                        (incf used))))
      (loop for line across lines
            for terminator across terminators
            do (put line)
               (put terminator))
      (flush))
    (%join-octets (nreverse blocks))))
