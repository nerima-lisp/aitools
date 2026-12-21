(in-package #:aitools.md.test)

(describe "Markdown parser source spans"
  (progn
    (flet ((heading-structure-p (title child separator parse)
             (let* ((newline (if (zerop separator) (format nil "~C~C" #\Return #\Newline) (string #\Newline)))
                    (source (format nil "---~Atitle: demo~A---~A# ~A~Abody~A~~~~~~lisp~A# hidden~A~~~~~~~~~A## ~A~Anested~A~A~A~A===~Atail~A"
                                    newline newline newline title newline newline newline newline
                                    newline child newline newline newline title newline newline newline)))
               (multiple-value-bind (document code message offset) (funcall parse source)
                 (declare (ignore message offset))
                 (and (null code)
                      (let ((headings (aitools.md.domain:md-document-headings document)))
                        (and (equal (mapcar #'aitools.md.domain:md-heading-heading headings) (list title child title))
                             (equal (mapcar #'aitools.md.domain:md-heading-level headings) '(1 2 1))
                             (equal (mapcar #'aitools.md.domain:md-heading-line headings) '(4 9 12))
                             (equal (mapcar #'aitools.md.domain:md-heading-section headings) '(1 2 3)))))))))
      (cl-weave:it-property "selects generated ATX and setext headings outside front matter and fences"
          ((title (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "Same漢é"))
           (child (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "Child漢é"))
           (separator (cl-weave:gen-integer :min 0 :max 2)))
        (expect (heading-structure-p title child separator
                  (lambda (source)
                    (aitools.md.application::%md-parse-octets #'aitools.md.domain:parse-md-source
                      (sb-ext:string-to-octets source :external-format :utf-8))))
                :to-be-truthy))
      (it "selects generated ATX and setext headings outside front matter and fences broken ignores fences"
        (let ((broken (heading-structure-p "A" "B" 1
                        (lambda (source)
                          (aitools.md.application::%md-parse-octets #'aitools.md.domain:parse-md-source
                            (sb-ext:string-to-octets (substitute #\Space #\~ source) :external-format :utf-8))))))
          (expect broken :to-be-falsy)))))

  (progn
    (flet ((section-bytes-p (body replacement-text separator adjust-start)
             (let* ((newline (if (zerop separator) (format nil "~C~C" #\Return #\Newline) (string #\Newline)))
                    (prefix (format nil "preamble 🚀~A" newline))
                    (section (format nil "# A~A~A~A## Child~Ainside~A" newline body newline newline newline))
                    (suffix (format nil "# Next 🚀~Atail" newline))
                    (source (concatenate 'string prefix section suffix))
                    (original (sb-ext:string-to-octets source :external-format :utf-8))
                    (replacement (sb-ext:string-to-octets replacement-text :external-format :utf-8)))
               (multiple-value-bind (document code message offset)
                   (aitools.md.application::%md-parse-octets #'aitools.md.domain:parse-md-source original)
                 (declare (ignore message offset))
                 (and (null code)
                      (let ((heading (aitools.md.domain:md-document-heading document 1)))
                        (multiple-value-bind (start end) (aitools.md.domain::%section-byte-offsets source heading)
                          (and (equalp (subseq original (funcall adjust-start start) end)
                                       (sb-ext:string-to-octets section :external-format :utf-8))
                               (equalp (aitools.md.domain:splice-section-bytes document heading replacement)
                                       (sb-ext:string-to-octets (concatenate 'string prefix replacement-text suffix)
                                                                :external-format :utf-8))))))))))
      (cl-weave:it-property "maps generated UTF-8 sections to byte boundaries and splices them"
          ((body (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet *md-utf8-width-alphabet*))
           (replacement-text (cl-weave:gen-string :min-length 0 :max-length 20
                               :alphabet (concatenate 'string *md-utf8-width-alphabet* (format nil "~%~C" #\Return))))
           (separator (cl-weave:gen-integer :min 0 :max 2)))
        (expect (section-bytes-p body replacement-text separator #'identity) :to-be-truthy))
      (it "maps generated UTF-8 sections to byte boundaries and splices them broken shifts start byte"
        (let ((broken (section-bytes-p "漢" "replacement" 1 #'1+)))
          (expect broken :to-be-falsy)))))

  (cl-weave:it-property
   "reports the position of an invalid UTF-8 byte after an ASCII prefix"
   ((prefix (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "# abc"))
    (suffix (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet (format nil " abc~%"))))
   (let* ((bytes (sb-ext:string-to-octets (concatenate 'string prefix suffix) :external-format :utf-8))
          (octets (make-array (1+ (length bytes)) :element-type '(unsigned-byte 8))))
     (replace octets bytes :end2 (length prefix))
     (setf (aref octets (length prefix)) 255)
     (replace octets bytes :start1 (1+ (length prefix)) :start2 (length prefix))
     (multiple-value-bind (document code message offset)
         (aitools.md.application::%md-parse-octets #'aitools.md.domain:parse-md-source octets)
       (declare (ignore document message))
       (expect code :to-equal "input.not-utf8")
       (expect offset :to-be (length prefix)))))

  (cl-weave:it-property
   "rejects generated UTF-16 Markdown before converting source spans"
   ((title (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "UTF-16漢é")))
   (let* ((encoded (sb-ext:string-to-octets (format nil "# ~A~%body~%" title) :external-format :utf-16le))
          (octets (make-array (+ 2 (length encoded)) :element-type '(unsigned-byte 8))))
     (setf (aref octets 0) 255 (aref octets 1) 254)
     (replace octets encoded :start1 2)
     (multiple-value-bind (document code message offset)
         (aitools.md.application::%md-parse-octets #'aitools.md.domain:parse-md-source octets)
       (declare (ignore document message))
       (expect code :to-equal "input.not-utf8")
       (expect offset :to-be 0))))

  (it "accepts every nesting depth up to the limit and rejects the next depth"
    (loop for depth from 1 to (1+ cl-markdown-kit::+default-max-nesting-depth+)
          for source = (with-output-to-string (output)
                         (loop repeat depth do (write-string "> " output))
                         (write-string "nested" output))
          do (multiple-value-bind (document code message offset)
                 (aitools.md.application::%md-parse-octets
                  #'aitools.md.domain:parse-md-source
                  (sb-ext:string-to-octets source :external-format :utf-8))
               (declare (ignore document))
               (if (<= depth cl-markdown-kit::+default-max-nesting-depth+)
                   (expect code :to-be nil)
                   (progn
                     (expect code :to-equal "refusal.too-large")
                     (expect message :to-equal "maximum block nesting depth exceeded")
                     (expect offset :to-be nil))))))

  (it "accepts the input byte limit and its predecessor and rejects the next byte"
    (loop for size from (1- aitools.md.application:+md-max-input-bytes+)
            to (1+ aitools.md.application:+md-max-input-bytes+)
          for octets = (make-array size :element-type '(unsigned-byte 8) :initial-element 32)
          for called = nil
          do (multiple-value-bind (document code message offset)
                 (aitools.md.application::%md-parse-octets
                  (lambda (source original)
                    (setf called (and (= (length source) size) (eq original octets)))
                    :parsed)
                  octets)
               (expect document :to-be (if (<= size aitools.md.application:+md-max-input-bytes+) :parsed nil))
               (expect called :to-be (<= size aitools.md.application:+md-max-input-bytes+))
               (expect code :to-equal (if called nil "refusal.too-large"))
               (expect message :to-be nil)
               (expect offset :to-be nil)))))
