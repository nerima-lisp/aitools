(in-package #:aitools.text.test)

(describe "aitools.text.domain archive-entry constructor guards"
  (it "rejects a negative archive-entry size"
    (let ((invalid-size (1- (parse-integer "0"))))
      (signals type-error
        (aitools.text.domain::make-archive-entry :size invalid-size)))))

(defun text-archive-roundtrip (content format broken)
  (let* ((member (make-archive-member :name "sample.txt" :data content))
         (archive (ecase format (:tar (write-tar (list member))) (:zip (write-zip (list member)))))
         (entry (first (ecase format (:tar (read-tar-entries archive)) (:zip (read-zip-entries archive)))))
         (data (archive-entry-data archive entry)))
    (list (archive-entry-name entry) (if broken (subseq data 1) data))))

(describe "text archive encoding roundtrip"
  (flet ((archive-codec-p (original encoding format archive-operation decoder)
           (let* ((encoded (encode original encoding))
                  (bytes (coerce (first encoded) '(simple-array (unsigned-byte 8) (*))))
                  (result (funcall archive-operation bytes format)))
             (and (= (second encoded) 0)
                  (equal (funcall decoder bytes encoding) (list original 0))
                  (string= (first result) "sample.txt")
                  (equalp (second result) bytes)))))
    (it-property "text archive encoding round-trips tar zip and charsets"
        ((suffix (gen-integer :min 0 :max 99)))
      (expect
       (every (lambda (entry)
                (every (lambda (format)
                         (archive-codec-p (format nil "~A~D" (second entry) suffix) (first entry) format
                           (lambda (bytes format) (text-archive-roundtrip bytes format nil)) #'decode))
                       '(:tar :zip)))
              '((:utf-8 "日本") (:shift_jis "日本") (:euc-jp "日本")
                (:iso-8859-1 "é") (:utf-16le "日本") (:utf-16be "日本")))
       :to-be-truthy))
    (it "text archive encoding round-trips tar zip and charsets broken payload"
      (let ((broken (archive-codec-p "AB" :utf-8 :zip
                      (lambda (bytes format) (text-archive-roundtrip bytes format t)) #'decode)))
        (expect broken :to-be-falsy)))
    (it "text archive encoding round-trips tar zip and charsets broken byte order"
      (let ((broken (archive-codec-p "日本" :utf-16le :zip
                      (lambda (bytes format) (text-archive-roundtrip bytes format nil))
                      (lambda (bytes encoding) (declare (ignore encoding)) (decode bytes :utf-16be)))))
        (expect broken :to-be-falsy)))))
