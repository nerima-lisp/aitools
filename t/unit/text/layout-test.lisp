;;;;
;;;; Byte-level text facts: binary sniffing, BOM, line endings, final
;;;; newline, and the line model that keeps a BOM out of line 1.
(in-package #:aitools.text.test)

(defun collect-lines (bytes &rest keys)
  (let ((lines '()))
    (apply #'map-lines (lambda (line start end)
                         (push (list line (map 'string #'code-char (subseq bytes start end))) lines)
                         nil)
           bytes keys)
    (nreverse lines)))

(describe "aitools.text.domain binary sniffing"
  (it-property "detects a NUL at any generated position inside the requested range"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 60 :alphabet "abcXYZ"))
     (suffix (cl-weave:gen-string :min-length 0 :max-length 60 :alphabet "defUVW")))
    (let* ((plain (string-bytes (concatenate 'string prefix suffix)))
           (bytes (join-octets (string-bytes prefix) (octets 0) (string-bytes suffix)))
           (position (length prefix)))
      (expect (binary-octets-p plain) :to-be nil)
      (expect (binary-octets-p bytes) :to-be t)
      (expect (binary-octets-p bytes :start (1+ position)) :to-be nil)
      (expect (binary-octets-p bytes :end position) :to-be nil)
      (expect (binary-octets-p bytes :start position :end (1+ position)) :to-be t)))
  (it "checks the 8 KiB boundary"
    (let ((bytes (make-array 8193 :element-type '(unsigned-byte 8) :initial-element 65)))
      (fill bytes 0 :start 8192 :end 8193)
      (expect (binary-octets-p bytes) :to-be nil)
      (fill bytes 0 :start 8191 :end 8192)
      (expect (binary-octets-p bytes) :to-be t))))

(describe "aitools.text.domain layout"
  (it-property "detects generated line endings and final newlines with and without a BOM"
    ((input (cl-weave:gen-string :min-length 0 :max-length 50
                                 :alphabet (format nil "ab漢~C~C" #\Return #\Newline))))
    (let* ((has-lf nil)
           (has-crlf nil)
           (final-newline (and (plusp (length input))
                               (char= (char input (1- (length input))) #\Newline))))
      (loop for i below (length input)
            when (char= (char input i) #\Newline)
              do (if (and (plusp i) (char= (char input (1- i)) #\Return))
                     (setf has-crlf t)
                     (setf has-lf t)))
      (let* ((expected (cond ((and has-lf has-crlf) :mixed) (has-lf :lf) (has-crlf :crlf) (t :none)))
             (bytes (string-bytes input))
             (plain (detect-text-layout bytes))
             (bom (detect-text-layout (join-octets (octets #xEF #xBB #xBF) bytes))))
        (expect (text-layout-bom-p plain) :to-be nil)
        (expect (text-layout-bom-p bom) :to-be t)
        (expect (text-layout-line-ending plain) :to-be expected)
        (expect (text-layout-line-ending bom) :to-be expected)
        (expect (text-layout-final-newline-p plain) :to-be final-newline)
        (expect (text-layout-final-newline-p bom) :to-be final-newline))))
  (it "classifies every sequence of up to three LF, CRLF, and lone CR endings"
    (loop for length from 0 to 3
          do (loop for number below (expt 3 length)
                   for choices = (loop for i below length
                                       collect (nth (mod (floor number (expt 3 i)) 3)
                                                    '(:lf :crlf :cr)))
                   for text = (with-output-to-string (out)
                                (write-char #\a out)
                                (dolist (choice choices)
                                  (ecase choice
                                    (:lf (write-char #\Newline out))
                                    (:crlf (write-char #\Return out) (write-char #\Newline out))
                                    (:cr (write-char #\Return out)))
                                  (write-char #\a out)))
                   for lf = (member :lf choices)
                   for crlf = (member :crlf choices)
                   for expected = (cond ((and lf crlf) :mixed) (lf :lf) (crlf :crlf) (t :none))
                   do (expect (line-ending-style (string-bytes text)) :to-be expected)))
    (expect (utf8-bom-length (octets #xEF #xBB)) :to-be 0)))

(describe "aitools.text.domain lines"
  (it-property "walks generated LF and CRLF lines"
    ((first (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "oneabc"))
     (second (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "twodef"))
     (third (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "threg")))
    (let ((bytes (string-bytes (format nil "~A~C~%~A~%~A" first #\Return second third))))
      (expect (collect-lines bytes) :to-equal (list (list 1 first) (list 2 second) (list 3 third)))
      (expect (count-lines bytes) :to-be 3)))
  (it "counts empty input, empty lines, and terminated and unterminated lines"
    (expect (count-lines (octets)) :to-be 0)
    (expect (count-lines (string-bytes (format nil "a~%b~%"))) :to-be 2)
    (expect (count-lines (string-bytes (format nil "a~%b"))) :to-be 2)
    (expect (collect-lines (string-bytes (format nil "~%~%")))
            :to-equal '((1 "") (2 ""))))

  (it-property "keeps the BOM out of the first generated line"
    ((first (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "first abc"))
     (second (cl-weave:gen-string :min-length 1 :max-length 30 :alphabet "second xyz")))
    (let ((bytes (join-octets (octets #xEF #xBB #xBF)
                              (string-bytes (format nil "~A~%~A" first second)))))
      (expect (collect-lines bytes :start (utf8-bom-length bytes))
              :to-equal (list (list 1 first) (list 2 second)))))

  (it "stops at every requested line from 1 through 20"
    (let ((bytes (string-bytes (format nil "~{~A~%~}" (make-list 21 :initial-element "a")))))
      (loop for stop from 1 to 20
            do (let ((seen 0))
                 (expect (map-lines (lambda (line start end)
                                      (declare (ignore start end))
                                      (setf seen line)
                                      (when (= line stop) :stop))
                                    bytes)
                         :to-be stop)
                 (expect seen :to-be stop)))))

  (it-property "runs DO-LINES over each generated line"
    ((first (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abcXYZ"))
     (second (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "defUVW")))
    (let ((total 0) (bytes (string-bytes (format nil "~A~%~A~%" first second))))
      (do-lines ((line start end) bytes)
        (incf total (- end start))
        nil)
      (expect total :to-be (+ (length first) (length second)))))
  (it "expands DO-LINES"
    (multiple-value-bind (expansion expanded-p)
        (macroexpand-1 '(do-lines ((line start end) octets) nil))
      (expect expanded-p :to-be-truthy)
      (expect expansion :to-be-truthy)))

  (it-property "indexes generated lines and subranges by number"
    ((first (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "zerontw"))
     (second (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "zerontw"))
     (third (cl-weave:gen-string :min-length 1 :max-length 20 :alphabet "zerontw")))
    (let* ((bytes (string-bytes (format nil "~A~C~%~A~%~A" first #\Return second third)))
           (index (build-line-index bytes))
           (range-start (+ (length first) 2))
           (range-index (build-line-index bytes :start range-start :end (length bytes))))
      (expect (line-index-count index) :to-be 3)
      (expect (multiple-value-list (line-index-bounds index bytes 1))
              :to-equal (list 0 (length first)))
      (multiple-value-bind (start end) (line-index-bounds index bytes 3)
        (expect (map 'string #'code-char (subseq bytes start end)) :to-equal third))
      (expect (line-index-bounds index bytes 4) :to-be nil)
      (expect (line-index-count range-index) :to-be 2)
      (expect (multiple-value-list (line-index-bounds range-index bytes 1))
              :to-equal (list range-start (+ range-start (length second))))))
  (it "indexes an empty byte range as no lines"
    (let ((bytes (string-bytes "abc")))
      (loop for position from 0 to (length bytes)
            do (expect (line-index-count (build-line-index bytes :start position :end position))
                       :to-be 0)))))

(defun %count-line-bytes (bytes)
  (let ((total 0))
    (declare (type fixnum total))
    (do-lines ((line start end) bytes)
      (incf total (- end start))
      nil)
    total))

(describe "aitools.text.domain line walk allocation"
  (it "allocates less than one byte per line walked"
    ;; GET-BYTES-CONSED advances in allocation-region steps, so the bound is
    ;; per line rather than zero: 100000 lines consing even one cons each
    ;; would exceed it sixteenfold.
    (let ((bytes (make-array 400000 :element-type '(unsigned-byte 8) :initial-element 97)))
      (loop for i from 3 below 400000 by 4 do (setf (aref bytes i) 10))
      (%count-line-bytes bytes)
      (let* ((before (sb-ext:get-bytes-consed))
             (total (%count-line-bytes bytes))
             (consed (- (sb-ext:get-bytes-consed) before)))
        (expect total :to-be 300000)
        (expect consed :to-be-less-than 100000)))))

(describe "aitools.text.domain layout at range edges"
  (it "counts a line feed at START as LF, not CRLF, even after a CR outside the range"
    (expect (line-ending-style (octets 10)) :to-be :lf)
    (expect (line-ending-style (octets 13 10 10) :start 1) :to-be :lf)
    (expect (final-newline-p (octets)) :to-be-falsy)
    (expect (final-newline-p (octets 65 10) :start 2) :to-be-falsy))

  (it "counts each incomplete U+FFFD prefix while leaving a complete one genuine"
    (dolist (prefix (list "A" (concatenate 'string "A" (string (code-char #xFFFD)))))
      (loop for cutoff from 0 to 3
            for bytes = (join-octets (string-bytes prefix) (subseq (octets #xEF #xBF #xBD) 0 cutoff))
            for expected = (concatenate 'string prefix
                                        (if (zerop cutoff) "" (string (code-char #xFFFD))))
            do (multiple-value-bind (decoded errors) (decode-utf8 bytes)
                 (expect decoded :to-equal expected)
                 (expect errors :to-be (if (member cutoff '(1 2)) 1 0)))))))
(describe "aitools.text.domain layout dynamic calls"
  (it-property "keeps runtime line-ending and final-newline checks within generated ranges"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 25 :alphabet "abc"))
     (suffix (cl-weave:gen-string :min-length 0 :max-length 25 :alphabet "xyz")))
    (let* ((style (symbol-function 'line-ending-style))
           (final-newline (symbol-function 'final-newline-p))
           (bytes (join-octets (string-bytes prefix) (octets 13 10) (string-bytes suffix)))
           (start (length prefix))
           (end (+ start 2)))
      (expect (funcall style bytes :start start :end end) :to-be :crlf)
      (expect (funcall final-newline bytes :start start :end end) :to-be t)
      (expect (funcall final-newline bytes :start end :end end) :to-be nil)))
  (it "ignores line endings outside the requested range"
    (let ((bytes (octets 10 65 13 10 66 10)))
      (expect (line-ending-style bytes :start 1 :end 4) :to-be :crlf)
      (expect (final-newline-p bytes :start 1 :end 4) :to-be t)
      (expect (line-ending-style bytes :start 1 :end 2) :to-be :none)
      (expect (final-newline-p bytes :start 1 :end 2) :to-be nil))
    (expect (line-ending-style (octets 65 10 66 13 10) :end 5) :to-be :mixed)
    (expect (final-newline-p (octets 65 10 66) :start 0 :end 2) :to-be t)))
(describe "aitools.text.domain binary sniff range"
  (it "checks NUL only within the first 8 KiB of the requested range"
    (let* ((binary-p (symbol-function (quote binary-octets-p)))
           (prefix (make-array 8191 :element-type (quote (unsigned-byte 8))
                               :initial-element 65))
           (inside (join-octets prefix (octets 0 65)))
           (outside (join-octets prefix (octets 65 0))))
      (expect (funcall binary-p inside) :to-be t)
      (expect (funcall binary-p inside :end 8191) :to-be nil)
      (expect (funcall binary-p outside) :to-be nil)
      (expect (funcall binary-p outside :start 8192 :end 8193) :to-be t))))
(describe "aitools.text.domain runtime byte predicates"
  (it-property "calls the binary predicate through its runtime binding for generated ranges"
    ((prefix (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "abc"))
     (suffix (cl-weave:gen-string :min-length 0 :max-length 30 :alphabet "xyz")))
    (let* ((binary-p (fdefinition (find-symbol "BINARY-OCTETS-P" "AITOOLS.TEXT.DOMAIN")))
           (bytes (join-octets (string-bytes prefix) (octets 0) (string-bytes suffix)))
           (position (length prefix)))
      (expect (funcall binary-p bytes) :to-be t)
      (expect (funcall binary-p bytes :start position :end position) :to-be nil)
      (expect (funcall binary-p bytes :start (1+ position)) :to-be nil)))
  (it "calls line-ending and final-newline predicates through runtime bindings"
    (let* ((domain (find-package "AITOOLS.TEXT.DOMAIN"))
           (ending-style (fdefinition (find-symbol "LINE-ENDING-STYLE" domain)))
           (final-newline (fdefinition (find-symbol "FINAL-NEWLINE-P" domain))))
      (dolist (case (list (list (octets 65 10 66 10) :lf t)
                          (list (octets 65 13 10) :crlf t)
                          (list (octets 65 10 66 13 10) :mixed t)
                          (list (octets 65 13) :none nil)
                          (list (octets 65) :none nil)))
        (expect (funcall ending-style (first case)) :to-be (second case))
        (expect (funcall final-newline (first case)) :to-be (third case))))))

(describe "aitools.text.domain text-layout constructor guards"
  (it "rejects an invalid line ending"
    (let ((invalid-line-ending (read-from-string ":bad")))
      (signals type-error
        (aitools.text.domain::%make-text-layout nil invalid-line-ending nil)))))
