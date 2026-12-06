(in-package #:aitools.search.test)

(describe "aitools.search.domain byte offsets"
  (it "finds line starts and content ends across LF, CR LF, and final lines"
    (dolist (parts '(("" "" "") ("one" "" "last") ("" "two" "") ("one" "two" "last")))
      (destructuring-bind (first second last) parts
        (let* ((octets (%bytes (format nil "~A~%~A~C~%~A" first second #\Return last)))
               (second-start (1+ (length first)))
               (third-start (+ second-start (length second) 2))
               (end (+ third-start (length last))))
          (expect (funcall (symbol-function 'aitools.search.domain::line-content-end) octets 0) :to-be (length first))
          (expect (funcall (symbol-function 'aitools.search.domain::line-content-end) octets second-start) :to-be (+ second-start (length second)))
          (expect (funcall (symbol-function 'aitools.search.domain::line-content-end) octets third-start) :to-be end)
          (expect (funcall (symbol-function 'aitools.search.domain::line-start-at) octets 0) :to-be 0)
          (expect (funcall (symbol-function 'aitools.search.domain::line-start-at) octets (1- third-start)) :to-be second-start)
          (expect (funcall (symbol-function 'aitools.search.domain::next-line-start) octets 0) :to-be second-start)
          (expect (funcall (symbol-function 'aitools.search.domain::next-line-start) octets second-start) :to-be third-start)
          (expect (funcall (symbol-function 'aitools.search.domain::next-line-start) octets third-start) :to-be end)
          (expect (aitools.search.domain::count-newlines octets 0 end) :to-be 2)
          (expect (aitools.search.domain::count-newlines octets second-start third-start) :to-be 1)))))

  (it "counts character columns at each UTF-8 byte width"
    (let* ((octets (%bytes "aé猫🚀")))
      (loop for position in '(0 1 3 6 10)
            for column from 1
            do (expect (aitools.search.domain::utf8-column octets 0 position) :to-be column))
      (loop for (position next) on '(0 1 3 6 10)
            while next
            do (expect (aitools.search.domain::next-char-boundary octets position) :to-be next))))
  (cl-weave:it-property
      "counts UTF-8 columns and advances over generated complete characters"
      ((text (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "aé猫x🚀")))
    (let ((octets (%bytes text)) (position 0))
      (loop for character across text for column from 1
            for next = (+ position (length (string-bytes (string character))))
            do (expect (aitools.search.domain::utf8-column octets 0 position) :to-be column)
            (expect (aitools.search.domain::next-char-boundary octets position) :to-be next)
            (setf position next))
      (expect (aitools.search.domain::utf8-column octets 0 position) :to-be (1+ (length text)))))

  (it "strips only a leading UTF-8 byte-order mark"
    (expect (strip-bom (coerce #(#xEF #xBB #xBF 97) '(vector (unsigned-byte 8))))
            :to-equalp (%bytes "a"))
    (dolist (bytes '(#() #(#xEF #xBB) #(97 #xEF #xBB #xBF)))
      (let ((octets (coerce bytes '(vector (unsigned-byte 8)))))
        (expect (eq (strip-bom octets) octets) :to-be t)))))
