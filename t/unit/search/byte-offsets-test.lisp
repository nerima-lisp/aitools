(in-package #:aitools.search.test)

(describe "aitools.search.domain byte offsets"
  (cl-weave:it-property
   "finds line starts and content ends across LF, CR LF, and final lines"
   ((first (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "one"))
    (second (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "two"))
    (last (cl-weave:gen-string :min-length 1 :max-length 12 :alphabet "last")))
   (let* ((octets (%bytes (format nil "~A~%~A~C~%~A" first second #\Return last)))
          (second-start (1+ (length first)))
          (third-start (+ second-start (length second) 2))
          (end (+ third-start (length last))))
     (expect (aitools.search.domain::line-content-end octets 0) :to-be (length first))
     (expect (aitools.search.domain::line-content-end octets second-start) :to-be (+ second-start (length second)))
     (expect (aitools.search.domain::line-content-end octets third-start) :to-be end)
     (expect (aitools.search.domain::line-start-at octets 0) :to-be 0)
     (expect (aitools.search.domain::line-start-at octets (1- third-start)) :to-be second-start)
     (expect (aitools.search.domain::next-line-start octets 0) :to-be second-start)
     (expect (aitools.search.domain::next-line-start octets second-start) :to-be third-start)
     (expect (aitools.search.domain::next-line-start octets third-start) :to-be end)
     (expect (aitools.search.domain::count-newlines octets 0 end) :to-be 2)
     (expect (aitools.search.domain::count-newlines octets second-start third-start) :to-be 1)))

  (it "counts character columns at each UTF-8 byte width"
    (let* ((text "aé猫🚀")
           (octets (%bytes text))
           (positions (quote (0 1 3 6 10))))
      (loop for position in positions
            for column from 1
            do (expect (aitools.search.domain::utf8-column octets 0 position) :to-be column))
      (loop for (position next) on positions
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

  (cl-weave:it-property
   "strips only a leading UTF-8 byte-order mark"
   ((text (cl-weave:gen-string :min-length 0 :max-length 20 :alphabet "aé猫")))
   (let* ((plain (%bytes text))
          (bom (concatenate (quote (vector (unsigned-byte 8))) #(#xEF #xBB #xBF) plain)))
     (expect (strip-bom bom) :to-equalp plain)
     (expect (eq (strip-bom plain) plain) :to-be t))))
