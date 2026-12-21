(in-package #:aitools.util.test)

(defun octet-run (count value)
  (make-array count :element-type '(unsigned-byte 8) :initial-element value))

(defun uuid-shape-p (uuid)
  (and (= (length uuid) 36)
       (every (lambda (index) (char= (char uuid index) #\-)) '(8 13 18 23))
       (every (lambda (char) (or (char= char #\-) (digit-char-p char 16))) uuid)
       (string= uuid (string-downcase uuid))))

(describe "aitools.util.domain uuid-v4-from-octets"
  (it-property "preserves all random bits except the version and variant"
      ((values (gen-list (gen-integer :min 0 :max 255) :min-length 16 :max-length 16)))
    (let* ((input (make-array 16 :element-type '(unsigned-byte 8) :initial-contents values))
           (before (copy-seq input))
           (uuid (uuid-v4-from-octets input))
           (hex (remove #\- uuid)))
      (expect (uuid-shape-p uuid) :to-be-truthy)
      (expect (uuid-version uuid) :to-be 4)
      (expect (uuid-variant-bits uuid) :to-be 2)
      (expect input :to-equalp before)
      (loop for index below 16
            for actual = (parse-integer hex :start (* 2 index) :end (+ 2 (* 2 index)) :radix 16)
            for expected = (aref before index)
            do (expect actual :to-be
                       (case index
                         (6 (logior #x40 (logand expected #x0f)))
                         (8 (logior #x80 (logand expected #x3f)))
                         (otherwise expected)))))))

(describe "aitools.util.domain next-uuid-v7"
  (it-property "encodes generated timestamps and orders repeated and backward clocks"
      ((timestamp (gen-integer :min 1 :max 281474976710654))
       (values (gen-list (gen-integer :min 0 :max 255) :min-length 10 :max-length 10))
       (count (gen-integer :min 2 :max 50)))
    (let* ((state (make-uuid-v7-state))
           (random (make-array 10 :element-type '(unsigned-byte 8) :initial-contents values))
           (uuids (loop repeat count collect (next-uuid-v7 state timestamp random)))
           (backward (next-uuid-v7 state (1- timestamp) random))
           (next (next-uuid-v7 state (1+ timestamp) random)))
      (expect (every #'uuid-shape-p uuids) :to-be-truthy)
      (expect (every (lambda (uuid)
                       (and (= (uuid-v7-ms uuid) timestamp)
                            (= (uuid-version uuid) 7)
                            (= (uuid-variant-bits uuid) 2)))
                     uuids)
              :to-be-truthy)
      (expect (loop for (a b) on uuids while b always (string< a b)) :to-be-truthy)
      (expect (string< (car (last uuids)) backward) :to-be-truthy)
      (expect (uuid-v7-ms backward) :to-be timestamp)
      (expect (string< backward next) :to-be-truthy)
      (expect (uuid-v7-ms next) :to-be (1+ timestamp))))

  (it "increments every counter value and borrows a millisecond at overflow"
    (loop for counter from 0 to 4095
          do (let ((state (make-uuid-v7-state))
                   (timestamp 1700000000000))
               (setf (aitools.util.domain::uuid-v7-state-last-ms state) timestamp
                     (aitools.util.domain::uuid-v7-state-counter state) counter)
               (let ((uuid (next-uuid-v7 state timestamp (octet-run 10 0))))
                 (expect (uuid-v7-ms uuid) :to-be (if (= counter 4095) (1+ timestamp) timestamp))
                 (expect (parse-integer uuid :start 15 :end 18 :radix 16)
                         :to-be (if (= counter 4095) 0 (1+ counter)))))))
  (it "encodes both 48-bit timestamp endpoints on first use"
    (dolist (timestamp '(0 281474976710655))
      (let ((uuid (next-uuid-v7 (make-uuid-v7-state) timestamp (octet-run 10 0))))
        (expect (uuid-v7-ms uuid) :to-be timestamp)
        (expect (uuid-version uuid) :to-be 7)
        (expect (uuid-variant-bits uuid) :to-be 2))))
  (it "orders 5000 consecutive values across counter overflow for both extreme seeds"
    (dolist (fill '(0 255))
      (let* ((state (make-uuid-v7-state))
             (random (octet-run 10 fill))
             (timestamp 1700000000000)
             (seed (if (zerop fill) 0 2047))
             (period (- 4096 seed))
             (previous nil))
        (loop for index below 5000
              for uuid = (next-uuid-v7 state timestamp random)
              do (when previous (expect (string< previous uuid) :to-be-truthy))
                 (expect (uuid-v7-ms uuid) :to-be (+ timestamp (floor index period)))
                 (expect (parse-integer uuid :start 15 :end 18 :radix 16)
                         :to-be (+ seed (mod index period)))
                 (setf previous uuid)))))
  (it "orders values across a five-second rollback and a high-to-low seed transition"
    (let* ((state (make-uuid-v7-state))
           (later (next-uuid-v7 state 1700000005000 (octet-run 10 255)))
           (backward (next-uuid-v7 state 1700000000000 (octet-run 10 0))))
      (expect (string< later backward) :to-be-truthy)
      (expect (uuid-v7-ms backward) :to-be 1700000005000))
    (let* ((state (make-uuid-v7-state))
           (high (next-uuid-v7 state 1700000000000 (octet-run 10 255)))
           (low (next-uuid-v7 state 1700000000001 (octet-run 10 0))))
      (expect (uuid-v7-ms high) :to-be 1700000000000)
      (expect (uuid-v7-ms low) :to-be 1700000000001)
      (expect (string< high low) :to-be-truthy))))

(describe "aitools.util.domain random-alphabet-string"
  (it "maps each octet to its alphabet character or rejects it before drawing again"
    (dolist (entry '(("hex" . "0123456789abcdef")
                     ("alnum" . "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789")
                     ("base64url" . "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_")))
      (let* ((name (car entry))
             (alphabet (cdr entry))
             (size (length alphabet))
             (limit (* size (floor 256 size))))
        (loop for octet from 0 to 255
              do (let* ((draws (list octet 0))
                        (value (random-alphabet-string name 1 (lambda () (pop draws)))))
                   (expect value :to-equal
                           (string (char alphabet (if (< octet limit) (mod octet size) 0))))
                   (expect (length draws) :to-be (if (< octet limit) 1 0))))
        (expect (random-alphabet-string name 0 (lambda () (error "unexpected draw")))
                :to-equal ""))))

  (it-property "maps generated octets, discarding values outside the sampling limit"
      ((values (gen-list (gen-integer :min 0 :max 255) :min-length 0 :max-length 500))
       (which (gen-integer :min 0 :max 2)))
    (let* ((entry (nth which '(("hex" . "0123456789abcdef")
                               ("alnum" . "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789")
                               ("base64url" . "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"))))
           (alphabet (cdr entry))
           (size (length alphabet))
           (limit (* size (floor 256 size)))
           (padding (make-list (length values) :initial-element 0))
           (accepted (remove-if-not (lambda (octet) (< octet limit)) values))
           (expected (subseq (append accepted padding) 0 (length values)))
           (draws (append (copy-list values) (copy-list padding)))
           (output (random-alphabet-string (car entry) (length values) (lambda () (pop draws)))))
      (expect output :to-equal
              (map 'string (lambda (octet) (char alphabet (mod octet size))) expected)))))

(describe "aitools.util.domain text-statistics"
  (flet ((statistics-match-p (text alter)
         (let* ((bytes (length (sb-ext:string-to-octets text :external-format :utf-8)))
                (stats (funcall alter (text-statistics text bytes)))
                (size (length text))
                (whitespace (list #\Space #\Tab #\Newline #\Return #\Page (code-char 11)))
                (words (loop for index below size for char = (char text index)
                             count (and (not (member char whitespace))
                                        (or (zerop index) (member (char text (1- index)) whitespace)))))
                (line-start 0) (lengths nil))
           (loop for index below size when (char= (char text index) #\Newline)
                 do (push (- index line-start (if (and (> index line-start) (char= (char text (1- index)) #\Return)) 1 0))
                          lengths)
                    (setf line-start (1+ index)))
           (when (< line-start size) (push (- size line-start) lengths))
           (and (eql (field stats "chars") size) (eql (field stats "bytes") bytes)
                (eql (field stats "lines") (length lengths)) (eql (field stats "words") words)
                (eql (field stats "max_line_chars") (reduce #'max lengths :initial-value 0))
                (eql (field stats "approx_tokens") (ceiling size 4))))))
  (it-property "counts generated Unicode text, whitespace, and line endings"
      ((text (cl-weave:gen-string :min-length 0 :max-length 100
                                  :alphabet (format nil "ab é~C~C~C" #\Tab #\Return #\Newline))))
    (expect (statistics-match-p text #'identity) :to-be-truthy))
  (it "counts generated Unicode text, whitespace, and line endings broken counts bytes as characters"
    (let ((broken (statistics-match-p "é"
                    (lambda (stats)
                      (mapcar (lambda (entry) (if (equal (car entry) "chars")
                                                  (cons "chars" (field stats "bytes")) entry))
                              stats)))))
      (expect broken :to-be-falsy)))))
