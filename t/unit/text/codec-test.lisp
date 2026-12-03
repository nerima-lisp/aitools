;;;;
;;;; CRC-32 and raw DEFLATE checks: the CRC catalogue vector, RFC 1951 stored
;;;; and fixed blocks, and DEFLATE output from zlib 1.2.12.
(in-package #:aitools.text.test)
;;;; CRC-32 and raw DEFLATE. Known vectors: the CRC-32 check value from
;;;; the CRC catalogue ("123456789" -> CBF43926), RFC 1951 stored block, and
;;;; streams produced by zlib 1.2.12 (Python's zlib.compressobj(9, DEFLATED,
;;;; -15). The dynamic-block vector's input is generated
;;;; below by the same formula used to produce it.
(describe "aitools.text.domain CRC-32"
  (it "matches the catalogue check value and continues incrementally"
    (expect (crc32 (string-bytes "123456789")) :to-be #xCBF43926)
    (expect (crc32 (octets)) :to-be 0)
    (expect (crc32 (string-bytes "6789") :crc (crc32 (string-bytes "12345"))) :to-be #xCBF43926)
    (let ((bytes (join-octets (octets 0) (string-bytes "123456789") (octets 0))))
      (expect (crc32 bytes :start 1 :end 10) :to-be #xCBF43926))))

(describe "aitools.text.domain inflate"
  (it "decodes a stored block, a fixed block, and a dynamic block"
    (expect (inflate (hex-octets "010500faff68656c6c6f")) :to-equalp (string-bytes "hello"))
    (expect (inflate (hex-octets "cb48cdc9c90700")) :to-equalp (string-bytes "hello"))
    (expect (inflate (hex-octets *dynamic-vector*)) :to-equalp (dynamic-vector-input)))

  (it-property "returns the absolute index after a fixed DEFLATE block"
    ((prefix (gen-map (lambda (bytes)
                        (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                      (gen-vector (gen-integer :min 0 :max 255) :min-length 0 :max-length 64)))
     (suffix (gen-map (lambda (bytes)
                        (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                      (gen-vector (gen-integer :min 0 :max 255) :min-length 3 :max-length 3))))
    (let ((stream (join-octets prefix (hex-octets "cb48cdc9c90700") suffix)))
      (multiple-value-bind (output end) (inflate stream :start (length prefix))
        (expect output :to-equalp (string-bytes "hello"))
        (expect end :to-be (+ (length prefix) 7)))))

  (it "rejects malformed streams with ARCHIVE-ERROR"
    (signals archive-error (inflate (octets #x07)))
    (signals archive-error (inflate (hex-octets "010500faf068656c6c6f")))
    (signals archive-error (inflate (hex-octets "cb48cdc9")))
    ;; literal 'a' then a match at distance 5; zlib 1.2.12 reports "invalid distance too far back"
    (signals archive-error (inflate (hex-octets "4b041200"))))

  (it-property "enforces MAX-OUTPUT for generated repetitive input"
    ((byte (gen-integer :min 0 :max 255)))
    (let* ((source (make-array 100000 :element-type (quote (unsigned-byte 8)) :initial-element byte))
           (bomb (deflate source)))
      (expect (< (length bomb) 1000) :to-be-truthy)
      (signals archive-limit-exceeded (inflate bomb :max-output 4096))
      (expect (inflate bomb :max-output (length source)) :to-equalp source)))

  (it-property "returns generated tar-block prefixes without a consumed index"
    ((offset (gen-integer :min 0 :max 250)))
    (let* ((source (coerce (loop for index below 100000 collect (mod (+ index offset) 251))
                           (quote (vector (unsigned-byte 8)))))
           (compressed (deflate source)))
      (multiple-value-bind (prefix consumed-index)
          (inflate compressed :truncate-at aitools.text.domain::+tar-block+)
        (expect prefix :to-equalp (subseq source 0 aitools.text.domain::+tar-block+))
        (expect consumed-index :to-be-falsy))))

  (it "rejects every truncation and checks bit-flipped streams"
    (let ((valid (hex-octets *dynamic-vector*)))
      (expect (loop for end from 0 below (length valid)
                    always
                      (eq (handler-case
                              (progn (inflate (subseq valid 0 end)) :returned)
                            (archive-error () :archive-error)
                            (error () :other))
                          :archive-error))
              :to-be-truthy)
      (expect (loop for i from 0 below (length valid)
                    always (let ((copy (copy-seq valid)))
                             (setf (aref copy i) (logxor (aref copy i) (ash 1 (mod i 8))))
                             (only-archive-errors-p (lambda (bytes) (inflate bytes :max-output 10000)) copy)))
              :to-be-truthy))))

(describe "aitools.text.domain deflate"
  (it-property "compresses and decodes generated stream slices"
    ((input (gen-map (lambda (bytes)
                       (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                     (gen-vector (gen-integer :min 0 :max 255)
                                 :min-length 0 :max-length 4096))))
    (let* ((wrapped (join-octets (octets #xAA) input (octets #xBB)))
           (compressed (deflate wrapped :start 1 :end (1+ (length input))))
           (prefix (octets #xCC #xDD))
           (stream (join-octets prefix compressed (octets #xEE)))
           (end (+ (length prefix) (length compressed))))
      (expect (inflate stream :start (length prefix) :end end) :to-equalp input)
      (expect (nth-value 1 (inflate stream :start (length prefix) :end end)) :to-be end)
      (signals archive-error
        (inflate stream :start (length prefix) :end (1- end)))))
  (it-property "round-trips generated octet vectors through raw DEFLATE"
    ((input (gen-map (lambda (bytes)
                       (map '(simple-array (unsigned-byte 8) (*)) #'identity bytes))
                     (gen-vector (gen-integer :min 0 :max 255)
                                 :min-length 0
                                 :max-length 4096))))
    (expect (equalp (inflate (deflate input)) input) :to-be t))

  (it "compresses repetitive input"
    (let* ((input (dynamic-vector-input)) (compressed (deflate input)))
      (expect (< (length compressed) 600) :to-be-truthy)
      (expect (inflate compressed) :to-equalp input)))
  (it "round-trips a fixed repeated phrase through raw DEFLATE"
    (let ((input (string-bytes "abcabcabcabcabcabc")))
      (expect (inflate (deflate input)) :to-equalp input)))
  (it-each (("empty input" 0)
            ("one byte" 1)
            ("32 KiB minus one" 32767)
            ("32 KiB" 32768)
            ("32 KiB plus one" 32769)
            ("65,535 bytes" 65535)
            ("65,536 bytes" 65536)
            ("70,000 bytes" 70000)
            ("1 MiB" 1048576))
    "round-trips ~A bytes through raw DEFLATE"
    (description size)
    (declare (ignore description))
    (let ((input (pseudo-random-octets size 42)))
      (expect (equalp (inflate (deflate input)) input) :to-be t))))
(describe "aitools.text.domain codec error boundaries"
  (it "maps an unexpected raw codec error to archive-error"
    (cl-weave:with-mocked-functions
        (((symbol-function (quote deflate-kit:inflate))
          (lambda (&rest arguments)
            (declare (ignore arguments))
            (error (quote deflate-kit:deflate-error) :message "codec failure"))))
      (signals archive-error (inflate (octets 0)))))
  (it-property "computes CRC on a generated slice and incrementally"
    ((input (gen-map (lambda (bytes)
                       (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                     (gen-vector (gen-integer :min 0 :max 255)
                                 :min-length 0 :max-length 4096))))
    (let* ((split (floor (length input) 2))
           (wrapped (join-octets (octets 0) input (octets 0)))
           (whole (crc32 input)))
      (expect (crc32 wrapped :start 1 :end (1+ (length input))) :to-be whole)
      (expect (crc32 input :start split :crc (crc32 input :end split)) :to-be whole)))
  (it-property "calls raw codec entry points dynamically on generated inputs"
    ((payload (gen-map (lambda (bytes)
                         (map (quote (simple-array (unsigned-byte 8) (*))) (function identity) bytes))
                       (gen-vector (gen-integer :min 0 :max 255) :min-length 0 :max-length 512))))
    (let* ((crc (symbol-function (quote aitools.text.domain:crc32)))
           (inflate-fn (symbol-function (quote aitools.text.domain:inflate)))
           (deflate-fn (symbol-function (quote aitools.text.domain:deflate)))
           (split (floor (length payload) 2))
           (encoded (funcall deflate-fn payload)))
      (expect (funcall crc payload) :to-be (crc32 payload))
      (expect (funcall crc payload :start split :crc (funcall crc payload :end split))
              :to-be (crc32 payload))
      (expect (funcall inflate-fn encoded) :to-equalp payload))))

