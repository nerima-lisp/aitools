;;;;
;;;; git config syntax (git-config(1) "CONFIGURATION FILE") and index
;;;; format (gitformat-index(5)) readers. Index bytes are built here from the
;;;; format description; the parity integration test reads real git indexes.
(in-package #:aitools.workspace.test)

(defun index-varint (value)
  "git's offset varint encoding of VALUE (varint.c encode_varint)."
  (let ((octets (list (logand value 127))))
    (loop while (plusp (setf value (ash value -7)))
          do (decf value)
             (push (logior 128 (logand value 127)) octets))
    (coerce octets 'vector)))

(defun index-octets (paths &key (version 2) extended (hash-size 20))
  "A git index holding PATHS as regular-file entries, with HASH-SIZE-octet
object ids. EXTENDED (version 3) sets each entry's extended flag and writes
the extra flag word."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (previous ""))
    (flet ((u32 (value) (loop for shift from 24 downto 0 by 8 do (vector-push-extend (ldb (byte 8 shift) value) out)))
           (u16 (value) (vector-push-extend (ldb (byte 8 8) value) out) (vector-push-extend (ldb (byte 8 0) value) out))
           (bytes (octets) (loop for byte across octets do (vector-push-extend byte out))))
      (bytes (string-bytes "DIRC"))
      (u32 version)
      (u32 (length paths))
      (dolist (path paths)
        (let ((start (fill-pointer out))
              (name (string-bytes path)))
          (loop repeat 24 do (vector-push-extend 0 out))
          (u32 #o100644)
          (loop repeat 12 do (vector-push-extend 0 out))
          (loop repeat hash-size do (vector-push-extend 0 out))
          (u16 (logior (min #xFFF (length name)) (if extended #x4000 0)))
          (when extended (u16 0))
          (if (= version 4)
              (let ((common (or (mismatch previous path) (length previous))))
                (bytes (index-varint (- (length previous) common)))
                (bytes (string-bytes (subseq path common)))
                (vector-push-extend 0 out))
              (progn
                (bytes name)
                (loop do (vector-push-extend 0 out)
                      until (zerop (mod (- (fill-pointer out) start) 8)))))
          (setf previous path)))
      (coerce out '(simple-array (unsigned-byte 8) (*))))))

(describe "aitools.workspace.domain git config"
  (it "recognizes the supported boolean words and bare key"
    (dolist (value (list "true" "yes" "on" "1" t))
      (expect (git-config-boolean value) :to-be-truthy))
    (dolist (value (list "false" "no" "off" "0" nil))
      (expect (git-config-boolean value) :to-be-falsy)))
  (it-property "reads sections, subsections, and folds names"
    ((value (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let ((entries (parse-git-config
                    (format nil "[Core]~%  ExcludesFile = ~~/~A~%[remote ~S]~%url = ~A~%[a.B]~%k = ~A~%" value "Origin" value value))))
      (expect (git-config-value entries "core.excludesfile") :to-equal (format nil "~~/~A" value))
      (expect (git-config-value entries "remote.Origin.url") :to-equal value)
      (expect (git-config-value entries "a.b.k") :to-equal value)))

  (it-property "handles quotes, escapes, comments, continuations, and bare keys"
    ((value (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((quoted (format nil "~A ; ~A" value value))
           (entries (parse-git-config
                     (format nil "[core]~%a = ~S # c~%b = ~A\\~%~A~%c = ~A\\\"t\\\\~%bare~%d = ~A   value   ; x~%"
                             quoted value value value value))))
      (expect (git-config-value entries "core.a") :to-equal quoted)
      (expect (git-config-value entries "core.b") :to-equal (format nil "~A~A" value value))
      (expect (git-config-value entries "core.c") :to-equal (format nil "~A\"t\\" value))
      (expect (git-config-value entries "core.bare") :to-be t)
      (expect (git-config-value entries "core.d") :to-equal (format nil "~A   value" value))))

  (it-property "lets the last config value win"
    ((first (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789"))
     (last (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let ((entries (parse-git-config (format nil "[core]~%key = ~A~%[core]~%Key = ~A~%" first last))))
      (expect (git-config-value entries "core.key") :to-equal last)))

  (it-property "expands ~/ against HOME"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789"))
     (home (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let ((root (format nil "/~A" home)))
      (expect (expand-config-path (format nil "~~/~A" name) root)
              :to-equal (format nil "~A/~A" root name))
      (expect (expand-config-path (format nil "/~A" name) root)
              :to-equal (format nil "/~A" name))))
  (it-property "handles escaped config values and CRLF continuations"
    ((value (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((text (format nil "[remote \"A\\\"B\"]~%url = ~A\\~C~%~A~%escaped = ~A\\nb\\tc\\bd~%bare = ~A\\"
                         value #\Return value value value))
           (entries (parse-git-config text)))
      (expect (git-config-value entries "remote.A\"B.url") :to-equal (format nil "~A~A" value value))
      (expect (git-config-value entries "remote.A\"B.escaped")
              :to-equal (format nil "~A~%b~Cc~Cd" value #\Tab #\Backspace))
      (expect (git-config-value entries "remote.A\"B.bare") :to-equal value)
      (expect (expand-config-path "~" (format nil "/~A" value)) :to-equal (format nil "/~A" value))))
  (it-property "ignores generated malformed headers and non-key lines"
    ((value (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz"))
     (remote (gen-string :min-length 1 :max-length 24 :alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZ")))
    (let ((entries (parse-git-config
                    (format nil "outside = ignored~%# before~%; before~%[broken~%[core]~%# inside~%; inside~%@bad = ignored~%key = ~A~%[remote ~S~%url = ignored~%" value remote))))
      (expect (git-config-value entries "core.key") :to-equal value)
      (expect (git-config-value entries (format nil "remote.~A.url" remote)) :to-be nil)
      (expect (parse-git-config (format nil "[remote \"~A]~%url = ignored~%" remote)) :to-equal nil)))
  (it "ignores empty and unterminated section headers"
    (expect (parse-git-config "[core]") :to-equal nil)
    (expect (parse-git-config "[core") :to-equal nil))
  (it "returns repeated config values when they coincide or differ"
    (dolist (pair '(("same" "same") ("first" "last")))
      (let* ((text (format nil "[core]~%key = ~A~%key = ~A~%" (first pair) (second pair)))
             (entries (parse-git-config text)))
        (expect (git-config-values entries "core.key") :to-equal pair)
        (expect (git-config-value entries "core.key") :to-equal (second pair))))))

(describe "aitools.workspace.domain git index"
  (it-property "answers membership and prefix queries"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789"))
     (leaf (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")))
    (let* ((path (format nil "~A/~A" name leaf))
           (other (format nil "z~A" leaf))
           (paths (parse-git-index-paths (index-octets (list path other)))))
      (expect (sorted-paths-contains-p paths path) :to-be-truthy)
      (expect (sorted-paths-contains-p paths other) :to-be-truthy)
      (expect (sorted-paths-contains-p paths name) :to-be-falsy)
      (expect (sorted-paths-have-prefix-p paths (format nil "~A/" name)) :to-be-truthy)
      (expect (sorted-paths-have-prefix-p paths (format nil "~A/~Ax" name leaf)) :to-be-falsy)))

  (it-property "rejects truncations inside generated first entry names"
    ((name (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
     (cut (cl-weave:gen-integer :min 0 :max 100)))
    (let* ((valid (index-octets (list name)))
           (end (+ 74 (mod cut (1+ (length name))))))
      (signals git-index-error (parse-git-index-paths (subseq valid 0 end)))
      (expect (coerce (parse-git-index-paths valid) (quote list)) :to-equal (list name))))
  (it "rejects first-name truncation at both endpoints"
    (let ((valid (index-octets (list "abc"))))
      (signals git-index-error (parse-git-index-paths (subseq valid 0 74)))
      (signals git-index-error (parse-git-index-paths (subseq valid 0 77))))))

(defun index-prefix (paths &key (version 4))
  "The first 74 octets of an index of PATHS: header and one entry's fixed
fields, up to where the first entry's name begins."
  (subseq (index-octets paths :version version) 0 74))

(defun index-with (prefix &rest tails)
  (coerce (concatenate 'vector prefix (apply #'concatenate 'vector tails)) '(simple-array (unsigned-byte 8) (*))))

(defun index-failure (octets)
  (handler-case (progn (parse-git-index-paths octets) :parsed)
    (git-index-error (condition) (princ-to-string condition))))

(describe "aitools.workspace.domain git index edge cases"
  (it "encodes varint boundaries and reads boundary strips"
    (dolist (case '((0 (0)) (127 (127)) (128 (128 0))
                    (300 (129 44)) (16511 (255 127))))
      (expect (coerce (index-varint (first case)) 'list) :to-equal (second case)))
    (loop for value from 0 to 16511
          for encoded = (index-varint value)
          do (multiple-value-bind (decoded next)
                 (aitools.workspace.domain::%index-varint encoded 0)
               (expect decoded :to-be value)
               (expect next :to-be (length encoded))))
    (dolist (length (list 127 128 129))
      (let ((long (make-string length :initial-element #\a)))
        (expect (coerce (parse-git-index-paths (index-octets (list long "b") :version 4)) (quote list))
                :to-equal (list long "b")))))
  (it-property "reads version 4 names with multi-byte prefix strips"
    ((length (cl-weave:gen-integer :min 128 :max 1024)))
    (let ((long (make-string length :initial-element #\a)))
      (expect (coerce (parse-git-index-paths (index-octets (list long "b") :version 4)) (quote list))
              :to-equal (list long "b"))))

  (it "rejects a truncated header scalar and a bad index signature"
    (let ((truncated-header
            (index-with #(68 73 82 67) #(0 0 0 2) #(0 0 0))))
      (signals git-index-error
        (aitools.workspace.domain::%u32 truncated-header 8)))
    (expect (index-failure
             (index-with #(0 73 82 67) (subseq (index-octets (list "abc")) 4)))
            :to-equal "malformed git index: missing DIRC signature")))

(describe "aitools.workspace.domain git config edge values"
  (it-property "keeps generated repeated values, empty values, and bare EOF keys"
    ((first (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz"))
     (one (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz"))
     (two (gen-string :min-length 1 :max-length 24 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let ((entries (parse-git-config
                    (format nil "[core]~%hyphen-key = ~A # note~%repeat = ~A~%repeat = ~A~%empty = ; comment~%bare# comment~%bad value~%final" first one two))))
      (expect (git-config-value entries "core.hyphen-key") :to-equal first)
      (expect (git-config-values entries "core.repeat") :to-equal (list one two))
      (expect (git-config-value entries "core.empty") :to-equal "")
      (expect (git-config-value entries "core.bare") :to-be t)
      (expect (git-config-value entries "core.final") :to-be t)
      (expect (git-config-value entries "core.bad") :to-be nil)))
  (it "handles missing config values"
    (expect (parse-git-config "") :to-equal nil)
    (expect (git-config-values nil "core.missing") :to-equal nil)
    (expect (git-config-value nil "core.missing") :to-be nil)
    (expect (git-config-boolean nil) :to-be-falsy)
    (expect (git-config-boolean "no") :to-be-falsy)))

(describe "workspace empty metadata values"
  (it "accepts an empty git index and absent boolean"
    (expect (coerce (parse-git-index-paths (index-octets '())) 'list) :to-equal nil)
    (expect (git-config-boolean nil) :to-be nil)))

(describe "workspace git index signature checks"
  (it "rejects a mismatch at each signature byte"
    (let ((valid (index-octets '())))
      (expect (coerce
               (apply #'parse-git-index-paths (list valid))
               'list)
              :to-equal nil)
      (dolist (index '(0 1 2 3))
        (let ((invalid (copy-seq valid)))
          (setf (aref invalid index) 0)
          (expect (index-failure invalid)
                  :to-equal "malformed git index: missing DIRC signature"))))))
