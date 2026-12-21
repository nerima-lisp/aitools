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
  (it "reads sections, subsections, and folds names"
    (let ((entries (parse-git-config (format nil "[Core]~%  ExcludesFile = ~~/ignore~%[remote \"Origin\"]~%url = x~%[a.B]~%k = v~%"))))
      (expect (git-config-value entries "core.excludesfile") :to-equal "~/ignore")
      (expect (git-config-value entries "remote.Origin.url") :to-equal "x")
      (expect (git-config-value entries "a.b.k") :to-equal "v")))

  (it "handles quotes, escapes, comments, continuations, and bare keys"
    (let ((entries (parse-git-config
                    (format nil "[core]~%a = \"x ; y\" # c~%b = one\\~%two~%c = q\\\"t\\\\~%bare~%d = spaced   value   ; x~%"))))
      (expect (git-config-value entries "core.a") :to-equal "x ; y")
      (expect (git-config-value entries "core.b") :to-equal "onetwo")
      (expect (git-config-value entries "core.c") :to-equal "q\"t\\")
      (expect (git-config-value entries "core.bare") :to-be t)
      (expect (git-config-value entries "core.d") :to-equal "spaced   value")))

  (it "lets the last value win and reads booleans"
    (let ((entries (parse-git-config (format nil "[core]~%ignorecase = false~%[core]~%ignoreCase = yes~%"))))
      (expect (git-config-boolean (git-config-value entries "core.ignorecase")) :to-be-truthy)
      (expect (git-config-boolean "0") :to-be-falsy)
      (expect (git-config-boolean t) :to-be-truthy)))

  (it "expands ~/ against HOME"
    (expect (expand-config-path "~/x" "/home/u") :to-equal "/home/u/x")
    (expect (expand-config-path "/abs" "/home/u") :to-equal "/abs"))
  (it "handles escaped config values and CRLF continuations"
    (let* ((text
             (format nil "[remote \"A\\\"B\"]~%url = left\\~C~%right~%escaped = a\\nb\\tc\\bd~%bare = ending\\"
                     #\Return))
           (entries (parse-git-config text)))
      (expect (git-config-value entries "remote.A\"B.url") :to-equal "leftright")
      (expect (git-config-value entries "remote.A\"B.escaped")
              :to-equal (format nil "a~%b~Cc~Cd" #\Tab #\Backspace))
      (expect (git-config-value entries "remote.A\"B.bare") :to-equal "ending")
      (expect (expand-config-path "~" "/home/u") :to-equal "/home/u")))
  (it "ignores malformed headers and non-key lines"
    (let ((entries
            (parse-git-config
             (format nil "outside = ignored~%# before~%; before~%[broken~%[core]~%# inside~%; inside~%@bad = ignored~%key = kept~%[remote \"R\"~%url = ignored~%"))))
      (expect (git-config-value entries "core.key") :to-equal "kept")
      (expect (git-config-value entries "remote.R.url") :to-be nil)
      (progn
        (expect (parse-git-config "[core]") :to-equal nil)
        (expect (parse-git-config (format nil "[remote \"R]~%url = ignored~%"))
                :to-equal nil))
      (expect (parse-git-config "[core") :to-equal nil))))

(describe "aitools.workspace.domain git index"
  (it "reads version 2 entry names, sorted and deduplicated"
    (expect (coerce (parse-git-index-paths (index-octets '("b.txt" "a/x.lisp" "a/x.lisp"))) 'list)
            :to-equal '("a/x.lisp" "b.txt")))
  (flet ((index-paths-p (paths parser)
           (let ((expected (sort (remove-duplicates (copy-list paths) :test #'string=) #'string<)))
             (every (lambda (version)
                      (every (lambda (hash-size)
                               (equal (funcall parser (index-octets paths :version version :extended (= version 3) :hash-size hash-size) hash-size)
                                      expected))
                             '(20 32)))
                    '(2 3 4)))))
    (it-property "sorts and deduplicates parsed paths for every supported index version and hash size"
        ((left (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
         (middle (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-"))
         (right (gen-string :min-length 1 :max-length 24 :alphabet "abcxyz0123456789._-")))
      (let ((paths (list (concatenate 'string "a/" left) (concatenate 'string "b/" middle)
                         (concatenate 'string "a/" left) (concatenate 'string "c/" right))))
        (expect (index-paths-p paths (lambda (octets size) (coerce (parse-git-index-paths octets :hash-size size) 'list))) :to-be-truthy)))
    (it "sorts and deduplicates parsed paths for every supported index version and hash size broken retains duplicates"
      (let ((broken (index-paths-p (list "b" "a" "a")
                      (lambda (octets size)
                        (let ((actual (coerce (parse-git-index-paths octets :hash-size size) 'list)))
                          (append actual (list (first actual))))))))
        (expect broken :to-be-falsy))))
  (it "reads version 4 prefix-compressed names"
    (expect (coerce (parse-git-index-paths (index-octets '("dir/a" "dir/b" "dir/sub/c") :version 4)) 'list)
            :to-equal '("dir/a" "dir/b" "dir/sub/c")))

  (it "answers membership and prefix queries"
    (let ((paths (parse-git-index-paths (index-octets '("a/b/c" "d")))))
      (expect (sorted-paths-contains-p paths "d") :to-be-truthy)
      (expect (sorted-paths-contains-p paths "a/b") :to-be-falsy)
      (expect (sorted-paths-have-prefix-p paths "a/") :to-be-truthy)
      (expect (sorted-paths-have-prefix-p paths "a/c") :to-be-falsy)))

  (it "signals GIT-INDEX-ERROR on malformed input instead of misreading it"
    (signals git-index-error (parse-git-index-paths (string-bytes "NOPE00000000")))
    (let ((valid (index-octets '("abc"))))
      (signals git-index-error (parse-git-index-paths (subseq valid 0 50))))))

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
  (it "reads a version 4 name whose prefix strip takes a multi-byte varint"
    (let ((long (make-string 300 :initial-element #\a)))
      (expect (coerce (index-varint 300) 'list) :to-equal '(129 44))
      (expect (coerce (parse-git-index-paths (index-octets (list long "b") :version 4)) 'list)
              :to-equal (list long "b"))))

  (it "skips the extra flag word of a version 3 extended entry"
    (expect (coerce (parse-git-index-paths (index-octets '("x/one" "y") :version 3 :extended t)) 'list)
            :to-equal '("x/one" "y")))

  (it-each (("a header shorter than 12 octets" :short "malformed git index: missing DIRC signature")
            ("version 5" :version-5 "malformed git index: unsupported version 5")
            ("an entry cut inside its flags" :cut-flags "malformed git index: truncated")
            ("a version 2 name without its NUL" :v2-unterminated "malformed git index: unterminated entry name")
            ("a varint at the end of the file" :varint-at-end "malformed git index: truncated varint")
            ("a varint cut after a continuation byte" :varint-cut "malformed git index: truncated varint")
            ("a varint past the fixnum range" :varint-overflow "malformed git index: varint overflow")
            ("a strip longer than the previous name" :strip-too-long
             "malformed git index: prefix strip exceeds previous name"))
      "refuses ~A"
      (label case reason)
    (declare (ignore label))
    (let ((octets (ecase case
                    (:short (string-bytes "DIRC"))
                    (:version-5 (index-octets '("a") :version 5))
                    (:cut-flags (subseq (index-octets '("abc")) 0 50))
                    (:v2-unterminated (subseq (index-octets '("abc") :version 2) 0 77))
                    (:varint-at-end (index-prefix '("a")))
                    (:varint-cut (index-with (index-prefix '("a")) #(128)))
                    (:varint-overflow (index-with (index-prefix '("a")) (make-array 12 :initial-element 255)))
                    (:strip-too-long (index-with (index-prefix '("a")) #(1 97 0))))))
      (expect (index-failure octets) :to-equal reason)))
  (it "rejects a truncated header scalar and a bad index signature"
    (let ((truncated-header
            (index-with #(68 73 82 67) #(0 0 0 2) #(0 0 0))))
      (signals git-index-error
        (aitools.workspace.domain::%u32 truncated-header 8)))
    (expect (index-failure
             (index-with #(0 73 82 67) (subseq (index-octets (list "abc")) 4)))
            :to-equal "malformed git index: missing DIRC signature")))

(describe "aitools.workspace.domain git config edge values"
  (it "keeps empty values, last values, bare EOF keys, and skips malformed assignments"
    (let ((entries
            (parse-git-config
             (format nil "[core]~%hyphen-key = first # note~%repeat = one~%repeat = two~%empty = ; comment~%bare# comment~%bad value~%final"))))
      (expect (git-config-value entries "core.hyphen-key") :to-equal "first")
      (expect (git-config-values entries "core.repeat") :to-equal (list "one" "two"))
      (expect (git-config-value entries "core.empty") :to-equal "")
      (expect (git-config-value entries "core.bare") :to-be t)
      (expect (git-config-value entries "core.final") :to-be t)
      (expect (git-config-value entries "core.bad") :to-be nil)))
  (it "handles missing values and preserves unsupported config paths"
    (expect (parse-git-config "") :to-equal nil)
    (expect (git-config-values nil "core.missing") :to-equal nil)
    (expect (git-config-value nil "core.missing") :to-be nil)
    (expect (git-config-boolean nil) :to-be-falsy)
    (expect (git-config-boolean "no") :to-be-falsy)
    (expect (expand-config-path "" "/home/u") :to-equal "")
    (expect (expand-config-path "~user/file" "/home/u") :to-equal "~user/file")
    (expect (decode-git-text #(65 255))
            :to-equal (coerce (vector (code-char 65) (code-char 65533)) 'string))))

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
