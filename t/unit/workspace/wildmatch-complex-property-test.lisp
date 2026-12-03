(in-package #:aitools.workspace.test)

(describe "wildmatch generated multiple-star patterns"
  (it-property "matches generated ordered fragments between stars"
    ((parts (cl-weave:gen-list
             (gen-string :min-length 0 :max-length 8 :alphabet "abcdefghijklmnopqrstuvwxyz")
             :min-length 7 :max-length 7)))
    (destructuring-bind (prefix first gap1 second gap2 third suffix) parts
      (let ((pattern (format nil "*~A*~A*~A*" first second third))
            (text (concatenate 'string prefix first gap1 second gap2 third suffix)))
        (expect (wildmatch pattern text) :to-be-truthy)
        (expect (wildmatch pattern text :pathname t) :to-be-truthy))))
  (it-property "matches generated fragments when the final star pattern has a literal suffix"
    ((parts (cl-weave:gen-list
             (gen-string :min-length 0 :max-length 8 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ")
             :min-length 4 :max-length 4)))
    (destructuring-bind (prefix first middle last) parts
      (let ((pattern (format nil "*~A*~A" first last))
            (text (concatenate 'string prefix first middle last)))
        (expect (wildmatch pattern text) :to-be-truthy)
        (expect (wildmatch pattern text :pathname t) :to-be-truthy)
        (unless (zerop (length last))
          (expect (wildmatch pattern (concatenate 'string text "!")) :to-be-falsy)
          (expect (wildmatch pattern (concatenate 'string text "!") :pathname t) :to-be-falsy)))))
  (it-property "matches multiple stars across generated path components"
    ((parts (cl-weave:gen-list
             (gen-string :min-length 1 :max-length 8 :alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ")
             :min-length 5 :max-length 5)))
    (destructuring-bind (first before after third suffix) parts
      (let ((text (format nil "~A/~AX~A/~A/~Ai" first before after third suffix)))
        (expect (wildmatch "*/*X*/*/*i" text) :to-be-truthy)
        (expect (wildmatch "*/*X*/*/*i" text :pathname t) :to-be-truthy)
        (expect (wildmatch "**/*X*/**/*i" text) :to-be-truthy)
        (expect (wildmatch "**/*X*/**/*i" text :pathname t) :to-be-truthy))))
  (it-property "matches long generated hyphenated names with fixed fields"
    ((parts (cl-weave:gen-list
             (gen-string :min-length 0 :max-length 16 :alphabet "abcdefghijklmnopqrstuvwxyz0123456789")
             :min-length 12 :max-length 12)))
    (let* ((pattern "-*-*-*-*-*-*-12-*-*-*-m-*-*-*")
           (text (format nil "-~{~A-~}12-~{~A-~}m-~{~A~^-~}"
                         (subseq parts 0 6) (subseq parts 6 9) (subseq parts 9 12)))
           (without-one (substitute #\x #\1 text)))
      (expect (wildmatch pattern text) :to-be-truthy)
      (expect (wildmatch pattern text :pathname t) :to-be-truthy)
      (expect (wildmatch pattern without-one) :to-be-falsy)
      (expect (wildmatch pattern without-one :pathname t) :to-be-falsy)))
  (it "rejects an unknown POSIX class for every non-NUL ASCII character"
    (loop for code from 1 to 127
          for text = (string (code-char code))
          do (expect (wildmatch "[[:bogus:]]" text) :to-be-falsy)
             (expect (wildmatch "[[:bogus:]]" text :pathname t) :to-be-falsy)))
  (it-property "backtracks over repeated literals before the final suffix"
    ((prefix (gen-string :min-length 0 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwyz"))
     (middle (gen-string :min-length 0 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwyz"))
     (tail (gen-string :min-length 0 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwyz")))
    (let ((matches (format nil "~AX~AX~Ai" prefix middle tail))
          (misses (format nil "~AX~AX~A!" prefix middle tail)))
      (expect (wildmatch "*X*i" matches) :to-be-truthy)
      (expect (wildmatch "*X*i" matches :pathname t) :to-be-truthy)
      (expect (wildmatch "*X*i" misses) :to-be-falsy)
      (expect (wildmatch "*X*i" misses :pathname t) :to-be-falsy)))
  (it-property "requires each ordered fragment between stars"
    ((first (gen-string :min-length 0 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyz"))
     (last (gen-string :min-length 0 :max-length 12 :alphabet "abcdefghijklmnopqrstuvwxyz")))
    (let ((matches (format nil "~AA~AB~AC" first last first))
          (missing (format nil "~AA~A~AC" first last first)))
      (expect (wildmatch "*A*B*C*" matches) :to-be-truthy)
      (expect (wildmatch "*A*B*C*" matches :pathname t) :to-be-truthy)
      (expect (wildmatch "*A*B*C*" missing) :to-be-falsy)
      (expect (wildmatch "*A*B*C*" missing :pathname t) :to-be-falsy)))
  (it "matches repeated X literals before the final i"
    (expect (wildmatch "*X*i" "abcXdefXghi" :pathname t) :to-be-truthy)
    (expect (wildmatch "*X*i" "abcXdefXghi") :to-be-truthy)))
