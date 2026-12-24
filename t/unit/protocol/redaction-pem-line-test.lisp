(in-package #:aitools.protocol.test)

(describe "aitools.protocol.domain parts of one PEM line"
  (it-each (("" ((0 . 0)) nil nil)
            ("   " ((3 . 3)) nil nil)
            ("  abc " ((2 . 5)) nil nil)
            ("-abc" ((1 . 4)) #\- nil)
            ("+abc" ((1 . 4)) #\+ (0 . 4))
            ("+ abc" ((2 . 5)) #\+ nil)
            ("+" ((1 . 1)) #\+ (0 . 1))
            ("+  " ((3 . 3)) #\+ (0 . 1)))
      "splits ~S into ~S, ~S and ~S"
      (text parts decorated plus-line)
    (expect (multiple-value-list
             (aitools.protocol.domain::%pem-line-parts text 0 (length text)))
            :to-equal (list parts decorated plus-line))))

(describe "aitools.protocol.domain words joined by slashes"
  (it-each (("application/json" t) ("components/UserMenu" t) ("oauth2" t)
            ("userM" nil) ("userMe" nil) ("userMEnu" nil) ("UserMenu2" nil) ("a+b" nil))
      "reads ~S as words: ~S"
      (text expected)
    (expect (and (aitools.protocol.domain::%pem-words-p text 0 (length text)) t)
            :to-be expected)))

(describe "aitools.protocol.domain step of the PEM scan"
  (it-each ((:short t) (:anchored nil))
      "tells a closed state after a short line from one after ~S: ~S"
      (after same)
    (expect (equalp (aitools.protocol.domain::make-%pem-closed :after :short)
                    (aitools.protocol.domain::make-%pem-closed :after after))
            :to-be same))
  (it "refuses a state of another type"
    (signals type-error
      (aitools.protocol.domain::%pem-step :unknown 0 "" 0 0))))
