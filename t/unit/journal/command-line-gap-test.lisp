(in-package #:aitools.journal.test)

(describe "aitools.journal argv command lines after --"
  (it "treats every word after -- as a literal argument"
    (let ((long-value (make-string 121 :initial-element #\x)))
      (expect (argv-command-line (list "edit" "a.txt" "--" "--old" "--new" long-value))
              :to-equal
              (aitools.protocol.domain:command-line
               "aitools" "edit" "a.txt" "--" "--old" "--new" long-value))))

  (it "keeps a second -- literal once option scanning has stopped"
    (expect (argv-command-line '("edit" "--" "--" "--old" "x"))
            :to-equal
            (aitools.protocol.domain:command-line
             "aitools" "edit" "--" "--" "--old" "x"))))

(defun %fake-aws-key ()
  (concatenate 'string "AKIA" "FAKEFAKEFAKEFAKE"))

(defun %long-content-line (&rest parts)
  "(VALUES SHOWN MASKED-COUNT) of `write --content` with PARTS as one value."
  (argv-command-line (list "write" "--content" (apply #'concatenate 'string parts))))

(defun %shown-content-line (head length)
  (aitools.protocol.domain:command-line
   "aitools" "write" "--content" (format nil "~A...(~D chars)" head length)))

(describe "aitools.journal argv command lines mask before cutting"
  (flet ((x (count) (make-string count :initial-element #\x)))
    (it "keeps the whole mask of an access key that crosses the cut"
      (multiple-value-bind (line count)
          (%long-content-line (x 85) " " (%fake-aws-key) " " (x 40))
        (expect line :to-equal
                (%shown-content-line
                 (concatenate 'string (x 85) " [REDACTED_SECRET] ") 147))
        (expect count :to-be 1)))
    (it "masks a URL password whose @ lies past the cut"
      (multiple-value-bind (line count)
          (%long-content-line (x 70) " https://u:" (make-string 40 :initial-element #\q) "@h " (x 40))
        (expect line :to-equal
                (%shown-content-line
                 (concatenate 'string (x 70) " https://u:[REDACTED_SECRET]@") 164))
        (expect count :to-be 1)))
    (it "does not count a secret that the cut removes"
      (multiple-value-bind (line count)
          (%long-content-line (x 130) " " (%fake-aws-key))
        (expect line :to-equal (%shown-content-line (x 96) 151))
        (expect count :to-be 0)))
    (it "shows a long value whole when masking leaves nothing to cut"
      (multiple-value-bind (line count)
          (%long-content-line "token=" (make-string 130 :initial-element #\a))
        (expect line :to-equal
                (aitools.protocol.domain:command-line
                 "aitools" "write" "--content" "token=[REDACTED_SECRET]"))
        (expect count :to-be 1)))))
