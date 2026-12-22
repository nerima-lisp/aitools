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
