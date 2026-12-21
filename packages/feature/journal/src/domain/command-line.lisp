;;;;
;;;; `repairs[].command`, `next_commands` and `history`'s `command` hold a
;;;; command line an agent can paste into a shell, so every word echoed into
;;;; one is quoted. aitools itself never hands these strings to a shell.
(in-package #:aitools.journal.domain)

(defun argv-command-line (argv)
  "A journal entry's recorded ARGV as the `aitools ...` line that ran it."
  (let ((sensitive-options (list "--content" "--stdin-data" "--old" "--new"))
        (expect-value nil)
        (options-p t))
    (labels ((shorten (value)
               (if (> (length value) 120)
                   (format nil "~A...(~D chars)" (subseq value 0 96) (length value))
                   value))
             (render-word (word)
               (cond
                 (expect-value (setf expect-value nil) (shorten word))
                 ((and options-p (string= word "--")) (setf options-p nil) word)
                 ((and options-p (member word sensitive-options :test #'string=))
                  (setf expect-value t) word)
                 (t (let ((equals (and options-p (position #\= word))))
                      (if (and equals (member (subseq word 0 equals) sensitive-options
                                              :test #'string=))
                          (concatenate 'string (subseq word 0 (1+ equals))
                                       (shorten (subseq word (1+ equals))))
                          word))))))
      (let ((words (mapcar #'render-word argv)))
        (if (equal (first words) "aitools")
            (aitools.protocol.domain:command-line words)
            (aitools.protocol.domain:command-line "aitools" words))))))
