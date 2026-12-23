;;;;
;;;; `repairs[].command`, `next_commands` and `history`'s `command` hold a
;;;; command line an agent can paste into a shell, so every word echoed into
;;;; one is quoted. aitools itself never hands these strings to a shell.
(in-package #:aitools.journal.domain)

(defconstant +display-value-limit+ 120)

(defconstant +display-value-head+ 96)

(defun %display-cut (text)
  "Where to cut TEXT for display: after +DISPLAY-VALUE-HEAD+ characters, or one
character past a redaction marker that cut would split or end on, so the
envelope writer still reads the mask as a whole value."
  (let* ((size (length aitools.protocol.domain:+redacted-secret+))
         (start (search aitools.protocol.domain:+redacted-secret+ text
                        :start2 (min (length text) (- +display-value-head+ size))
                        :end2 (min (length text) (+ +display-value-head+ size)))))
    (if start
        (min (length text) (+ start size 1))
        +display-value-head+)))

(defun %mask-count (text)
  (let ((marker aitools.protocol.domain:+redacted-secret+))
    (loop for at = (search marker text) then (search marker text :start2 (+ at (length marker)))
          while at
          count t)))

(defun %display-value (value)
  "(VALUES SHOWN MASKED-COUNT). A long VALUE is masked before it is cut, so a
cut cannot leave part of a secret that no longer matches. A short VALUE is left
for the envelope writer to mask and count."
  (if (<= (length value) +display-value-limit+)
      (values value 0)
      (multiple-value-bind (masked count) (aitools.protocol.domain:redact-secrets value)
        (let ((end (%display-cut masked)))
          (if (< end (length masked))
              (let ((head (subseq masked 0 end)))
                (values (format nil "~A...(~D chars)" head (length value))
                        (min count (%mask-count head))))
              (values masked count))))))

(defun argv-command-line (argv)
  "A journal entry's recorded ARGV as the `aitools ...` line that ran it. The
second value counts the secrets masked here, in values cut for display."
  (let ((sensitive-options (list "--content" "--stdin-data" "--old" "--new"))
        (expect-value nil)
        (options-p t)
        (redactions 0))
    (labels ((shorten (value)
               (multiple-value-bind (shown count) (%display-value value)
                 (incf redactions count)
                 shown))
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
        (values (if (equal (first words) "aitools")
                    (aitools.protocol.domain:command-line words)
                    (aitools.protocol.domain:command-line "aitools" words))
                redactions)))))
