(in-package #:aitools.inspect.application)

(defvar *text-view-original-lines* nil)

(defvar *text-view-pem-lines* nil)

(defun %text-view-present (lines escape)
  (if escape
      (map 'list #'escape-invisible lines)
      (coerce lines 'list)))

(defun %text-view-fields (first texts line-numbers cuts total hash truncated errors options next)
  (append
   (list (cons "start_line" first) (cons "lines" texts))
   (when line-numbers
     (list (cons "line_numbers" line-numbers)))
   (when cuts
     (list (cons "cut_lines" (mapcar #'car cuts))))
   (list (cons "total_lines" total)
         (cons "hash" hash)
         (cons "truncated" (json-bool truncated))
         (cons "encoding_errors" errors))
   (when (text-view-options-encoding options)
     (list
      (cons "encoding"
            (encoding-name (text-view-options-encoding options)))))
   (list (cons "approx_tokens" (%text-approx-tokens texts)))
   (when next
     (list (cons "next_commands" next)))))

(defun %text-view-last-marker (line)
  "\"BEGIN\" or \"END\", whichever PEM marker comes last in LINE, or NIL."
  (let ((begin (search "-----BEGIN" line :from-end t))
        (end (search "-----END" line :from-end t)))
    (cond ((and begin (or (null end) (> begin end))) "BEGIN")
          (end "END"))))

(defun %text-view-block-lines (first last)
  "The 0-based indexes of lines FIRST through LAST, widened to the whole PEM
block at either edge so each block is seen as the file has it."
  (let ((originals *text-view-original-lines*))
    (let ((open (loop for index from (1- first) downto 0
                      for marker = (%text-view-last-marker (svref originals index))
                      when marker
                        return (and (string= marker "BEGIN") index)))
          (close (loop for index from (1+ last) below (length originals)
                       while (svref *text-view-pem-lines* index)
                       when (equal (%text-view-last-marker (svref originals index)) "END")
                         return index)))
      (loop for index from (or open first) to (or close last)
            collect index))))

(defun %text-view-line-candidate (number text)
  "The {line,text} candidate for line NUMBER, whose text cut to the line limit
is TEXT, masked as part of the whole file."
  (let ((masked (and *text-view-pem-lines* (svref *text-view-pem-lines* (1- number)))))
    (note-premasked
     (json-object "line" number
                  "text" (if masked
                             (subseq masked 0 (min (length masked) +max-line-bytes+))
                             text))
     (if masked 1 0))))

(defun %text-view-redaction-field (numbers)
  "The `redactions` member for the output lines NUMBERS (1-based, ascending),
or NIL when none of them is masked."
  (when (and *text-view-pem-lines*
             (some (lambda (number) (svref *text-view-pem-lines* (1- number))) numbers))
    (let ((indexes (remove-duplicates
                    (loop for number in numbers
                          append (%text-view-block-lines (1- number) (1- number))))))
      (list (cons "redactions"
                  (nth-value 1 (aitools.protocol.domain:redact-secret-sequence
                                (mapcar (lambda (index) (svref *text-view-original-lines* index))
                                        (sort indexes #'<)))))))))

(aitools.kernel.domain:define-flow
 (%text-view-emit options context
                  hash
                  escape
                  first
                  shown
                  truncated
                  total
                  errors
                  next
                  &key
                  line-numbers
                  cuts
                  on-ok
                  on-partial)
 (declare (type function on-ok on-partial))
 (let* ((texts (%text-view-present (if *text-view-pem-lines* (map (quote vector) (lambda (number original) (let ((masked (svref *text-view-pem-lines* (1- number)))) (if masked (subseq masked 0 (min (length masked) +max-line-bytes+)) original))) (or line-numbers (loop for number from first repeat (length shown) collect number)) shown) shown) escape))
        (hex-words (text-view-options-hex-words options))
        (offset (cdr (first cuts)))
        (truncated (or truncated (and cuts t)))
        (next
         (append next
                 (when (and hex-words offset)
                   (list
                    (command-line context
                                  (funcall hex-words offset (+ offset 256)))))))
        (fields (append (%text-view-fields first texts line-numbers cuts total hash truncated errors options next) (%text-view-redaction-field (or line-numbers (loop for number from first repeat (length shown) collect number))))))
   (if truncated
       (aitools.kernel.domain:flow-continue :on-partial fields)
     (aitools.kernel.domain:flow-continue :on-ok fields))))

(defun %text-view-next-range (context options
                                      max-lines
                                      first
                                      last
                                      total
                                      tail
                                      truncated)
  (cond
    ((and tail truncated)
     (list
      (%continue-command context
                         options
                         "--range"
                         (format nil
                                 "~D:~D"
                                 (max 1 (- first max-lines))
                                 (1- first)))))
    ((< last total)
     (list
      (%continue-command context
                         options
                         "--range"
                         (format nil
                                 "~D:~D"
                                 (1+ last)
                                 (min total (+ last max-lines))))))))

(aitools.kernel.domain:define-flow
 (%text-view-contiguous octets options
                        max-lines
                        context
                        hash
                        escape
                        lines
                        total
                        start
                        end
                        errors
                        tail
                        &key
                        on-ok
                        on-partial)
 (declare (type function on-ok on-partial))
 (multiple-value-bind (first last truncated)
     (%shown-window start end max-lines tail)
   (multiple-value-bind (shown cuts)
       (%cut-decoded-lines octets
                           options
                           (loop for number from first to last
                                 collect number)
                           (subseq lines (1- first) last))
     (aitools.kernel.domain:flow-call
      (%text-view-emit options
                       context
                       hash
                       escape
                       first
                       shown
                       truncated
                       total
                       errors
                       (%text-view-next-range context
                                              options
                                              max-lines
                                              first
                                              last
                                              total
                                              tail
                                              truncated)
                       :cuts cuts)
      (:on-ok (fields)
        (aitools.kernel.domain:flow-continue :on-ok fields))
      (:on-partial (fields)
        (aitools.kernel.domain:flow-continue :on-partial fields))))))

(aitools.kernel.domain:define-flow
 (%text-view-indexed-window octets index
                            options
                            max-lines
                            context
                            hash
                            escape
                            total
                            start
                            end
                            tail
                            &key
                            on-ok
                            on-partial)
 (declare (type function on-ok on-partial))
 (multiple-value-bind (first last truncated)
     (%shown-window start end max-lines tail)
   (multiple-value-bind (shown errors cuts)
       (decode-line-range octets
                          index
                          first
                          last
                          :max-line-bytes
                          +max-line-bytes+)
     (aitools.kernel.domain:flow-call
      (%text-view-emit options
                       context
                       hash
                       escape
                       first
                       shown
                       truncated
                       total
                       errors
                       (%text-view-next-range context
                                              options
                                              max-lines
                                              first
                                              last
                                              total
                                              tail
                                              truncated)
                       :cuts cuts)
      (:on-ok (fields)
        (aitools.kernel.domain:flow-continue :on-ok fields))
      (:on-partial (fields)
        (aitools.kernel.domain:flow-continue :on-partial fields))))))

