(in-package #:aitools.inspect.application)

(defvar *text-view-line-redactions* nil
  "(COUNTS . LINE-BLOCKS) of the file, as REDACT-SECRET-LINES returns them.")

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
  "The `redactions` member for the output lines NUMBERS (1-based), or NIL when
nothing in them is masked. A PEM block counts once however many of them it
spans."
  (when *text-view-line-redactions*
    (destructuring-bind (counts . line-blocks) *text-view-line-redactions*
      (let ((blocks (make-hash-table))
            (total 0))
        (dolist (number numbers)
          (incf total (svref counts (1- number)))
          (dolist (block (svref line-blocks (1- number)))
            (setf (gethash block blocks) t)))
        (incf total (hash-table-count blocks))
        (when (plusp total)
          (list (cons "redactions" total)))))))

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

