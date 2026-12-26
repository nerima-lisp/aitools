(in-package #:aitools.inspect.application)

(defun %redact-string-items (entries)
  "(VALUES ITEMS COUNT) of ENTRIES, a list of (ITEM . CONTEXT), CONTEXT being the
text right before the string of ITEM."
  (let ((items (mapcar #'car entries))) (multiple-value-bind (texts count) (aitools.protocol.domain:redact-secret-sequence (mapcar (lambda (item) (json-object-get item "text")) items) (mapcar #'cdr entries)) (values (mapcar (lambda (item text) (aitools.protocol.domain:json-object-from-alist (mapcar (lambda (entry) (if (string= (car entry) "text") (cons "text" text) entry)) (aitools.protocol.domain:json-object-members item)))) items texts) count))))

(defparameter +pem-marker-min-length+ (length "-----END PRIVATE KEY-----")
  "The shortest PEM private key marker line. `read --as strings` scans down to
this length so that redaction sees markers --min-length would drop.")

(defun %keep-marker (entries entry more-shown-p)
  "ENTRIES, newest first, plus the unshown marker ENTRY, keeping only what can
change the masking of a shown line: of the markers between two shown lines the
first (it ends or starts a block) and the last (it says whether a block is left
open), and after the final shown line only the first. So ENTRIES holds at most
two markers for each shown line, plus two."
  (cond ((or (null entries) (car (first entries))) (cons entry entries))
        ((not more-shown-p) entries)
        ((and (rest entries) (not (car (second entries)))) (cons entry (rest entries)))
        (t (cons entry entries))))

(aitools.kernel.domain:define-flow
 (%strings-view context
                target
                min-length
                max-lines
                &key
                on-ok
                on-partial
                on-error)
 (declare (type function on-ok on-partial on-error))
 (let* ((items '())
        (total 0)
        (first-cut nil)
        (scan nil)
        (carry nil)
        (position 0))
   ;; ITEMS holds (SHOWN ITEM . CONTEXT); an unshown item is a marker line that only
   ;; redaction reads.
   (setf scan
         (make-strings-scan
          :min-length (min min-length +pem-marker-min-length+)
          :max-text-length +max-line-bytes+
          :emit (lambda (offset text cut-offset)
                  (let* ((counted (>= (strings-scan-run-length scan) min-length))
                         (shown (and counted (< total max-lines))))
                    ;; Markers past --max-lines still matter: an END line masks
                    ;; the shown body lines of a key whose BEGIN is missing.
                    (when (or shown (aitools.protocol.domain:pem-private-key-marker-p text))
                      (let ((entry (list* shown
                                          (if cut-offset
                                              (json-object "offset" offset "text" text "cut" t)
                                              (json-object "offset" offset "text" text))
                                          (if shown (strings-scan-context scan) ""))))
                        (setf items (if shown
                                        (cons entry items)
                                        (%keep-marker items entry (< total max-lines))))))
                    (when (and shown cut-offset (null first-cut))
                      (setf first-cut cut-offset))
                    (when counted
                      (incf total)))
                  nil)))
   (multiple-value-bind (size problem)
       (map-target-chunks context
                          target
                          (lambda (chunk)
                            (let* ((octets
                                    (if carry
                                        (concatenate
                                         '(simple-array (unsigned-byte 8) (*))
                                         carry
                                         chunk)
                                        chunk))
                                   (base (- position (length carry)))
                                   (consumed
                                    (scan-strings-chunk scan octets base)))
                              (setf carry (and (< consumed (length octets))
                                               (subseq octets consumed))
                                    position (+ position (length chunk))))))
     (if (null size)
         (aitools.kernel.domain:flow-call
          (%read-target-error/k context target problem)
          (:on-error (code message &key candidates diagnostics conflicts repairs)
            (aitools.kernel.domain:flow-continue
             :on-error code message
             :candidates candidates
             :diagnostics diagnostics
             :conflicts conflicts
             :repairs repairs)))
         (progn
           (scan-strings-chunk scan
                               (or carry
                                   (make-array 0
                                               :element-type
                                               '(unsigned-byte 8)))
                               (- position (length carry))
                               :final
                               t)
           (let* ((truncated (or (> total max-lines) first-cut)) (entries (nreverse items)) (redacted (multiple-value-list (%redact-string-items (mapcar (function cdr) entries)))) (items (loop for entry in entries for item in (first redacted) when (car entry) collect item)) (texts
                   (mapcar
                    (lambda (item)
                      (json-object-get item "text"))
                    items))
                  (next
                   (append
                    (when (> total max-lines)
                      (list
                       (command-line context
                                     (list "read"
                                           (file-target-argument target)
                                           "--as"
                                           "strings"
                                           "--min-length"
                                           (princ-to-string min-length)
                                           "--max-lines"
                                           (princ-to-string total)))))
                    (when first-cut
                      (list
                       (command-line context
                                     (list "read"
                                           (file-target-argument target)
                                           "--as"
                                           "hex"
                                           "--bytes"
                                           (format nil
                                                   "~D:~D"
                                                   first-cut
                                                   (min size
                                                        (+ first-cut 256)))))))))
                  (fields
                   (append (list (cons "mode" "strings") (cons "path" (target-display-path target))
                          (cons "size" size)
                          (cons "strings" items)
                          (cons "total" total)
                          (cons "truncated" (json-bool truncated))
                          (cons "approx_tokens" (%text-approx-tokens texts))) (when (plusp (second redacted)) (list (cons "redactions" (second redacted)))) (when next (list (cons "next_commands" next)))))) (if truncated
                 (aitools.kernel.domain:flow-continue :on-partial fields)
                 (aitools.kernel.domain:flow-continue :on-ok fields))))))))
