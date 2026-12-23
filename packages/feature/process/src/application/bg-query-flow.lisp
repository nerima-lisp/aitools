(in-package #:aitools.process.application)

;;; ------------------------------------------------------------- bg logs

(aitools.kernel.domain:define-flow
    (bg-logs/k boundaries id &key (tail 100) from grep (strip-ansi t) on-ok on-partial on-error)
  "Lines of ID's log. Without FROM, the last TAIL lines; with FROM
(a byte offset), up to TAIL lines starting there. `next_offset` is where the
following `--from` read continues without skipping or repeating a line."
  (aitools.kernel.domain:flow-call
   (%call-with-line-pattern grep "bg.logs")
   (:on-pattern (pattern)
     (%reporting-boundary-errors "bg.logs"
       (aitools.kernel.domain:flow-call
        (%call-with-bg-directory boundaries "bg.logs")
        (:on-directory (directory)
          (aitools.kernel.domain:flow-call
           (%call-with-bg-record boundaries directory id)
           (:on-record (record)
             (let* ((log-path (%bg-path directory (aitools.process.domain:bg-log-file-name id)))
                    (size (or (process-boundary-call boundaries :process-file-size log-path) 0)))
               (if (and from (> from size))
                   (aitools.kernel.domain:flow-continue
                    :on-error
                    "argument.invalid"
                    (format nil "--from ~D is past the end of the log (~D bytes)" from size)
                    :repairs
                    (list (repair "read-from-end"
                                  "Read from the current end of the log."
                                  (aitools.protocol.domain:command-line
                                   "aitools" "bg" "logs" id "--from"
                                   (princ-to-string size)))))
                 (let* ((start (if from from (max 0 (- size +log-read-limit+))))
                        (end (if from (min size (+ from +log-read-limit+)) size))
                        (running (nth-value 0 (%bg-state boundaries directory record)))
                        (unverified (%bg-unverified-p boundaries directory record))
                        (slice (aitools.process.domain:slice-log
                                (process-boundary-call boundaries :process-read-file-octets log-path start end)
                                start
                                :count tail :from-p (and from t)
                                :final-p (and (not running) (not unverified) (= end size))
                                :strip-p strip-ansi :pattern pattern
                                :omitted-before-p (and (null from) (plusp start))
                                :more-after-p (< end size)))
                        (next-offset (aitools.process.domain:log-slice-next-offset slice))
                        (fields (list (cons "id" id)
                                      (cons "running" (%running-value running unverified))
                                      (cons "lines" (aitools.process.domain:log-slice-lines slice))
                                      (cons "truncated"
                                            (aitools.protocol.domain:json-boolean
                                             (aitools.process.domain:log-slice-truncated slice)))
                                      (cons "next_offset" next-offset)
                                      (cons "redactions"
                                            (aitools.process.domain:log-slice-redactions slice))
                                      (cons "next_commands"
                                            (list (aitools.protocol.domain:command-line
                                                   "aitools" "bg" "logs" id "--from"
                                                   (princ-to-string next-offset)))))))
                   (if (aitools.process.domain:log-slice-truncated slice)
                       (aitools.kernel.domain:flow-continue :on-partial fields)
                     (aitools.kernel.domain:flow-continue :on-ok fields))))))
           (:on-error (code message &key repairs candidates)
             (aitools.kernel.domain:flow-continue :on-error code message
               :repairs repairs
               :candidates candidates))))
        (:on-error (code message &key repairs)
          (aitools.kernel.domain:flow-continue :on-error code message
            :repairs repairs)))))
   (:on-error (code message &key repairs)
     (aitools.kernel.domain:flow-continue :on-error code message
       :repairs repairs))))

;;; ----------------------------------------------------------- bg status

(defun %status-item (boundaries directory record)
  (multiple-value-bind (running exit-code signal) (%bg-state boundaries directory record)
    (aitools.process.domain:bg-status-item
     record
     (%running-value running (%bg-unverified-p boundaries directory record))
     exit-code signal)))

(aitools.kernel.domain:define-flow
    (bg-status/k boundaries id &key on-ok on-partial on-error)
  "Every bg process started in this workspace, or only ID."
  (%reporting-boundary-errors "bg.status"
    (aitools.kernel.domain:flow-call
     (%call-with-bg-directory boundaries "bg.status")
     (:on-directory (directory)
       (flet ((report (records observed-total omitted)
                (let ((fields
                        (list (cons "items" (mapcar (lambda (record) (%status-item boundaries directory record))
                                                    records))
                              (cons "total" (length records))
                              (cons "observed_total" observed-total)
                              (cons "omitted" omitted))))
                  (if omitted
                      (aitools.kernel.domain:flow-continue :on-partial fields)
                      (aitools.kernel.domain:flow-continue :on-ok fields)))))
         (if id
             (aitools.kernel.domain:flow-call
              (%call-with-bg-record boundaries directory id)
              (:on-record (record)
                (report (list record) 1 nil))
              (:on-error (code message &key repairs candidates)
                (aitools.kernel.domain:flow-continue
                 :on-error code message :repairs repairs :candidates candidates)))
             (let ((ids (%recorded-bg-ids boundaries directory))
                   (records '())
                   (omitted '()))
               (dolist (listed-id ids)
                 (let* ((text (process-boundary-call boundaries :process-read-file-text (%bg-path directory
                                                 (aitools.process.domain:bg-record-file-name listed-id))))
                        (reason (if text
                                    (handler-case
                                        (progn
                                          (push (aitools.process.domain:parse-bg-record text listed-id) records)
                                          nil)
                                      (aitools.process.domain:invalid-bg-record () "invalid-record"))
                                    "record-unavailable")))
                   (when reason
                     (push (aitools.protocol.domain:json-object "id" listed-id "reason" reason)
                           omitted))))
               (report (nreverse records) (length ids) (nreverse omitted))))))
     (:on-error (code message &key repairs)
       (aitools.kernel.domain:flow-continue :on-error code message
         :repairs repairs)))))
