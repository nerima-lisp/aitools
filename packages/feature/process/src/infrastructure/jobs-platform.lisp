(in-package #:aitools.process.infrastructure)

;;; Choices that differ by platform take their inputs as arguments, so that
;;; either platform can run both sides.

(defun %jobs-read-boot-id (path)
  "The boot identifier in PATH, or NIL unless its first line has the 36
characters of a UUID."
  (%process-boundary-io ("reading the jobs boot identifier")
    (with-open-file (stream path)
      (let ((id (read-line stream nil)))
        (and id (= (length id) 36) id)))))

(defun %jobs-require-boot-id (id)
  (or id (%jobs-io-error "The jobs boot identifier is unavailable.")))

(defun %jobs-default-state-directory (platform uid)
  (format nil "~A/aitools-jobs-~D"
          (if (eq platform :linux) "/var/tmp" "/private/var/tmp")
          uid))

(defun %jobs-require-undumpable (prctl)
  "Clear the dumpable attribute through PRCTL, which takes prctl(2)'s arguments."
  ;; PR_SET_DUMPABLE is 4.
  (unless (zerop (funcall prctl 4 0 0 0 0))
    (%jobs-errno "disabling core dumps" (sb-alien:get-errno))))

(defun %jobs-listed-group-lingering-p (leader list-pids process-group)
  "Whether a process that LIST-PIDS reports may be another member of LEADER's
group. A failed listing proves nothing, so the group stays in use."
  (handler-case
      (loop for pid in (funcall list-pids)
            thereis (and (/= pid leader)
                         ;; A process gone since the listing may have left a child it omits.
                         (handler-case (= leader (funcall process-group pid))
                           (sb-posix:syscall-error () t))))
    (aitools.process.application:process-port-error () t)))

(defun %jobs-first-unmapped-descriptor (mappings)
  "The lowest descriptor above the standard ones and every target in MAPPINGS."
  (1+ (reduce (function max) mappings :key (function car) :initial-value 2)))
