(in-package #:aitools.process.infrastructure)

(defun %jobs-makeflag-words (flags)
  (let ((start nil)
        (escaped nil)
        (words nil))
    (loop for char across flags for offset from 0 do
      (cond
        (escaped (setf escaped nil))
        ((member char '(#\Space #\Tab #\Newline))
         (when start (push (subseq flags start offset) words) (setf start nil)))
        (t
         (unless start (setf start offset))
         (when (char= char #\\) (setf escaped t)))))
    (when start (push (subseq flags start) words))
    (nreverse words)))

(defun %jobs-env-prefix-p (prefix value)
  (and (<= (length prefix) (length value))
       (string= prefix value :end2 (length prefix))))

(defun %jobs-makeflags (flags cpus)
  (let ((words (%jobs-makeflag-words (or flags "")))
        (retained nil)
        (jobs (format nil "-j~D" cpus)))
    (when (and words (every (lambda (char) (char<= #\a (char-downcase char) #\z)) (first words)))
      (let ((short-flags (remove #\j (pop words))))
        (when (plusp (length short-flags)) (push short-flags retained))))
    (loop while words for word = (pop words) do
      (cond
        ((string= word "--")
         (return-from %jobs-makeflags
           (format nil "~{~A~^ ~}" (nconc (nreverse retained) (list jobs word) words))))
        ((member word '("-j" "--jobs" "--jobserver-auth" "--jobserver-fds") :test #'string=)
         (when (and words (or (member word '("--jobserver-auth" "--jobserver-fds") :test #'string=)
                              (every (lambda (char) (digit-char-p char)) (first words))))
           (pop words)))
        ((or (some (lambda (prefix) (%jobs-env-prefix-p prefix word))
                   '("--jobs=" "--jobserver-auth=" "--jobserver-fds="))
             (and (%jobs-env-prefix-p "-j" word) (every #'digit-char-p (subseq word 2)))))
        (t (push word retained))))
    (format nil "~{~A~^ ~}" (nreverse (cons jobs retained)))))

(defun %jobs-nix-config (config cpus)
  (with-output-to-string (output)
    (with-input-from-string (input (or config ""))
      (loop for line = (read-line input nil)
            while line
            unless (member (string-trim '(#\Space #\Tab) (subseq line 0 (position #\= line)))
                           '("max-jobs" "cores") :test #'string=)
              do (write-line line output)))
    (let ((jobs (isqrt cpus)))
      (format output "max-jobs = ~D~%cores = ~D~%" jobs (floor cpus jobs)))))

(defun %jobs-environment (cpus &optional id lifetime)
  (%environment-overlay
   (append
    (loop for key in '("AITOOLS_JOB_CPUS" "CARGO_BUILD_JOBS" "GOMAXPROCS"
                       "VITEST_MAX_WORKERS" "REINLOOM_TEST_WORKERS")
          collect (format nil "~A=~D" key cpus))
    (list (concatenate 'string "MAKEFLAGS=" (%jobs-makeflags (sb-posix:getenv "MAKEFLAGS") cpus))
          (concatenate 'string "NIX_CONFIG=" (%jobs-nix-config (sb-posix:getenv "NIX_CONFIG") cpus)))
    (when id
      (list (format nil "AITOOLS_JOB_ID=~A" id)
            (format nil "AITOOLS_JOB_LIFETIME_FD=~D" lifetime))))))

(defun %jobs-verify-spawn-state (environment)
  (let* ((prefix "AITOOLS_JOBS_TEST_STATE=")
         (expected (sb-posix:getenv "AITOOLS_JOBS_TEST_STATE"))
         (entries (remove-if-not (lambda (entry) (%jobs-env-prefix-p prefix entry)) environment)))
    (unless (equal entries (when expected (list (concatenate 'string prefix expected))))
      (%jobs-io-error "The jobs child environment contains a different state directory."))))
