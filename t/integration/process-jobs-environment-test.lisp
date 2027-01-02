(in-package #:aitools.process.integration-test)

(defun call-with-environment-variables (entries function)
  "Call FUNCTION with each (NAME . VALUE) of ENTRIES set, or unset when VALUE is
NIL, then restore the previous values."
  (let ((previous (loop for (name . nil) in entries
                        collect (cons name (sb-posix:getenv name)))))
    (flet ((assign (pairs)
             (loop for (name . value) in pairs
                   do (if value
                          (sb-posix:setenv name value 1)
                          (sb-posix:unsetenv name)))))
      (unwind-protect (progn (assign entries) (funcall function))
        (assign previous)))))

(describe "jobs parallelism environment (integration)"
  (it "splits MAKEFLAGS on blanks and keeps escaped blanks inside a word"
    (expect (aitools.process.infrastructure::%jobs-makeflag-words
             (format nil "  a\\ b~Cc~%d " #\Tab))
            :to-equal '("a\\ b" "c" "d"))
    (expect (aitools.process.infrastructure::%jobs-makeflag-words "tail") :to-equal '("tail")))
  (it-each (((nil "-j4"))
            (("kj" "k -j4"))
            (("j" "-j4"))
            (("-k -j 8" "-k -j4"))
            (("-j all" "all -j4"))
            (("-j" "-j4"))
            (("--jobserver-auth" "-j4"))
            (("--jobs 3 --jobserver-auth a --jobserver-fds 3,4 -j --output-sync"
              "--output-sync -j4"))
            (("--jobs=3 --jobserver-auth=x --jobserver-fds=1,2 -j12 -jfoo" "-jfoo -j4"))
            (("-k -- VAR=-j9" "-k -j4 -- VAR=-j9")))
      "replaces every jobs option in MAKEFLAGS ~S"
      (case-entry)
    (destructuring-bind (flags expected) case-entry
      (expect (aitools.process.infrastructure::%jobs-makeflags flags 4) :to-equal expected)))
  (it "replaces the Nix parallelism settings and keeps the other lines"
    (expect (aitools.process.infrastructure::%jobs-nix-config nil 4)
            :to-equal (format nil "max-jobs = 2~%cores = 2~%"))
    (expect (aitools.process.infrastructure::%jobs-nix-config
             (format nil "experimental-features = flakes~%  max-jobs = 9~%cores=1~%# note~%") 7)
            :to-equal (format nil "experimental-features = flakes~%# note~%max-jobs = 2~%cores = 3~%")))
  (it "gives the child its CPU count, job identity, and lifetime descriptor"
    (call-with-environment-variables
     '(("MAKEFLAGS" . "k") ("NIX_CONFIG" . "sandbox = true")
       ("AITOOLS_JOB_ID") ("AITOOLS_JOB_LIFETIME_FD"))
     (lambda ()
       (let ((environment (aitools.process.infrastructure::%jobs-environment 4 "job-1" 9)))
         (dolist (entry (list "AITOOLS_JOB_CPUS=4" "CARGO_BUILD_JOBS=4" "GOMAXPROCS=4"
                              "VITEST_MAX_WORKERS=4" "REINLOOM_TEST_WORKERS=4"
                              "MAKEFLAGS=k -j4"
                              (format nil "NIX_CONFIG=sandbox = true~%max-jobs = 2~%cores = 2~%")
                              "AITOOLS_JOB_ID=job-1" "AITOOLS_JOB_LIFETIME_FD=9"))
           (expect (count entry environment :test (function string=)) :to-be 1)))
       (expect (find-if (lambda (entry) (eql 0 (search "AITOOLS_JOB_ID=" entry)))
                        (aitools.process.infrastructure::%jobs-environment 4))
               :to-be nil))))
  (it "refuses a child environment whose test state directory differs"
    (let ((entry "AITOOLS_JOBS_TEST_STATE=/state"))
      (call-with-environment-variables
       '(("AITOOLS_JOBS_TEST_STATE"))
       (lambda ()
         (expect (aitools.process.infrastructure::%jobs-verify-spawn-state nil) :to-be nil)
         (signals aitools.process.application:process-port-error
           (aitools.process.infrastructure::%jobs-verify-spawn-state (list entry)))))
      (call-with-environment-variables
       '(("AITOOLS_JOBS_TEST_STATE" . "/state"))
       (lambda ()
         (expect (aitools.process.infrastructure::%jobs-verify-spawn-state (list "A=1" entry))
                 :to-be nil)
         (signals aitools.process.application:process-port-error
           (aitools.process.infrastructure::%jobs-verify-spawn-state nil))
         (signals aitools.process.application:process-port-error
           (aitools.process.infrastructure::%jobs-verify-spawn-state
            (list "AITOOLS_JOBS_TEST_STATE=/other")))))))
  (it "reads an inherited job token only from a well-formed identity and descriptor"
    (flet ((token (id fd)
             (call-with-environment-variables
              (list (cons "AITOOLS_JOB_ID" id) (cons "AITOOLS_JOB_LIFETIME_FD" fd))
              (lambda ()
                (multiple-value-list (aitools.process.infrastructure::%jobs-inherited-token))))))
      (expect (token "job-3" "3") :to-equal '("job-3" 3))
      (expect (token "job-3" "2147483647") :to-equal '("job-3" 2147483647))
      (loop for (id fd) in '((nil "3") ("job-0" "3") ("job-3" nil) ("job-3" "")
                             ("job-3" "00000000003") ("job-3" "3a") ("job-3" "2")
                             ("job-3" "2147483648"))
            do (expect (first (token id fd)) :to-be nil)))))
