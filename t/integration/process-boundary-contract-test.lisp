(in-package #:aitools.process.integration-test)

(defun process-source-files (directory)
  (append
   (remove-if-not
    (lambda (path)
      (string-equal (pathname-type path) "lisp"))
    (uiop:directory-files directory))
   (mapcan #'process-source-files (uiop:subdirectories directory))))

(defun process-uses-old-boundary-symbol-p ()
  (some
   (lambda (source)
     (search (concatenate (quote string) "process-po" "rts") (uiop:read-file-string source) :test #'char-equal))
   (process-source-files #p"packages/feature/process/src/")))

(describe "aitools process boundary contract"
          (it "removes old process boundary symbols from production source"
              (expect (process-uses-old-boundary-symbol-p) :to-be nil))
          (it "registers every required application capability in composition"
              (let* ((keys
                      (append
                       '(:process-run-program :jobs-with-state
                                              :jobs-prepare-command
                                              :jobs-release-gate
                                              :jobs-exec-status
                                              :jobs-discard-gated-worker
                                              :jobs-with-terminal
                                              :jobs-release-caller-signals
                                              :jobs-exec-inherited
                                              :jobs-observe-state
                                              :jobs-read-log-snapshot
                                              :jobs-wait-query
                                              :jobs-stop-child-group
                                              :jobs-launch-supervisor
                                              :process-read-file-text)
                       '(:process-list-pids
                                               :process-process-info
                                               :process-safe-target-p
                                               :process-signal-process
                                               :process-tcp-connectable-p
                                               :clock
                                               :sleeper
                                               :workspace-host
                                               :process-temporary-directory)))
                     (boundaries
                      (aitools.process.composition::make-process-dependencies))
                     (provided
                      (mapcar
                       (lambda (key)
                         (let ((capability
                                (cl-boundary-kit:boundary-context-require
                                 boundaries
                                 key)))
                           (case key
                             (:workspace-host)
                             ((:clock :sleeper)
                              (expect (typep capability (find-class (find-symbol (symbol-name key) :cl-boundary-kit)))
                                      :to-be t))
                             (t (expect (functionp capability) :to-be t)))
                           key))
                       keys)))
                (expect (length keys) :to-be 24)
                (expect provided :to-equal keys))))
