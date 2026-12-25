(in-package #:aitools.similarity.test)

(describe "coverage gap b similarity pairs locations-only continuation"
  (it "keeps --locations-only in a truncated ranking's next command"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (loop for name in '("a.txt" "b.txt" "c.txt")
            for color in '("red" "blue" "green")
            do (aitools.test.support:write-text
                (concatenate 'string root "/" name)
                (format nil "alpha beta gamma delta epsilon zeta eta ~A" color)))
      (multiple-value-bind (code envelope stream)
          (aitools.test.support:run-aitools
           root (list "similar" "pairs" "--min" "0" "--min-words" "1"
                      "--limit" "1" "--locations-only"))
        (expect code :to-equal 3)
        (expect stream :to-equal :stdout)
        (expect (aitools.test.support:envelope-value envelope "truncated") :to-be t)
        (expect (search "--locations-only"
                        (aitools.test.support:envelope-value envelope "next_commands" 0))
                :to-be-truthy)))))

(describe "coverage gap b similarity phrase token limit"
  (it "refuses a phrase scan past the token limit"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text
       (concatenate 'string root "/big.txt")
       (format nil "~{~A~^ ~}" (make-list 200001 :initial-element "word")))
      (let ((boundaries
              (aitools.similarity.composition::make-similarity-dependencies :clock (cl-boundary-kit:make-clock)
               :workspace-host (aitools.workspace.infrastructure:make-host-workspace-boundaries)))
            (outcome nil))
        (aitools.similarity.application::%scan/k
         boundaries (list "big.txt") root nil :phrase 1 nil nil nil nil nil
         :on-error (lambda (code message &key repairs)
                     (declare (ignore message repairs))
                     (setf outcome code))
         :on-scanned (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (setf outcome :scanned)))
        (expect outcome :to-equal "refusal.too-large")))))

(describe "coverage gap b similarity scan condition handlers"
  (it "re-raises an extraction condition from the resource guard"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text
       (concatenate 'string root "/a.txt") "alpha beta gamma")
      (let ((boundaries
              (aitools.similarity.composition::make-similarity-dependencies :clock (cl-boundary-kit:make-clock)
               :workspace-host (aitools.workspace.infrastructure:make-host-workspace-boundaries))))
        (cl-weave:with-mocked-functions
            (((symbol-function 'aitools.similarity.domain:extract-scan-units)
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (error "injected extraction failure"))))
          (let ((message
                  (handler-case
                      (progn
                        (aitools.similarity.application::%scan/k
                         boundaries (list "a.txt") root nil :sentence 1
                         nil nil nil nil nil
                         :on-scanned (lambda (&rest arguments)
                                       (declare (ignore arguments)))
                         :on-error (lambda (&rest arguments)
                                     (declare (ignore arguments))))
                        :no-error)
                    (error (condition) (princ-to-string condition)))))
            (expect (search "injected extraction failure" message) :to-be-truthy))))))
  (it "re-raises a host read condition from the outer handler"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (aitools.test.support:write-text
       (concatenate 'string root "/a.txt") "alpha beta gamma")
      (let* ((real-host
               (aitools.workspace.infrastructure:make-host-workspace-boundaries))
             (host (cl-boundary-kit:boundary-context-with
                    real-host :workspace-read-octets
                    (lambda (&rest arguments)
                      (declare (ignore arguments))
                      (error "injected read failure"))))
             (boundaries
               (aitools.similarity.composition::make-similarity-dependencies :clock (cl-boundary-kit:make-clock)
                :workspace-host host))
             (message
               (handler-case
                   (progn
                     (aitools.similarity.application::%scan/k
                      boundaries (list "a.txt") root nil :sentence 1
                      nil nil nil nil nil
                      :on-scanned (lambda (&rest arguments)
                                    (declare (ignore arguments)))
                      :on-error (lambda (&rest arguments)
                                  (declare (ignore arguments))))
                     :no-error)
                 (error (condition) (princ-to-string condition)))))
        (expect (search "injected read failure" message) :to-be-truthy)))))

(describe "coverage gap b similarity whitespace-only paragraph breaks"
  (it "treats a line of spaces as a blank paragraph separator"
    (expect (aitools.similarity.domain::%paragraphs
             (format nil "alpha~%   ~%beta"))
            :to-equal '((0 . 6) (10 . 14)))))

(describe "coverage gap b similarity phrases max-runs continuation"
  (it "keeps --max-runs in a truncated phrase ranking's next command"
    (aitools.test.support:with-workspace (root state :chdir t)
      (declare (ignore state))
      (dolist (name '("a.txt" "b.txt" "c.txt"))
        (aitools.test.support:write-text
         (concatenate 'string root "/" name) "alpha bravo charlie delta"))
      (multiple-value-bind (code envelope stream)
          (aitools.test.support:run-aitools
           root '("similar" "phrases" "--words" "4" "--limit" "1" "--max-runs" "1"))
        (expect code :to-equal 3)
        (expect stream :to-equal :stdout)
        (expect (aitools.test.support:envelope-value envelope "truncated") :to-be t)
        (expect (search "--max-runs 1"
                        (aitools.test.support:envelope-value envelope "next_commands" 0))
                :to-be-truthy)))))

(describe "coverage gap b similarity pairs newer and tx continuations"
  (it "renders newer and tx options in a pair next command"
    (let ((command (aitools.similarity.application::%pairs-command-line
                    (list "a.txt") nil "tx1" :sentence :content "0.5" 1 1 :across
                    nil nil nil nil "1234" t)))
      (expect (search "--newer 1234" command) :to-be-truthy)
      (expect (search "--tx tx1" command) :to-be-truthy))))
