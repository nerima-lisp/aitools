(in-package #:aitools.edit.test)

(describe "coverage gap b org option validation"
  (it "rejects invalid agenda limits and offsets"
    (let ((boundaries (cl-boundary-kit:make-boundary-context)))
      (dolist (arguments (list (list :offset -1) (list :offset "x")
                               (list :limit -1) (list :limit "x")))
        (expect (apply #'org-flow-error-code
                       (function aitools.org.application:org-agenda/k)
                       boundaries arguments)
                :to-equal "argument.invalid"))))
  (it "rejects invalid query limits and offsets"
    (let ((boundaries (cl-boundary-kit:make-boundary-context)))
      (dolist (arguments (list (list :offset -1) (list :offset "x")
                               (list :limit -1) (list :limit "x")))
        (expect (apply #'org-flow-error-code
                       (function aitools.org.application:org-query/k)
                       boundaries
                       :match "LEVEL=1" :at "2026-10-19T09:00:00" :tz "UTC"
                       arguments)
                :to-equal "argument.invalid"))))
  (it "pages an agenda with a non-negative limit and offset"
    (call-with-edit-workspace
     (lambda ()
       (put "agenda.org"
            (format nil "#+TODO: TODO | DONE~%* TODO One~%SCHEDULED: <2026-10-19 Mon>~%* TODO Two~%SCHEDULED: <2026-10-20 Tue>~%"))
       (let ((boundaries (make-org-write-flow-boundaries)))
         (multiple-value-bind (kind fields)
             (run-org-flow (function aitools.org.application:org-agenda/k) boundaries
                           :path "agenda.org" :root *root*
                           :from "2026-10-19" :through "2026-10-20"
                           :at "2026-10-19T09:00:00" :tz "UTC"
                           :dst-policy "compatible" :limit 10)
           (expect kind :to-be :ok)
           (expect (field fields "count") :to-be 2))
         (multiple-value-bind (kind fields)
             (run-org-flow (function aitools.org.application:org-agenda/k) boundaries
                           :path "agenda.org" :root *root*
                           :from "2026-10-19" :through "2026-10-20"
                           :at "2026-10-19T09:00:00" :tz "UTC"
                           :dst-policy "compatible" :limit 1 :offset 1)
           (expect kind :to-be :ok)
           (expect (field fields "count") :to-be 1))))))
  (it "pages a query with a non-negative limit and offset"
    (call-with-edit-workspace
     (lambda ()
       (put "query.org" (format nil "* TODO One~%* TODO Two~%"))
       (let ((boundaries (make-org-write-flow-boundaries)))
         (multiple-value-bind (kind fields)
             (run-org-flow (function aitools.org.application:org-query/k) boundaries
                           :path "query.org" :root *root* :match "LEVEL=1"
                           :at "2026-10-19T09:00:00" :tz "UTC"
                           :dst-policy "compatible" :limit 2)
           (expect kind :to-be :ok)
           (expect (field fields "count") :to-be 2))
         (multiple-value-bind (kind fields)
             (run-org-flow (function aitools.org.application:org-query/k) boundaries
                           :path "query.org" :root *root* :match "LEVEL=1"
                           :at "2026-10-19T09:00:00" :tz "UTC"
                           :dst-policy "compatible" :limit 1 :offset 1)
           (expect kind :to-be :ok)
           (expect (field fields "count") :to-be 1)
           (expect (json-field (elt (field fields "matches") 0) "title")
                   :to-equal "Two")))))))

(describe "coverage gap b org archive expect-hash rejection"
  (it "forwards the missing expect-hash refusal of an existing destination"
    (call-with-edit-workspace
     (lambda ()
       (put "source.org" +archive-cov-source+)
       (put "archive.org" (format nil "* Archived~%"))
       (multiple-value-bind (kind fields)
           (run-org-flow (function aitools.org.application:org-archive/k)
                         (make-org-write-flow-boundaries)
                         :path "source.org" :to "archive.org"
                         :target-heading "Archived" :match "/DONE"
                         :at "2026-10-19T09:00:00" :tz "UTC"
                         :dst-policy "compatible" :root *root*)
         (expect kind :to-be :error)
         (expect (getf fields :code) :to-equal "argument.invalid")
         (expect (getf fields :message) :to-contain "needs --expect-hash")
         (expect (getf fields :repairs) :to-be-truthy))))))

(describe "coverage gap b org read condition rethrow"
  (it "re-raises a condition thrown while reading a document"
    (call-with-edit-workspace
     (lambda ()
       (put "a.org" (format nil "* Item~%"))
       (let* ((boundaries (make-org-write-flow-boundaries))
              (broken (cl-boundary-kit:boundary-context-with
                       boundaries :org-parse
                       (lambda (octets &rest arguments)
                         (if (zerop (length octets))
                             (apply (cl-boundary-kit:boundary-context-require
                                     boundaries :org-parse)
                                    octets arguments)
                             (error "injected org parse failure")))))
              (message
                (handler-case
                    (progn
                      (run-org-flow (function aitools.org.application:org-query/k) broken
                                    :path "a.org" :root *root* :match "LEVEL=1"
                                    :at "2026-10-19T09:00:00" :tz "UTC"
                                    :dst-policy "compatible")
                      nil)
                  (error (condition) (princ-to-string condition)))))
         (expect (search "injected org parse failure" message) :to-be-truthy))))))

(describe "coverage gap b org planning marker line bounds"
  (it "returns zero for a long non-marker section body"
    (let* ((document (%org-coverage-document (format nil "* Entry~%    hello world~%")))
           (engine (aitools.org.domain:org-document-engine-value document))
           (heading (find :headline
                          (org-kit:node-children (org-kit:document-root engine))
                          :key (function org-kit:node-type))))
      (expect (aitools.org.infrastructure::%planning-marker-count
               engine heading "SCHEDULED:")
              :to-be 0))))

(describe "coverage gap b org planning candidate length bounds"
  (it "checks a short CLOSED marker line against longer candidates"
    (let* ((document (%org-coverage-document (format nil "* Entry~%CLOSED:x~%")))
           (engine (aitools.org.domain:org-document-engine-value document))
           (heading (find :headline
                          (org-kit:node-children (org-kit:document-root engine))
                          :key (function org-kit:node-type))))
      (expect (aitools.org.infrastructure::%planning-marker-count
               engine heading "CLOSED:")
              :to-be 1))))
