(in-package #:aitools.env.test)

(describe "aitools.env.application network and disk"
  #+linux
  (cl-weave:it-property "applies generated network limits to sorted interfaces"
    ((limit (cl-weave:gen-integer :min 1 :max 1000)))
  (multiple-value-bind (kind fields)
      (run-flow (function sys-network/k)
                (make-fake-env-boundaries
                 :identity (list "Linux" "test" "generic")
                 :files (list (cons "/proc/net/dev" *network-linux-text*)))
                :limit limit)
    (expect kind :to-be (if (< limit 2) :partial :ok))
    (expect (field fields "total") :to-be 2)
    (expect (field fields "limit") :to-be limit)
    (expect (field fields "truncated") :to-be (if (< limit 2) t json-kit:+json-false+))
    (expect (field fields "basis") :to-equal "cumulative_interface_counters")
    (expect (object-field (field fields "units") "bytes") :to-equal "bytes")
    (expect (length (field fields "items")) :to-be (min limit 2))
    (expect (object-field (first (field fields "items")) "name") :to-equal "a0")))
  #+linux
  (it "uses the default limit and accepts the network limit boundaries"
  (let ((boundaries (make-fake-env-boundaries
                     :identity *linux-identity*
                     :files (list (cons "/proc/net/dev" *network-linux-text*)))))
    (multiple-value-bind (kind fields) (run-flow (function sys-network/k) boundaries)
      (expect kind :to-be :ok)
      (expect (field fields "limit") :to-be 100)
      (expect (field fields "total") :to-be 2)
      (expect (field fields "truncated") :to-be json-kit:+json-false+))
    (dolist (limit (list 1 2 3 999 1000))
      (multiple-value-bind (kind fields) (run-flow (function sys-network/k) boundaries :limit limit)
        (expect kind :to-be (if (= limit 1) :partial :ok))
        (expect (length (field fields "items")) :to-be (min 2 limit))))))

  #+darwin
  (it "ignores a counterfeit netstat on PATH"
    (let* ((path "/untrusted/bin")
           (counterfeit "/untrusted/bin/netstat")
           (host (make-fake-host
                  :programs (list (cons "/usr/sbin/netstat" (exits-with *network-darwin-text*))
                                  (cons counterfeit (exits-with "invalid"))))))
      (expect (run-flow (function sys-network/k)
                        (make-fake-env-boundaries :host host :environment (list (cons "PATH" path))
                                                  :executables (list counterfeit)))
              :to-be :ok)
      (expect (find counterfeit (fake-host-runs host) :key (function first) :test (function equal))
              :to-be nil)
      (expect (fake-host-runs host) :to-equal (list (list "/usr/sbin/netstat" (list "-ibn"))))))
  #+darwin
(flet ((network-limit-p (limit alter)
         (let ((host (make-fake-host :programs (list (cons "/usr/sbin/netstat" (exits-with *network-darwin-text*))))))
           (multiple-value-bind (kind fields) (run-flow #'sys-network/k (make-fake-env-boundaries :host host) :limit limit)
             (let ((items (funcall alter (field fields "items"))))
               (and (eq kind (if (= limit 1) :partial :ok))
                    (equal (field fields "source") "netstat -ibn")
                    (eql (field fields "total") 2) (eql (field fields "limit") limit)
                    (= (length items) (min limit 2))
                    (equal (object-field (first items) "name") "a0")
                    (eql (object-field (first items) "rx_bytes") 700)
                    (equal (fake-host-runs host) (list (list "/usr/sbin/netstat" (list "-ibn"))))))))))
  (cl-weave:it-property "applies generated Darwin network limits using trusted netstat"
      ((limit (cl-weave:gen-integer :min 1 :max 1000)))
    (expect (network-limit-p limit #'identity) :to-be-truthy))
  (it "applies generated Darwin network limits using trusted netstat broken off-by-one limit"
    (let ((broken (network-limit-p 2 (lambda (items) (subseq items 0 1)))))
      (expect broken :to-be-falsy))))
  #+darwin
  (it "accepts Darwin network limit boundaries"
  (dolist (limit (list 1 2 3 999 1000))
    (let ((host (make-fake-host :programs (list (cons "/usr/sbin/netstat"
                                                     (exits-with *network-darwin-text*))))))
      (multiple-value-bind (kind fields)
          (run-flow (function sys-network/k) (make-fake-env-boundaries :host host) :limit limit)
        (expect kind :to-be (if (= limit 1) :partial :ok))
        (expect (length (field fields "items")) :to-be (min limit 2))))))
  (it-each ((0) (1001) (-1) (1.5)) "rejects out of range network limit ~S" (limit)
    (multiple-value-bind (kind error) (run-flow #'sys-network/k (make-fake-env-boundaries) :limit limit)
      (expect kind :to-be :error)
      (expect (first error) :to-equal "argument.invalid")))
  (it "does not turn unavailable or unsupported counters into an empty success"
    (dolist (identity '(("Other" "1" "generic") ("Linux" "1" "generic") ("Darwin" "1" "generic")))
      (multiple-value-bind (kind error) (run-flow #'sys-network/k (make-fake-env-boundaries :identity identity))
        (expect kind :to-be :error)
        (expect (first error) :to-equal "environment.unavailable"))))
  (cl-weave:it-property "reports generated filesystem capacity and available bytes"
    ((available (cl-weave:gen-integer :min 0 :max 1000000000))
     (used (cl-weave:gen-integer :min 0 :max 1000000000)))
  (let ((total (+ available used)))
    (multiple-value-bind (kind fields)
        (run-flow (function sys-disk/k) (make-fake-env-boundaries :space (list total available)))
      (expect kind :to-be :ok)
      (expect (field fields "path") :to-equal "/work")
      (expect (field fields "scope") :to-equal "filesystem_containing_path")
      (expect (field fields "total_bytes") :to-be total)
      (expect (field fields "available_bytes") :to-be available)
      (expect (field fields "available_basis") :to-equal "unprivileged_available_blocks"))))
  (it "rejects inconsistent disk capacity values"
    (dolist (space (list nil (list 100 101) (list 100 -1)))
      (multiple-value-bind (kind error)
          (run-flow (function sys-disk/k) (make-fake-env-boundaries :space space))
        (expect kind :to-be :error)
        (expect (first error) :to-equal "environment.unavailable")))))
