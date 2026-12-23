;;;;
;;;; `archive list --tx` and `archive read --tx` never read an archive past
;;;; the reader limit, not even to record it in the tx's read set.
(in-package #:aitools.integration.inspect-cli-test)

(defun %call-with-oversized-archive (function)
  "Call FUNCTION (file boundaries workspace tx unbounded-reads) with big.zip one
byte over the limit; UNBOUNDED-READS returns how often it was read without one."
  (aitools.test.support:with-workspace (workspace state)
    (declare (ignore state))
    (let* ((file (string-right-trim "/" (ws-file workspace "big.zip" "")))
           (store (open-store workspace))
           (io (aitools.store.application:store-boundaries store))
           (read-file (cl-boundary-kit:boundary-context-require io :read-file))
           (unbounded 0)
           (counting
             (aitools.store.application:make-store
              (cl-boundary-kit:boundary-context-with
               io :read-file
               (lambda (path &rest options)
                 (cond ((or (not (uiop:string-suffix-p path "/big.zip"))
                            (getf options :max-bytes))
                        (apply read-file path options))
                       (t (incf unbounded)
                          (make-array 0 :element-type '(unsigned-byte 8))))))
              (aitools.store.application:store-root store)
              (aitools.store.application:workspace-state-root
               (aitools.store.application:store-state-directory store)))))
      (sb-posix:truncate file (1+ aitools.text.domain:+archive-max-input-bytes+))
      (funcall function file
               (aitools.inspect.composition::make-inspect-dependencies
                :workspace-host (aitools.workspace.infrastructure:make-host-workspace-boundaries)
                :text-source (aitools.text.infrastructure:make-host-text-source)
                :open-store (constantly counting)
                :state-directory-function (constantly nil))
               workspace (begin-tx store) (lambda () unbounded)))))

(describe "archive commands on an oversized archive in a tx"
  (it "refuses archive read without an unbounded read"
    (%call-with-oversized-archive
     (lambda (file boundaries workspace tx unbounded-reads)
       (let* ((result (aitools.protocol.application:call-with-command-result/k
                       (lambda (&rest continuations)
                         (apply #'aitools.inspect.application:archive-read-flow
                                boundaries file "a.txt" :root workspace :tx tx continuations))))
              (fields (aitools.protocol.application:command-result-fields result)))
         (expect (funcall unbounded-reads) :to-be 0)
         (expect (aitools.protocol.application:command-result-kind result) :to-be :error)
         (expect (getf fields :code) :to-equal "refusal.too-large")
         (expect (getf fields :message) :to-contain "exceeds archive reader limit")
         (expect (getf (first (getf fields :repairs)) :command) :to-contain "aitools")))))

  (it "refuses archive list without an unbounded read"
    (%call-with-oversized-archive
     (lambda (file boundaries workspace tx unbounded-reads)
       (let* ((result (aitools.protocol.application:call-with-command-result/k
                       (lambda (&rest continuations)
                         (apply #'aitools.inspect.application:archive-list-flow
                                boundaries file :root workspace :tx tx continuations))))
              (fields (aitools.protocol.application:command-result-fields result)))
         (expect (funcall unbounded-reads) :to-be 0)
         (expect (aitools.protocol.application:command-result-kind result) :to-be :error)
         (expect (getf fields :code) :to-equal "refusal.too-large"))))))

(defun %run-archive-flow (flow boundaries arguments workspace tx)
  (aitools.protocol.application:command-result-kind
   (aitools.protocol.application:call-with-command-result/k
    (lambda (&rest continuations)
      (apply flow boundaries (append arguments (list :root workspace :tx tx) continuations))))))

(describe "archive commands on a small staged archive over an oversized disk file"
  (it "answers from the staged archive and keeps no read record of the disk file"
    (aitools.test.support:with-workspace (workspace state)
      (declare (ignore state))
      (let* ((file (string-right-trim "/" (ws-file workspace "big.zip" (zip-of "old.txt" "o"))))
             (store (open-store workspace))
             (tx (begin-tx store))
             (boundaries (aitools.inspect.composition::make-inspect-dependencies
                          :workspace-host (aitools.workspace.infrastructure:make-host-workspace-boundaries)
                          :text-source (aitools.text.infrastructure:make-host-text-source)
                          :open-store (constantly store)
                          :state-directory-function (constantly nil))))
        (flet ((run-read (entry)
                 (%run-archive-flow #'aitools.inspect.application:archive-read-flow
                                    boundaries (list file entry) workspace tx)))
          (expect (run-read "old.txt") :to-be :ok)
          (aitools.store.application:tx-stage/k
           store tx (list "test")
           (lambda (view commit reject)
             (declare (ignore view reject))
             (funcall commit (list (aitools.store.domain:write-file-request
                                    "big.zip" (zip-of "a.txt" "staged")))))
           :on-staged (lambda (tx-op results) (declare (ignore results)) tx-op)
           :on-rejected (lambda (code &rest rest) (declare (ignore rest)) (fail code))
           :on-not-found (lambda () (fail "tx not found"))
           :on-busy (lambda () (fail "busy")))
          (sb-posix:truncate file (1+ aitools.text.domain:+archive-max-input-bytes+))
          (expect (run-read "a.txt") :to-be :ok)
          (expect (%run-archive-flow #'aitools.inspect.application:archive-list-flow
                                     boundaries (list file) workspace tx)
                  :to-be :ok)
          (aitools.store.application:tx-status/k
           store tx
           :on-status (lambda (status)
                        (expect (aitools.store.application::tx-status-stale-reads status) :to-be nil)
                        (expect (aitools.store.application::tx-status-drift status)
                                :to-equal '("big.zip")))
           :on-not-found (lambda () (fail "tx not found"))))))))
