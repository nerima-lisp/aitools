(in-package #:aitools.journal.test)

(cl-weave/spec:defspec journal-transaction-model ()
  (:variables phase disk view prior)
  (:init (phase :idle) (disk "base") (view nil) (prior nil))
  (:action begin-tx
    (:guard (eq phase :idle))
    (:next (phase :open) (view "base")))
  (:action stage
    (:guard (eq phase :open))
    (:next (phase :staged) (view "base+")))
  (:action drop
    (:guard (eq phase :staged))
    (:next (phase :dropped) (view "base")))
  (:action drift
    (:guard (eq phase :staged))
    (:next (phase :drifted) (disk "external")))
  (:action rebase
    (:guard (eq phase :drifted))
    (:next (phase :rebased) (view "external+")))
  (:action commit-tx
    (:guard (member phase '(:staged :rebased :fault-validated :fault-prepared)))
    (:next (phase :committed) (prior disk) (disk view) (view nil)))
  (:action fail-after-validate (:guard (member phase '(:staged :rebased))) (:next (phase :fault-validated)))
  (:action fail-after-prepare (:guard (member phase '(:staged :rebased))) (:next (phase :fault-prepared)))
  (:action crash-commit
    (:guard (member phase '(:staged :rebased :fault-validated :fault-prepared)))
    (:next (phase :crashed) (prior disk) (disk view) (view nil)))
  (:action recover
    (:guard (eq phase :crashed))
    (:next (phase :recovered)))
  (:action abort-tx
    (:guard (member phase '(:open :staged :dropped :drifted :rebased :fault-validated :fault-prepared)))
    (:next (phase :aborted) (view nil)))
  (:action undo-tx
    (:guard (member phase '(:committed :recovered)))
    (:next (phase :undone) (disk prior)))
  (:invariant staged-view-only-in-open-phases (if (member phase '(:open :staged :dropped :drifted :rebased :fault-validated :fault-prepared)) (stringp view) (null view)))
  (:deadlock-check nil))

(defstruct journal-model-sut store path tx op (phase :idle) prior broken)

(defun check-journal-model (store broken hits)
  (let ((serial 0))
    (flet ((record (name) (incf (gethash name hits 0))))
      (cl-weave/spec:check-sequential-conformance
       (journal-transaction-model)
       :mode :tree :depth 8
       :reset (lambda ()
                (aitools.store.application:recover/k store
                  :on-rolled-forward #'identity :on-discarded #'identity
                  :on-none (constantly nil) :on-busy (lambda () (error "recovery busy"))
                  :on-failed (lambda () (error "recovery failed")))
                (let ((path (format nil "model-~D.txt" (incf serial))))
                  (put-file store path "base")
                  (make-journal-model-sut :store store :path path :broken broken)))
       :abstraction
       (lambda (sut)
         (list 'phase (journal-model-sut-phase sut)
               'disk (disk-text store (journal-model-sut-path sut))
               'view (when (member (journal-model-sut-phase sut)
                                   '(:open :staged :dropped :drifted :rebased :fault-validated :fault-prepared))
                       (tx-text store (journal-model-sut-tx sut) (journal-model-sut-path sut)))
               'prior (journal-model-sut-prior sut)))
       :operations
       (list
        (cons 'begin-tx (lambda (sut)
                          (record 'begin-tx)
                          (setf (journal-model-sut-tx sut) (begin store)
                                (journal-model-sut-phase sut) :open)))
        (cons 'stage (lambda (sut)
                       (record 'stage)
                       (stage-append store (journal-model-sut-tx sut) (journal-model-sut-path sut) "+")
                       (setf (journal-model-sut-phase sut) :staged)))
        (cons 'drop (lambda (sut)
                      (record 'drop)
                      (assert (eq :ok (run #'tx-drop-flow store (journal-model-sut-tx sut) "1")))
                      (setf (journal-model-sut-phase sut) :dropped)))
        (cons 'drift (lambda (sut)
                       (record 'drift)
                       (put-file store (journal-model-sut-path sut) "external")
                       (setf (journal-model-sut-phase sut) :drifted)))
        (cons 'rebase (lambda (sut)
                        (record 'rebase)
                        (assert (eq :ok (run #'tx-rebase-flow store (journal-model-sut-tx sut))))
                        (setf (journal-model-sut-phase sut) :rebased)))
        (cons 'commit-tx
              (lambda (sut)
                (record 'commit-tx)
                (setf (journal-model-sut-prior sut) (disk-text store (journal-model-sut-path sut)))
                (unless (journal-model-sut-broken sut)
                  (multiple-value-bind (kind fields) (run #'tx-commit-flow store (journal-model-sut-tx sut))
                    (assert (eq kind :ok))
                    (setf (journal-model-sut-op sut) (field fields "op_id"))))
                (setf (journal-model-sut-phase sut) :committed)))
        (cons 'fail-after-validate
              (lambda (sut)
                (record 'fail-after-validate)
                (multiple-value-bind (kind error)
                    (call-with-io-fault-at :after-validate
                      (lambda () (run #'tx-commit-flow store (journal-model-sut-tx sut))))
                  (assert (eq kind :error))
                  (assert (equal (getf error :code) "environment.io")))
                (setf (journal-model-sut-phase sut) :fault-validated)))
        (cons 'fail-after-prepare
              (lambda (sut)
                (record 'fail-after-prepare)
                (multiple-value-bind (kind error)
                    (call-with-io-fault-at :after-prepare
                      (lambda () (run #'tx-commit-flow store (journal-model-sut-tx sut))))
                  (assert (eq kind :error))
                  (assert (equal (getf error :code) "environment.io")))
                (setf (journal-model-sut-phase sut) :fault-prepared)))
        (cons 'crash-commit
              (lambda (sut)
                (record 'crash-commit)
                (setf (journal-model-sut-prior sut) (disk-text store (journal-model-sut-path sut)))
                (multiple-value-bind (kind error)
                    (call-with-io-fault-at :after-apply
                      (lambda () (run #'tx-commit-flow store (journal-model-sut-tx sut))))
                  (assert (eq kind :error))
                  (assert (equal (getf error :code) "environment.io"))
                  (setf (journal-model-sut-op sut)
                        (field (json-alist (first (getf error :diagnostics))) "op_id")
                        (journal-model-sut-phase sut) :crashed))))
        (cons 'recover
              (lambda (sut)
                (record 'recover)
                (assert (equal (aitools.store.application:recover/k store
                                 :on-rolled-forward #'identity :on-discarded #'identity
                                 :on-none (constantly :none) :on-busy (constantly :busy)
                                 :on-failed (constantly :failed))
                               (list (cons (journal-model-sut-op sut) "rolled-forward"))))
                (setf (journal-model-sut-phase sut) :recovered)))
        (cons 'abort-tx (lambda (sut)
                          (record 'abort-tx)
                          (assert (eq :ok (run #'tx-abort-flow store (journal-model-sut-tx sut))))
                          (assert (eq :no-tx (tx-text store (journal-model-sut-tx sut) (journal-model-sut-path sut))))
                          (setf (journal-model-sut-phase sut) :aborted)))
        (cons 'undo-tx (lambda (sut)
                         (record 'undo-tx)
                         (assert (eq :ok (undo store (journal-model-sut-op sut))))
                         (setf (journal-model-sut-phase sut) :undone))))))))

(describe "journal transaction model"
  (cl-weave/spec:it-spec "journal store transitions conform"
  (let ((conformance (call-with-append-replayer
     (lambda ()
       (call-with-temp-store
        (lambda (store)
          (let ((hits (make-hash-table)))
            (prog1 (check-journal-model store nil hits)
              (dolist (action '(begin-tx stage drop drift rebase commit-tx fail-after-validate fail-after-prepare crash-commit recover abort-tx undo-tx))
                (assert (plusp (gethash action hits 0)) () "unreached transition ~S" action)))))
        :io nil)))))
    (assert (cl-weave/spec:spec-result-passed-p conformance))
    (cl-weave/spec:explore-spec (journal-transaction-model) :max-depth 8)))
  (it "journal store transitions conform broken commit is detected"
    (call-with-append-replayer
     (lambda ()
       (call-with-temp-store
        (lambda (store)
          (let ((broken (check-journal-model store t (make-hash-table))))
            (expect (cl-weave/spec:spec-result-passed-p broken) :to-be-falsy)))
        :io nil)))))
