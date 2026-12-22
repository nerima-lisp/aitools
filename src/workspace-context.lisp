;;;;
;;;; Per-invocation workspace facts the composition root owns: the resolved
;;;; real root (from the global `--root`), the per-workspace state directory derived
;;;; from it, and recovery of interrupted operations, which runs before every command.
;;;; Ports are built once in BUILD-APP, before argv is parsed, so the state
;;;; directory reaches them as a function that reads this invocation's root.
(in-package #:aitools/cli)

(defvar *invocation-workspace-root* nil
  "The real root path of the workspace the current invocation acts on, or
NIL when none could be resolved (e.g. `--root` names a missing directory).")

(defvar *invocation-workspace-object* nil)
(defvar *invocation-root-option* nil)
(defvar *invocation-root-identity* nil)
(defvar *invocation-state-directory* nil)

(defun current-state-directory ()
  "The state directory `<state>/<workspace-id>` for the current invocation, or NIL when
no workspace root was resolved."
  (or *invocation-state-directory*
      (when *invocation-workspace-root*
        (aitools.store.application:state-directory-for-root
         *invocation-workspace-root*
         :xdg-state-home (uiop:getenv "XDG_STATE_HOME")
         :home (uiop:getenv "HOME")))))

(defun %resolve-invocation-root (invocation)
  (aitools.workspace.application:call-with-resolved-root/k
   (aitools.workspace.infrastructure:make-host-workspace-boundaries)
   :root (option-value invocation :root)
   :on-resolved #'identity
   :on-error (lambda (reason path)
               (declare (ignore reason path))
               nil)))

(defun %workspace-root-identity (host root)
  (let* ((path (aitools.workspace.application:workspace-root-path root))
         (expected (aitools.workspace.application:workspace-root-real root))
         (real (aitools.workspace.application:resolve-real-path host path))
         (entry (and real (equal real expected)
                     (aitools.workspace.application:host-stat host real))))
    (and entry
         (aitools.workspace.application:workspace-entry-device entry)
         (aitools.workspace.application:workspace-entry-inode entry)
         (cons (aitools.workspace.application:workspace-entry-device entry)
               (aitools.workspace.application:workspace-entry-inode entry)))))

(defun %cached-invocation-root (host root)
  (and *invocation-workspace-object*
       *invocation-root-identity*
       (equal root *invocation-root-option*)
       (equal *invocation-root-identity*
              (%workspace-root-identity host *invocation-workspace-object*))
       *invocation-workspace-object*))

(defun %lock-timeout-ms (invocation)
  "The global `--lock-timeout` in milliseconds, the store default when absent,
or :INVALID when the value is not a duration."
  (let ((text (option-value invocation :lock-timeout)))
    (if (null text)
        aitools.store.application:+default-lock-timeout-ms+
        (handler-case (aitools.kernel.domain:duration-milliseconds
                       (aitools.kernel.domain:parse-duration text))
          (aitools.kernel.domain:invalid-duration-error () :invalid)))))
(defun %open-invocation-store (root &key (environment (cl-boundary-kit:make-environment)) boundaries)
  (let* ((base-boundaries
           (or boundaries (aitools.store.infrastructure:make-posix-store-io :root root :state-home (aitools.store.domain:state-home (cl-boundary-kit:environment-get environment "XDG_STATE_HOME") (cl-boundary-kit:environment-get environment "HOME")))))
         (store-boundaries
           (if *trace-session*
               (%trace-store-io base-boundaries)
               base-boundaries)))
    (aitools.store.infrastructure:make-posix-store
     root :environment environment :boundaries store-boundaries)))

(progn (defun %recover-invocation-workspace (root timeout)
  "Run startup recovery for the store at ROOT. Returns :BUSY when the lock
could not be taken, a (RECOVERY-ERROR . CONDITION) cons when recovery raised a
STORE-IO-ERROR or STORE-FORMAT-ERROR (a workspace whose recovery cannot
complete must not fail every command with INTERNAL.UNEXPECTED), or the list of
(op-id . action) conses otherwise. A normal entry's CAR is a string op-id, so
the :RECOVERY-ERROR keyword marker cannot collide with it."
  (block recover
    (handler-case
        (aitools.kernel.domain:flow-call
          (aitools.store.application:recover/k
           (%open-invocation-store root)
           :lock-timeout-ms timeout)
        (:on-rolled-forward (op-id)
          (declare (ignore op-id)))
        (:on-discarded (op-id)
          (declare (ignore op-id)))
        (:on-none ()
          nil)
        (:on-busy ()
          (return-from recover :busy))
        (:on-failed (condition entries)
          (declare (ignore entries))
          (error condition)))
      ((or aitools.store.application:store-io-error aitools.store.domain:store-format-error) (condition)
        (cons :recovery-error condition))))) (defvar *batch-recovered-root* nil)
(defvar *batch-recovered-identity* nil)
(defvar *batch-recovery-dirty* nil)

(defun %recovery-pending-p (root)
  "Whether the workspace at ROOT has a record to recover. A store that cannot be
listed counts as one, so that recovery reports the failure."
  (handler-case
      (aitools.store.application:pending-intents-p (%open-invocation-store root))
    (aitools.store.application:store-io-error () t)))

(defun %recover-invocation-if-needed (root timeout)
  "Startup recovery for ROOT. A `batch` element of the same workspace skips it
unless an earlier element failed or a record is waiting."
  (let ((same (and root *batch-recovered-root*
                   (equal root *batch-recovered-root*)
                   *invocation-root-identity*
                   (equal *invocation-root-identity* *batch-recovered-identity*))))
    (if (and same (not *batch-recovery-dirty*) (not (%recovery-pending-p root)))
        nil
        (let ((outcome (%recover-invocation-workspace root timeout)))
          (when (and same (not (eq outcome :busy))
                     (not (and (consp outcome) (eq (car outcome) :recovery-error))))
            (setf *batch-recovery-dirty* nil))
          outcome)))))

(defun %recovered-members (entries)
  "The (op-id . action) ENTRIES as the envelope's `recovered` plists."
  (mapcar (lambda (entry) (list :op-id (car entry) :action (cdr entry))) entries))

(defun %call-observing-recoveries (thunk)
  "(values result recovered): THUNK's value, and what its writes recovered on
taking the workspace lock, in order, as (:op-id ID :action ACTION) plists."
  (let* ((entries '())
         (aitools.store.application:*recovery-observer*
           (lambda (settled) (setf entries (append entries settled))))
         (result (funcall thunk)))
    (values result (%recovered-members entries))))

(aitools.kernel.domain:define-flow
 (call-with-invocation-workspace invocation &key on-ready on-busy on-invalid-timeout
                                 on-recovery-error)
 "Resolve the invocation's workspace, run startup recovery for it, and call
exactly one continuation: ON-READY (recovered) with *INVOCATION-WORKSPACE-ROOT*
bound, where RECOVERED is a list of (:op-id ID :action ACTION) plists;
ON-BUSY () when the recovery lock could not be taken; ON-INVALID-TIMEOUT
(text) when `--lock-timeout` is not a duration; ON-RECOVERY-ERROR (condition
root) when recovery itself raised a store I/O or format error. The
recovery outcome is captured before ON-READY runs, so a store error raised by
the command's own handler reaches the caller unchanged rather than being
mistaken for a recovery failure."
 (declare (type function on-ready on-busy on-invalid-timeout on-recovery-error))
 (let* ((timeout (%lock-timeout-ms invocation))
        (workspace (%resolve-invocation-root invocation))
        (root (and workspace (namestring (aitools.workspace.application:workspace-root-real workspace)))))
   (if (eq timeout :invalid)
       (aitools.kernel.domain:flow-continue
        :on-invalid-timeout
        (option-value invocation :lock-timeout))
       (let* ((*invocation-workspace-root* root)
              (*invocation-workspace-object* workspace)
              (*invocation-root-option* (option-value invocation :root))
              (*invocation-root-identity*
                (and workspace (%workspace-root-identity
                                (aitools.workspace.infrastructure:make-host-workspace-boundaries)
                                workspace)))
              (*invocation-state-directory*
                (and root (aitools.store.application:state-directory-for-root
                           root :xdg-state-home (uiop:getenv "XDG_STATE_HOME")
                           :home (uiop:getenv "HOME")))))
         (if (null root)
             (aitools.kernel.domain:flow-continue :on-ready nil)
             (let ((outcome (%recover-invocation-if-needed root timeout)))
               (cond
                 ((eq outcome :busy)
                  (aitools.kernel.domain:flow-continue :on-busy))
                 ((and (consp outcome) (eq (car outcome) :recovery-error))
                  (aitools.kernel.domain:flow-continue
                   :on-recovery-error (cdr outcome) root))
                 (t
                  (aitools.kernel.domain:flow-continue
                   :on-ready (%recovered-members outcome))))))))))
