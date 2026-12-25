(in-package #:aitools.store.application)

(defun %tx-scan-staged (view)
  (let ((staged (make-hash-table :test (function equal))))
    (maphash (lambda (path entry) (setf (gethash path staged) (tx-path-staged entry)))
             (tx-index-paths (store-view-index view)))
    staged))

(defun %tx-scan-tables (staged)
  (let ((children (make-hash-table :test (function equal)))
        (implied (make-hash-table :test (function equal))))
    (maphash
     (lambda (path state)
       (let ((parent (or (aitools.workspace.domain:path-parent path) "")))
         (push (cons (aitools.workspace.domain:path-basename path) state) (gethash parent children)))
       (unless (entry-state-absent-p state)
         (loop for directory = (aitools.workspace.domain:path-parent path)
                 then (aitools.workspace.domain:path-parent directory)
               while (and directory (string/= directory ""))
               do (pushnew (aitools.workspace.domain:path-basename directory)
                           (gethash (or (aitools.workspace.domain:path-parent directory) "") implied)
                           :test (function string=)))))
     staged)
    (values children implied)))

(defun %new-directory-mode-reader (store)
  "A function returning the mode commit's mkdir gives a directory staged
without one, read once at the first call: most scans need none."
  (let ((mode nil))
    (lambda () (or mode (setf mode (%io store new-directory-mode))))))

(defun %tx-scan-mode (view state disk new-directory-mode)
  (declare (type function new-directory-mode))
  (cond ((eq (entry-state-kind state) :symlink) (%io (store-view-store view) symlink-mode))
        ((entry-state-mode state))
        (disk (aitools.workspace.application:workspace-entry-mode disk))
        ((eq (entry-state-kind state) :directory) (funcall new-directory-mode))
        (t +default-file-mode+)))

(defun %tx-scan-entry (view path name state disk now new-directory-mode)
  (let ((kind (entry-state-kind state)))
    (aitools.workspace.application:make-workspace-entry
     :name name :kind kind
     :size (case kind (:file (length (or (view-read-file view path) #()))) (:symlink (length (string-octets (entry-state-target state)))) (otherwise 0))
     :mtime (or (entry-state-mtime state)
                (and disk (aitools.workspace.application:workspace-entry-mtime disk)) now)
     :mode (%tx-scan-mode view state disk new-directory-mode))))

(defun %tx-scan-list (view children implied now new-directory-mode relative disk)
  (let ((entries (copy-list disk)))
    (flet ((lookup (name)
             (find name entries :key (function aitools.workspace.application:workspace-entry-name)
                   :test (function string=))))
      (dolist (pair (gethash relative children))
        (let* ((name (car pair)) (state (cdr pair)) (old (lookup name)))
          (setf entries (remove old entries))
          (unless (entry-state-absent-p state)
            (push (%tx-scan-entry view (aitools.workspace.domain:join-path relative name)
                                  name state old now new-directory-mode)
                  entries))))
      (dolist (name (gethash relative implied))
        (unless (lookup name)
          (push (%tx-scan-entry view (aitools.workspace.domain:join-path relative name)
                                name (directory-state) nil now new-directory-mode)
                entries))))
    entries))

(defun make-tx-workspace-overlay (view now)
  (let ((staged (%tx-scan-staged view))
        (new-directory-mode (%new-directory-mode-reader (store-view-store view))))
    (multiple-value-bind (children implied) (%tx-scan-tables staged)
      (values
       (aitools.workspace.application:make-workspace-overlay
        :list-directory (lambda (relative disk) (%tx-scan-list view children implied now new-directory-mode relative disk))
        :read-octets (lambda (relative)
                       (multiple-value-bind (state present) (gethash relative staged)
                         (if present
                             (values t (and (eq (entry-state-kind state) :file)
                                            (view-read-file view relative)))
                             (values nil nil)))))
       staged))))

(aitools.kernel.domain:define-flow
    (call-with-tx-scan-view/k store tx-id &key on-view on-not-found)
  (aitools.kernel.domain:flow-call
      (call-with-tx-view/k store tx-id)
    (:on-not-found () (aitools.kernel.domain:flow-continue :on-not-found))
    (:on-view (view)
      (multiple-value-bind (overlay staged)
          (make-tx-workspace-overlay
           view (aitools.kernel.domain:universal-time-to-unix-seconds
                 (cl-boundary-kit:clock-now (store-clock store))))
        (aitools.kernel.domain:flow-continue :on-view view overlay staged)))))
