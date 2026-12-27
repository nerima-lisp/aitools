(require :asdf)
(asdf:initialize-source-registry
 `(:source-registry (:tree ,(uiop:pathname-directory-pathname (uiop:getcwd))) :inherit-configuration))
(let ((cache (uiop:getenv "AITOOLS_HOST_CACHE_DIR")))
  (unless (and cache (uiop:getenv "XDG_CACHE_HOME"))
    (error "Allocation cache directories are required"))
  (asdf:initialize-output-translations
   `(:output-translations (t (,(uiop:ensure-directory-pathname cache) :**/ :*.*.*))
     :ignore-inherited-configuration)))
(asdf:load-system "aitools/cli")
(asdf:load-system "aitools/test/workspace")
(unless (equal (truename (uiop:pathname-directory-pathname (uiop:getcwd)))
               (truename (asdf:system-source-directory "aitools")))
  (error "Allocation test did not load the current workspace"))

(defun measure-allocation (function)
  (funcall function)
  (loop repeat 5 minimize
    (let ((before (sb-ext:get-bytes-consed)))
      (funcall function)
      (- (sb-ext:get-bytes-consed) before))))

(defun report-measurement (kind size value limit)
  (format t "GATE_MEASUREMENT kind=~A size=~D value=~D limit=~D~%" kind size value limit)
  (assert (<= value limit)))

(defvar *mean-allocations* '())

(defun record-mean-allocation (kind size function)
  "Average over 64 runs: SBCL counts consing by whole allocation regions, so one
small run can read as zero."
  (push (list kind size
              (/ (measure-allocation (lambda () (loop repeat 64 do (funcall function)))) 64))
        *mean-allocations*))

(defun assert-linear-growth (kind sizes)
  "Fail when KIND's allocation grows over 1.5 times as fast as the input between
two adjacent SIZES. Quadratic growth multiplies it by the square of the size ratio."
  (flet ((value (size)
           (third (find-if (lambda (entry) (and (equal (first entry) kind) (= (second entry) size)))
                           *mean-allocations*))))
    (loop for (small large) on sizes
          while large
          for growth = (/ (value large) (value small))
          for limit = (* 3/2 (/ large small))
          do (format t "GROWTH_MEASUREMENT kind=~A from=~D to=~D bytes=~D value=~,3F limit=~,3F~%"
                     kind small large (round (value large)) growth limit)
             (assert (<= growth limit)))))

(defun measure-lcs (size)
  (let* ((old (loop for i below size collect (format nil "line-~D" i)))
         (new (copy-list old)))
    (setf (nth (floor size 2) new) "changed")
    (let ((run (lambda ()
                 (let ((hunks (aitools.kernel.domain:generate-diff-hunks old new)))
                   (assert (= (length hunks) 1))
                   (assert (<= (length (aitools.kernel.domain:diff-hunk-lines (first hunks))) 10))))))
      (progn (when (= size 2000) (let ((bytes (measure-allocation (lambda () (dotimes (i 16) (declare (ignore i)) (funcall run)))))) (format t "NFR_LCS_16_BYTES=~D LIMIT=~D~%" bytes (* 16 512 1024)) (assert (<= bytes (* 16 512 1024))))) (report-measurement "lcs" size (measure-allocation run) (if (= size 2000) (* 512 1024) (+ 2000000 (* 128 size)))))
      (record-mean-allocation "lcs" size run))))

(defun measure-envelope (size)
  (let* ((value (aitools.protocol.domain:json-object "data" (make-string size :initial-element #\a)))
         (writer (symbol-function 'json-kit:write-json))
         (writes 0))
    (flet ((run ()
             (setf writes 0)
             (let ((stream (make-string-output-stream)))
               (unwind-protect
                    (progn
                      (setf (symbol-function 'json-kit:write-json)
                            (lambda (&rest arguments) (incf writes) (apply writer arguments)))
                      (aitools.protocol.infrastructure:write-envelope value stream)
                      (assert (= writes 1))
                      (assert (plusp (length (get-output-stream-string stream)))))
                 (setf (symbol-function 'json-kit:write-json) writer)))))
      (let ((bytes (measure-allocation #'run))) (if (= size 200000) (progn (format t "NFR_ENVELOPE_BYTES=~D LIMIT=~D~%" bytes (* 5 1024 1024)) (assert (<= bytes (* 5 1024 1024)))) (report-measurement "envelope" size bytes (+ 3000000 (* 160 size)))))
      (record-mean-allocation "envelope" size #'run))))

(defun measure-find (size)
  (let* ((files (loop for i below size collect (cons (format nil "deep/f~D" i) "")))
         (counts (make-hash-table :test #'equal))
         (host (aitools.workspace.test::counting-host (aitools.workspace.test::repo-host files) counts))
         (root (aitools.workspace.test::resolved-root host)))
    (aitools.workspace.application:call-with-workspace-scan/k
     host root :max-depth 1 :no-ignore t :emit (lambda (entry result) (declare (ignore entry result)))
     :on-complete (lambda (&rest args) (declare (ignore args)))
     :on-error (lambda (&rest args) (error "find failed: ~S" args)))
    (assert (zerop (gethash "/r/deep" counts 0)))
    (report-measurement "find" size (gethash "/r/deep" counts 0) 0)))

(defun measure-info (size)
  (let* ((octets (make-array size :element-type '(unsigned-byte 8) :initial-element 97))
         (target (aitools.inspect.application::%make-file-target :argument "a.txt" :absolute "/r/a.txt" :kind :file))
         (run (lambda ()
                (let ((fields (aitools.inspect.application::%content-fields octets target nil)))
                  (assert (= (cdr (assoc "size" fields :test #'string=)) size))))))
    (report-measurement "info" size (measure-allocation run) (+ 262144 (* 32 size)))
    (let ((arena (sb-vm:new-arena (* 256 1024 1024))))
      (funcall run)
      (sb-vm:with-arena (arena)
        (loop repeat 64 do (funcall run)))
      (push (list "info" size (/ (sb-vm:arena-bytes-used arena) 64))
            *mean-allocations*))))

(let ((sizes '(500 2000 8000)))
  (measure-envelope 200000)
  (dolist (size sizes)
    (measure-lcs size)
    (measure-envelope size)
    (measure-find size)
    (measure-info size))
  (assert-linear-growth "lcs" sizes)
  (assert-linear-growth "envelope" (append sizes '(200000)))
  (assert-linear-growth "info" sizes))
