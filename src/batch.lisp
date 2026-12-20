;;;; `batch --stdin [--continue-on-error | --atomic]` is a top-level command
;;;; beside `schema`. Each element contains only a child command's arguments,
;;;; without the `aitools` executable name.
;;;; `%batch-handler` uses the invocation's app and `%batch-registry%`, bound
;;;; by `register-batch-command`, so child commands use the same app and
;;;; registry. Dispatch gives each child the same parsing and validation
;;;; as a standalone invocation. It retains
;;;; each child envelope as a structured value and returns it in order,
;;;; preserving JSON member order in `results[]`.
;;;;
;;;; `--atomic` is transaction sugar (docs/src/reference/transactions.org).
;;;; Batch begins a tx, dispatches each element with `--tx <tx>`, and commits
;;;; at the end. A failed element triggers `tx abort`. If abort fails, staged
;;;; changes may remain and batch adds a `tx status` repair while keeping the
;;;; element's error code.
;;;;
;;;; A batch returns status:"ok" when every element exits with code 0 or 3.
;;;; Code 3 means the child returned a partial result, kept as status:"partial"
;;;; in `results[]`.
;;;; An element failure returns its error code, message, and repairs, with
;;;; `results[]` in `error.diagnostics`. Invalid input and tx-begin failures
;;;; report their own errors. A commit failure reports the commit error. If
;;;; abort fails, the original element or commit error is kept with recovery
;;;; details.
(in-package #:aitools/cli)

(defvar %batch-registry% nil)

(defconstant +batch-max-input-chars+ (* 16 1024 1024))

(defun %read-batch-input (stream)
  "STREAM's text, or NIL when it holds more than +BATCH-MAX-INPUT-CHARS+."
  (let ((buffer (make-string 65536)))
    (with-output-to-string (out)
      (loop with total = 0
            for count = (read-sequence buffer stream)
            while (plusp count)
            do (when (> (incf total count) +batch-max-input-chars+)
                 (return-from %read-batch-input nil))
               (write-string buffer out :end count)))))

(defun %parse-batch-argvs (text)
  "(values argvs nil) for a JSON array of non-empty string arrays, or
(values nil code message)."
  (let ((value (handler-case (json-kit:parse text)
                 (json-kit:json-kit-error (condition)
                   (return-from %parse-batch-argvs
                     (values nil "input.syntax-error" (format nil "--stdin is not JSON: ~A" condition)))))))
    (if (and (vectorp value) (not (stringp value))
             (every (lambda (element)
                      (and (vectorp element) (not (stringp element)) (plusp (length element))
                           (every #'stringp element)))
                    value))
        (values (map 'list (lambda (element) (coerce element 'list)) value) nil)
        (values nil "argument.invalid"
                "--stdin must be a JSON array of argv arrays of strings, such as [[\"read\",\"a.lisp\"]]"))))

(defun %element-invocation (app argv)
  "ARGV's invocation when it parses, else NIL (DISPATCH reports the
parse error when the element runs)."
  (handler-case (%parse-argv-preserving-document-format app (cons "aitools" argv))
    (error () nil)))

(defun %element-problem (app argv index atomic)
  "The reason element INDEX (0-based) cannot run inside a batch, or NIL."
  (let ((invocation (%element-invocation app argv)))
    (cond ((and invocation (equal (%full-command-name invocation) "batch")) (format nil "element ~D is a batch; batches do not nest" index)) ((and atomic invocation (option-value invocation :tx)) (format nil "element ~D has --tx; batch --atomic runs every element in its own tx" index)) ((and atomic invocation (notany (lambda (option) (member "tx" (cl-cli:option-names option) :test (function string=))) (cl-cli:command-options (invocation-command invocation)))) (format nil "element ~D (~{~A~^ ~}) does not support --tx under batch --atomic" index (mapcar (function command-name) (invocation-command-path invocation)))) ((and invocation (option-value invocation :stdin))
     (format nil "element ~D reads --stdin, which batch has consumed; pass the input inline (--content, --stdin-data)"
             index)))))

(defun %with-tx (app argv tx)
  "Insert `--tx TX` after the final command component and before its option values or a delimiter."
  (let* ((invocation (%element-invocation app argv))
         (commands (and invocation (invocation-command-path invocation))))
    (if (null commands)
        argv
        (loop with remaining = commands
              for tail on argv
              for position from 0
              for token = (car tail)
              do (cond
                   ((and (plusp (length token)) (char= (char token 0) #\-))
                    ;; Before the leaf, only global value options consume a token.
                    (when (and (not (find #\= token))
                               (find-if (lambda (option) (and (eq (cl-cli:option-kind option) :value) (member (string-left-trim "-" token) (cl-cli:option-names option) :test (function string=)))) (cl-cli:app-global-options app)))
                      (setf tail (cdr tail))
                      (incf position)))
                   ((member token (cons (command-name (first remaining))
                                        (cl-cli:command-aliases (first remaining))) :test #'string=)
                    (pop remaining)
                    (when (null remaining)
                      (return (append (subseq argv 0 (1+ position))
                                      (list "--tx" tx) (cdr tail))))))))))

(progn
  (defun %json-output-length (value limit)
    (let ((cap (1+ limit)) (active (make-hash-table :test #'eq)))
      (labels ((add (a b) (and a b (min cap (+ a b))))
               (string-size (s)
                 (loop with total = 2 for ch across s for code = (char-code ch)
                       do (when (<= #xd800 code #xdfff) (return-from string-size nil))
                          (setf total (min cap (+ total
                            (cond ((or (char= ch #\") (char= ch #\\)) 2)
                                  ((< code 32) (if (member code '(8 9 10 12 13)) 2 6))
                                  (t 1)))))
                       finally (return total)))
               (number-size (n)
                 (typecase n
                   (integer (if (> (integer-length (abs n)) (* 4 cap)) cap
                                (length (write-to-string n :base 10 :radix nil))))
                   (ratio (let ((den (denominator n)) (twos 0) (fives 0))
                            (loop while (zerop (mod den 2)) do (setf den (/ den 2)) (incf twos))
                            (loop while (zerop (mod den 5)) do (setf den (/ den 5)) (incf fives))
                            (when (= den 1)
                              (let ((scale (max twos fives)))
                                (if (> scale cap) cap
                                    (let* ((scaled (* (abs (numerator n))
                                                      (expt 2 (- scale twos))
                                                      (expt 5 (- scale fives))))
                                           (digits (if (> (integer-length scaled) (* 4 cap)) cap
                                                       (length (write-to-string scaled :base 10 :radix nil)))))
                                      (min cap (+ (if (minusp n) 1 0)
                                                  (if (> digits scale) (1+ digits) (+ 2 scale))))))))))
                   (float (unless (or (sb-ext:float-nan-p n) (sb-ext:float-infinity-p n))
                            (let ((*print-readably* t) (*print-pretty* nil)
                                  (*read-default-float-format* (if (typep n 'double-float)
                                                                   'double-float 'single-float)))
                              (length (write-to-string n)))))
                   (t nil)))
               (aggregate (object level thunk)
                 (unless (or (> level 512) (gethash object active))
                   (setf (gethash object active) t)
                   (unwind-protect (funcall thunk) (remhash object active))))
               (array-size (array level)
                 (aggregate array level
                   (lambda ()
                     (let ((count (if (listp array)
                                      (handler-case (list-length array) (type-error () nil))
                                      (length array))))
                       (when (and count (<= count 1000000))
                         (let ((sum (min cap (+ 2 (max 0 (1- count))))))
                           (map nil (lambda (entry) (setf sum (add sum (size entry (1+ level))))) array)
                           sum))))))
               (object-size (object level)
                 (aggregate object level
                   (lambda ()
                     (let* ((members (json-kit:json-object-members object))
                            (count (handler-case (list-length members) (type-error () nil))))
                       (when (and count (<= count 1000000))
                         (let ((sum (min cap (+ 2 (max 0 (1- count))))))
                           (dolist (pair members sum)
                             (unless (and (consp pair) (stringp (car pair)))
                               (return-from object-size nil))
                             (setf sum (add sum (add 1 (add (string-size (car pair))
                                                               (size (cdr pair) (1+ level)))))))))))))
               (table-size (table level)
                 (aggregate table level
                   (lambda ()
                     (when (<= (hash-table-count table) 1000000)
                       (let ((sum (min cap (+ 2 (max 0 (1- (hash-table-count table))))))
                             (keys (make-hash-table :test #'equal)))
                         (maphash (lambda (key value)
                                    (if (or (not (stringp key)) (gethash key keys))
                                        (setf sum nil)
                                        (progn (setf (gethash key keys) t)
                                               (setf sum (add sum (add 1 (add (string-size key)
                                                                                 (size value (1+ level)))))))))
                                  table)
                         sum)))))
               (size (item level)
                 (cond ((json-kit:json-null-p item) 4)
                       ((json-kit:json-false-p item) 5)
                       ((stringp item) (string-size item))
                       ((null item) 2)
                       ((eq item t) 4)
                       ((numberp item) (number-size item))
                       ((json-kit:json-object-p item) (object-size item level))
                       ((hash-table-p item) (table-size item level))
                       ((or (consp item) (vectorp item)) (array-size item level))
                       (t nil))))
        (size value 0))))
  (defun %check-child-envelope-size (value)
    (let* ((limit aitools.protocol.infrastructure:+envelope-max-length+)
           (size (%json-output-length value limit)))
      (when (or (null size) (> size limit))
        (let ((sink (make-two-way-stream (make-string-input-stream "") (make-broadcast-stream))))
          (json-kit:write-json value sink :max-output-length nil)
          (if size
              (error 'aitools.protocol.infrastructure:envelope-too-large :limit limit)
              (handler-case (json-kit:write-json value sink :max-output-length limit)
                (json-kit:json-serialization-error ()
                  (error 'aitools.protocol.infrastructure:envelope-too-large :limit limit))))))))
  (defun %dispatch-captured (app registry argv)
    "(values exit-code envelope) of dispatching ARGV (no argv0) on APP."
    (let* ((captured nil)
           (*structured-envelope-capture*
             (lambda (value)
               (let ((redacted (aitools.protocol.application:redact-envelope-value value)))
                 (%check-child-envelope-size redacted)
                 (setf captured redacted))))
           (code (dispatch app registry (cons "aitools" argv)
                           :stdout (make-broadcast-stream) :stderr (make-broadcast-stream))))
      (unless (member code '(0 3)) (setf *batch-recovery-dirty* t))
      (unless captured (error "A child dispatch did not produce an envelope"))
      (values code captured))))

(defun %member (object &rest keys)
  (let ((value object))
    (dolist (key keys value)
      (setf value (and (json-kit:json-object-p value)
                       (cdr (assoc key (json-kit:json-object-members value) :test #'string=)))))))

(defun %skipped (argv)
  (aitools.protocol.domain:json-object-from-alist (list (cons "status" "skipped") (cons "argv" argv))))

(defun %repair-plists (envelope)
  (map 'list (lambda (repair)
               (list :action (%member repair "action") :detail (%member repair "detail")
                     :command (%member repair "command")))
       (or (%member envelope "error" "repairs") #())))

(aitools.kernel.domain:define-flow
    (%fail-with-envelope envelope message results &key repairs on-error)
  "Continue with the error code and metadata from ENVELOPE, using RESULTS as diagnostics."
  (declare (type function on-error))
  (aitools.kernel.domain:flow-continue
   :on-error (%member envelope "error" "code")
   message
   :conflicts (let ((conflicts (%member envelope "error" "conflicts")))
                (and conflicts (coerce conflicts 'list)))
   :diagnostics results
   :repairs (or repairs (%repair-plists envelope))))

(defun %batch-command-line (globals &rest words)
  (format nil "aitools~{ ~A~}" (append globals (list "batch") words)))

(defun %run-elements (app registry argvs globals tx continue-on-error)
  "Dispatch every element (with `--tx TX` when TX). Returns (values results
failure), FAILURE being (index argv envelope) of the first failing element
or NIL; after it every element is skipped unless CONTINUE-ON-ERROR."
  (let ((failure nil) (results '()))
    (loop for argv in argvs
          for index from 0
          do (if (and failure (not continue-on-error))
                 (push (%skipped argv) results)
                 (multiple-value-bind (code envelope)
                     (%dispatch-captured app registry (append globals (if tx (%with-tx app argv tx) argv)))
                   (push envelope results)
                   (unless (or failure (member code '(0 3)))
                     (setf failure (list index argv envelope))))))
    (values (nreverse results) failure)))

(defun %element-failure-message (failure count)
  (destructuring-bind (index argv envelope) failure
    (format nil "element ~D of ~D (~{~A~^ ~}) failed: ~A" index count argv (%member envelope "error" "message"))))
