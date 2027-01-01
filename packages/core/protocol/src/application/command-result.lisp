;;;;
;;;; The command handler contract (docs/src/reference/architecture.org,
;;;; "Command handler contract"): a flow calls exactly one of three continuations
;;;; (on-ok / on-partial / on-error) instead of returning a value or writing
;;;; output itself. CALL-WITH-COMMAND-RESULT/K is the seam between that CPS
;;;; style and the ordinary Lisp value a presentation function needs to hand
;;;; up to dispatch: it builds the three continuations, calls FLOW-FUNCTION
;;;; with them, and returns whichever one fired as a COMMAND-RESULT value.
;;;; Presentation code never picks a stream or an exit code; it calls this,
;;;; gets a COMMAND-RESULT back, and hands that to dispatch (src/dispatch.lisp)
;;;; unchanged.
(in-package #:aitools.protocol.application)

(defstruct (command-result
            (:constructor %make-command-result (kind fields &optional output-budget))
            (:copier nil)
            (:predicate nil))
  "KIND is :OK, :PARTIAL, or :ERROR. FIELDS is the plist of arguments the
flow passed to whichever continuation fired: for :OK/:PARTIAL, the result
plist/alist the flow built; for :ERROR, (:CODE :MESSAGE :CANDIDATES
:DIAGNOSTICS :CONFLICTS :REPAIRS)."
  (kind nil :type (member :ok :partial :error) :read-only t)
  (fields nil :type list :read-only t)
  (output-budget nil :type (or null function) :read-only t))

(defun command-result-with-output-budget (result budget)
  "Attach the remaining preparation budget, except to its timeout response."
  (let ((kind (command-result-kind result)) (fields (command-result-fields result)))
    (if (and budget
             (not (and (eq kind :error) (equal (getf fields :code) "environment.timeout"))))
        (%make-command-result kind fields budget)
        result)))

(defun normalize-command-continuations (&rest continuations)
  "Return the canonical keyword continuation plist.

A single list argument is accepted so callers can pass through an existing
keyword plist. Positional continuation arguments are rejected at this public
boundary; command flows use one contract."
  (when (and (= (length continuations) 1)
             (listp (first continuations)))
    (setf continuations (first continuations)))
  (cond
    ((and (= (length continuations) 6)
          (loop for (key value) on continuations by #'cddr
                always (and (member key '(:on-ok :on-partial :on-error))
                            (functionp value)))
          (= (length (remove-duplicates
                      (loop for (key value) on continuations by #'cddr
                            collect key)
                      :test #'eq))
             3))
     (list :on-ok (getf continuations :on-ok)
           :on-partial (getf continuations :on-partial)
           :on-error (getf continuations :on-error)))
    (t
     (error "Expected three command continuations or their keyword plist, got ~S"
            continuations))))

(defun call-with-command-result/k (flow-function)
  "Call FLOW-FUNCTION with :ON-OK, :ON-PARTIAL, and :ON-ERROR keyword
continuations, and return whichever one FLOW-FUNCTION calls, as a
COMMAND-RESULT. FLOW-FUNCTION must call exactly one continuation exactly
once; calling more than one, or returning without calling any, is a bug in
the flow, not a case this function recovers from."
  (block done
    (apply flow-function
           (normalize-command-continuations
            :on-ok (lambda (fields) (return-from done (%make-command-result :ok fields)))
            :on-partial (lambda (fields) (return-from done (%make-command-result :partial fields)))
            :on-error (lambda (code message &key candidates diagnostics conflicts repairs)
                        (return-from done
                          (%make-command-result
                           :error (list :code code :message message :candidates candidates
                                       :diagnostics diagnostics :conflicts conflicts
                                       :repairs repairs))))))))

(defun run-command-flow (flow &rest arguments)
  "Call FLOW with ARGUMENTS followed by the three command-result
continuations, returning the resulting COMMAND-RESULT."
  (aitools.protocol.application:call-with-command-result/k
   (lambda (&rest continuations)
     (apply flow (append arguments continuations)))))
