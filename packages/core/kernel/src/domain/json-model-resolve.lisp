;;;; CPS JSON Pointer resolution over a value model.
(in-package #:aitools.kernel.domain)

(define-flow
 (json-model-resolve/k model document tokens &key on-found on-missing)
 (declare (type function on-found on-missing))
 (let ((value document)
       (missing nil))
   (loop for token in tokens
         for depth from 0
         do (multiple-value-bind (child present)
                (json-model-child model value token)
              (unless present
                (setf missing (list (subseq tokens 0 depth) value token))
                (return))
              (setf value child)))
   (if missing
       (flow-continue :on-missing
                      (first missing)
                      (second missing)
                      (third missing))
       (flow-continue :on-found value))))

(defun json-model-pointer-get (model value tokens)
  (let ((result nil))
    (json-model-resolve/k
     model value tokens
     :on-found (lambda (found) (setf result found))
     :on-missing (lambda (path current token)
                   (declare (ignore path current token))
                   (%json-model-missing tokens)))
    result))

(defun json-model-first-missing-pointer (model value tokens)
  "The shortest prefix of TOKENS that names no value in VALUE, or TOKENS when
they name one. The parent of a missing prefix always exists."
  (let ((result tokens))
    (json-model-resolve/k
     model value tokens
     :on-found (lambda (found) (declare (ignore found)))
     :on-missing (lambda (path current token)
                   (declare (ignore current))
                   (setf result (append path (list token)))))
    result))
