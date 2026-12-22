;;;; First-character dispatch for the token matchers in redaction-patterns.lisp.
;;;; The table for the shipped patterns is built once, at load time.
(in-package #:aitools.protocol.domain)

(defconstant +literal-candidate+ 1)

(defconstant +aws-candidate+ 2)

(defconstant +bearer-candidate+ 4)

(defconstant +assignment-candidate+ 8)

(defun %redaction-candidate-table (literals aws-prefixes key-names)
  (let ((table (make-array 128 :element-type (quote (unsigned-byte 8)) :initial-element 0)))
    (declare (type (simple-array (unsigned-byte 8) (128)) table))
    (flet ((mark (character kind)
             (let ((code (char-code character)))
               (when (< code 128)
                 (setf (aref table code) (logior (aref table code) kind))))))
      (dolist (prefix literals)
        (when (plusp (length prefix)) (mark (char prefix 0) +literal-candidate+)))
      (dolist (prefix aws-prefixes)
        (when (plusp (length prefix)) (mark (char prefix 0) +aws-candidate+)))
      (dolist (name key-names)
        (when (plusp (length name))
          (mark (char-upcase (char name 0)) +assignment-candidate+)
          (mark (char-downcase (char name 0)) +assignment-candidate+)))
      (mark (char "b" 0) +bearer-candidate+)
      (mark (char "B" 0) +bearer-candidate+))
    table))
(defparameter *redaction-patterns-snapshot*
  (map (quote vector)
       (lambda (patterns) (mapcar (function copy-seq) patterns))
       (list aitools.data:*redaction-literal-prefixes*
             aitools.data:*redaction-slack-prefixes*
             aitools.data:*redaction-extra-prefixes*
             aitools.data:*redaction-aws-key-prefixes*
             aitools.data:*redaction-secret-key-names*
             aitools.data:*redaction-extra-key-names*)))
(defparameter *redaction-defaults*
  (let ((literals (append (aref *redaction-patterns-snapshot* 0)
                          (aref *redaction-patterns-snapshot* 1)
                          (aref *redaction-patterns-snapshot* 2)))
        (aws-prefixes (aref *redaction-patterns-snapshot* 3))
        (key-names (append (aref *redaction-patterns-snapshot* 4)
                           (aref *redaction-patterns-snapshot* 5))))
    (list literals aws-prefixes key-names
          (%redaction-candidate-table literals aws-prefixes key-names))))
(defun %redaction-default-patterns-p ()
  (and (equal aitools.data:*redaction-literal-prefixes* (aref *redaction-patterns-snapshot* 0))
       (equal aitools.data:*redaction-slack-prefixes* (aref *redaction-patterns-snapshot* 1))
       (equal aitools.data:*redaction-extra-prefixes* (aref *redaction-patterns-snapshot* 2))
       (equal aitools.data:*redaction-aws-key-prefixes* (aref *redaction-patterns-snapshot* 3))
       (equal aitools.data:*redaction-secret-key-names* (aref *redaction-patterns-snapshot* 4))
       (equal aitools.data:*redaction-extra-key-names* (aref *redaction-patterns-snapshot* 5))))
(defun redaction-safe-lowercase-key-p (key) (and (%redaction-default-patterns-p) (loop for character across key for code = (char-code character) always (and (<= 97 code 122) (zerop (aref (fourth *redaction-defaults*) code))))))
(defun %redaction-nonascii-kind (character literals aws-prefixes key-names)
  (logior
   (if (some (lambda (prefix) (and (plusp (length prefix)) (char= character (char prefix 0))))
             literals)
       +literal-candidate+ 0)
   (if (some (lambda (prefix) (and (plusp (length prefix)) (char= character (char prefix 0))))
             aws-prefixes)
       +aws-candidate+ 0)
   (if (some (lambda (name)
               (and (plusp (length name))
                    (let ((first (char name 0)))
                      (or (char= character (char-upcase first))
                          (char= character (char-downcase first))))))
             key-names)
       +assignment-candidate+ 0)))
