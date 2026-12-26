;;;;
;;;; `replace` on a file without line breaks copies the text only where its
;;;; content changes, and rendering allocates nothing per line. Loaded by
;;;; search-allocation-timing.lisp after core-hotpath-allocation-test.lisp,
;;;; which defines MEASURE-ALLOCATION and loads the systems. A character takes
;;;; four bytes in a string and an ASCII one a single byte in UTF-8, so every
;;;; limit is a multiple of the length.
(in-package #:cl-user)

(let* ((size 1048576)
       (text (concatenate 'string "b" (make-string (- size 2) :initial-element #\x) "e"))
       (document (aitools.edit.domain:make-text-document text))
       (empty-lines (aitools.edit.domain:make-text-document
                     (make-string size :initial-element #\Newline)))
       (first-replacer (aitools.edit.domain:make-replacer
                        (aitools.edit.domain:compile-search-pattern/k
                         "b" :on-regex #'identity :on-invalid #'error)
                        (aitools.edit.domain:literal-replacement "c")))
       (last-replacer (aitools.edit.domain:make-replacer
                       (aitools.edit.domain:compile-search-pattern/k
                        "e" :on-regex #'identity :on-invalid #'error)
                       (aitools.edit.domain:literal-replacement "c")))
       (failures '()))
  (assert (= (length (aitools.edit.domain:render-document document)) size))
  (loop for (replacer position) in (list (list first-replacer 0) (list last-replacer (1- size)))
        do (multiple-value-bind (replaced count)
               (aitools.edit.domain:replace-document document replacer nil nil)
             (assert (= count 1))
             (assert (= (mismatch text (aitools.edit.domain:document-line replaced 0)) position))))
  (loop for (kind factor function)
          in (list (list "make-text-document" 1
                         (lambda () (aitools.edit.domain:make-text-document text)))
                   (list "replace-first-character" 6
                         (lambda ()
                           (aitools.edit.domain:replace-document document first-replacer nil nil)))
                   (list "replace-last-character" 6
                         (lambda ()
                           (aitools.edit.domain:replace-document document last-replacer nil nil)))
                   (list "render-document" 3
                         (lambda () (aitools.edit.domain:render-document document)))
                   (list "render-empty-lines" 3
                         (lambda () (aitools.edit.domain:render-document empty-lines))))
        for bytes = (measure-allocation function)
        for limit = (* factor size)
        do (format t "EDIT_ALLOCATION kind=~A characters=~D bytes=~D limit=~D~%"
                   kind size bytes limit)
           (when (> bytes limit)
             (push kind failures)))
  (finish-output)
  (when failures
    (error "Edit allocation exceeds its limit: ~{~A~^, ~}" (nreverse failures))))
