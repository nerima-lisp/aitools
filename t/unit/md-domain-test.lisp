(in-package #:aitools.md.test)

(describe "Markdown domain heading selectors"
  (cl-weave:it-property
   "selects duplicate headings by their one-based ordinal"
   ((count (cl-weave:gen-integer :min 0 :max 20))
    (title (cl-weave:gen-string :min-length 0 :max-length 20
                                :alphabet "Same漢é")))
   (let* ((headings
            (loop for ordinal from 1 to count
                  collect (aitools.md.domain:make-md-heading
                           ordinal title 1 ordinal ordinal (1+ ordinal))))
          (document (aitools.md.domain:make-md-document "" #() headings)))
     (loop for heading in headings
           for ordinal from 1
           do (expect (aitools.md.domain:md-document-heading document ordinal)
                      :to-be heading))
     (expect (aitools.md.domain:md-document-heading document 0) :to-be nil)
     (expect (aitools.md.domain:md-document-heading document (1+ count)) :to-be nil))))
