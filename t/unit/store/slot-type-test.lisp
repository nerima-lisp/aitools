(in-package #:aitools.store.test)

(describe "store change-request slot types"
  (it-each (((:write 1)) ((:chown "a")) ((:write "a" :from 1)) ((:write "a" :content "text"))
            ((:write "a" :mode #o10000)) ((:write "a" :target 1)) ((:write "a" :max-bytes -1))
            ((:write "a" :mtime -1)) ((:write "a" :provisional-mtime 1)))
      "rejects invalid change-request fields ~S"
      (arguments)
    (signals type-error
      (apply #'aitools.store.domain::%make-change-request arguments)))
  (it "keeps a provisional modification time"
    (expect (aitools.store.domain:change-request-provisional-mtime
             (mtime-request "a" 1 :provisional-mtime t))
            :to-be t)))

(describe "store entry-state slot types"
  (it-each (((:socket nil nil nil)) ((:file 1 nil nil)) ((:file "h" -1 nil)) ((:symlink nil nil 1))
            ((:file "h" #o644 nil "1")) ((:file "h" #o644 nil 1 1)))
      "rejects invalid entry-state fields ~S"
      (arguments)
    (signals type-error
      (apply #'aitools.store.domain::%make-entry-state arguments)))
  (it "keeps a provisional modification time"
    (expect (aitools.store.domain::entry-state-provisional (file-state "h" #o644 1 t)) :to-be t)))
