(:context :composition
 :state :measured
 :source :linux-ci
 :expression-covered 3627
 :expression-total 3627
 :branch-covered 362
 :branch-total 362
 :coverage-exclusions
 ((:kind :expression
   :package "AITOOLS/CLI"
   :symbol "%WRITE-ERROR"
   :reason "SB-COVER attributes the :TRACE-P default to the DEFUN lambda list; the error-envelope spec calls %WRITE-ERROR without :TRACE-P, but that omitted-key default is not marked at the lambda-list source site." :expected-uncovered-count 1)))
