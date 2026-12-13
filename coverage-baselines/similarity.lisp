(:context :similarity
 :state :measured
 :source :linux-ci
 :expression-covered 2416
 :expression-total 2416
 :branch-covered 164
 :branch-total 164
 :coverage-exclusions
 ((:kind :expression :package "AITOOLS.SIMILARITY.APPLICATION" :symbol "SIMILAR-PAIRS/K"
   :reason "SB-COVER reports 7 DEFINE-FLOW lambda-list defaults as uncovered; the similarity flow defaults spec omits the options and checks the result. One candidate cap expression is fixed at 10000000 and cannot be lowered in a test."
   :expected-uncovered-count 8)
  (:kind :expression :package "AITOOLS.SIMILARITY.APPLICATION" :symbol "SIMILAR-PHRASES/K"
   :reason "SB-COVER reports 2 DEFINE-FLOW lambda-list defaults as uncovered; the similarity flow defaults spec omits the options and checks the result."
   :expected-uncovered-count 2)
  (:kind :expression :package "AITOOLS.SIMILARITY.APPLICATION" :symbol "SIMILAR-POOL-EVAL/K"
   :reason "SB-COVER reports 3 DEFINE-FLOW lambda-list defaults as uncovered; the similarity flow defaults spec omits the options and checks the result. The remaining 22 candidate cap expressions use a fixed limit of 10000000 that cannot be lowered in a test."
   :expected-uncovered-count 25)
  (:kind :expression :package "AITOOLS.SIMILARITY.APPLICATION" :symbol "%RANKINGS"
   :reason "The 4 candidate cap expressions use a fixed limit of 10000000 that cannot be lowered in a test."
   :expected-uncovered-count 4)))
