(:context :similarity
 :state :measured
 :source :linux-ci
 :expression-covered 2580
 :expression-total 2580
 :branch-covered 190
 :branch-total 190
 :coverage-exclusions
 ((:kind :expression :package "AITOOLS.SIMILARITY.APPLICATION" :symbol "SIMILAR-PAIRS/K"
   :reason "SB-COVER reports 7 DEFINE-FLOW lambda-list defaults as uncovered. The similarity flow defaults spec omits the options and checks the result."
   :expected-uncovered-count 7)
  (:kind :expression :package "AITOOLS.SIMILARITY.APPLICATION" :symbol "SIMILAR-PHRASES/K"
   :reason "SB-COVER reports 3 DEFINE-FLOW lambda-list defaults as uncovered; the similarity flow defaults spec omits the options and checks the result."
   :expected-uncovered-count 3)
  (:kind :expression :package "AITOOLS.SIMILARITY.APPLICATION" :symbol "SIMILAR-POOL-EVAL/K"
   :reason "SB-COVER reports 3 DEFINE-FLOW lambda-list defaults as uncovered. The similarity flow defaults spec omits the options and checks the result."
   :expected-uncovered-count 3)))
