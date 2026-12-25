(:context :util
 :state :measured
 :source :linux-ci
 :expression-covered 2766
 :expression-total 2766
 :branch-covered 248
 :branch-total 248
 :coverage-exclusions
 ((:kind :branch
   :package "AITOOLS.UTIL.APPLICATION"
   :symbol "INPUT-REQUEST"
   :reason "SB-COVER attributes the generated DEFSTRUCT constructor slot type check for (OR NULL STRING) to declarative type metadata; util flow specs exercise NIL and string content values." :expected-uncovered-count 2)))
