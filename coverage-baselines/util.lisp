(:context :util
 :state :measured
 :source :linux-ci
 :expression-covered 2738
 :expression-total 2738
 :branch-covered 242
 :branch-total 242
 :coverage-exclusions
 ((:kind :branch
   :package "AITOOLS.UTIL.APPLICATION"
   :symbol "INPUT-REQUEST"
   :reason "SB-COVER attributes the generated DEFSTRUCT constructor slot type check for (OR NULL STRING) to declarative type metadata; util flow specs exercise NIL and string content values." :expected-uncovered-count 2)))
