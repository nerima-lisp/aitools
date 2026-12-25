(:context :net
 :state :measured
 :source :linux-ci
 :expression-covered 2237
 :expression-total 2237
 :branch-covered 274
 :branch-total 274
 :coverage-exclusions
 ((:kind :expression :package "AITOOLS.NET.APPLICATION" :symbol "GET/K"
   :reason "SB-COVER does not attribute lambda-list initialization forms; the default GET timeout is exercised by returns a 5xx status and decodes UTF-8 lines after a GET, and default max-lines by uses the default 80-line window and parses open-ended ranges." :expected-uncovered-count 2)
  (:kind :expression :package "AITOOLS.NET.APPLICATION" :symbol "HEAD/K"
   :reason "SB-COVER does not attribute lambda-list initialization forms; the default HEAD timeout is exercised by uses the default timeout for HEAD requests." :expected-uncovered-count 1)
  (:kind :expression :package "AITOOLS.NET.APPLICATION" :symbol "RESOLVE/K"
   :reason "SB-COVER does not attribute lambda-list initialization forms; the default resolver timeout is exercised by returns empty records for NODATA and uses the default timeout." :expected-uncovered-count 1)))
