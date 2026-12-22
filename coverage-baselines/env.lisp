(:context :env
 :state :measured
 :source :linux-ci
 :expression-covered 5281
 :expression-total 5281
 :branch-covered 526
 :branch-total 526
 :coverage-exclusions
 ((:kind :expression :package "AITOOLS.ENV.DOMAIN" :symbol "ASCII-DIGITS-P"
   :reason "SB-COVER does not attribute lambda-list initforms to calls omitting :START and :END; civil-time specs exercise the default range." :expected-uncovered-count 1)
  (:kind :expression :package "AITOOLS.ENV.APPLICATION" :symbol "SYS-NETWORK/K"
   :reason "SB-COVER does not attribute lambda-list initforms to calls omitting :LIMIT; network specs assert the default limit." :expected-uncovered-count 1)
  (:kind :expression :package "AITOOLS.ENV.APPLICATION" :symbol "SYS-PROCS/K"
   :reason "SB-COVER does not attribute lambda-list initforms to calls omitting :LIMIT; process specs exercise the default limit." :expected-uncovered-count 1)
  (:kind :expression :package "AITOOLS.ENV.APPLICATION" :symbol "SYS-METRICS/K"
   :reason "SB-COVER does not attribute lambda-list initforms to calls omitting :LIMIT; metrics specs exercise the default limit." :expected-uncovered-count 2)
  (:kind :expression :package "AITOOLS.ENV.APPLICATION" :symbol "SYS-SNAPSHOT/K"
   :reason "SB-COVER does not attribute lambda-list initforms to calls omitting the three limit keywords; snapshot specs assert all defaults.")
  (:kind :expression :package "AITOOLS.ENV.APPLICATION" :symbol "SYS-TOOLS/K"
   :reason "SB-COVER does not attribute the :TIMEOUT lambda-list initform to calls omitting it; tool specs assert the default timeout." :expected-uncovered-count 1)
  (:kind :expression :package "AITOOLS.ENV.APPLICATION" :symbol "TIME-CONVERT/K"
   :reason "SB-COVER does not attribute the :TO lambda-list initform to calls omitting it; time specs assert the default format." :expected-uncovered-count 1)
  (:kind :branch :package "AITOOLS.ENV.DOMAIN" :symbol "TIME-INPUT"
   :reason "The DEFSTRUCT-generated MEMBER slot checks are declarative metadata without source-mapped SB-COVER counters; command text cannot set the parser-internal kind, and parser specs cover the valid and rejected constructor kinds." :expected-uncovered-count 2)))
