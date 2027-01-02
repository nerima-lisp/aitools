(:context :process :state :measured :source :linux-ci
 :expression-covered 5610 :expression-total 5610
 :branch-covered 528 :branch-total 528
 :coverage-exclusions
 ((:kind :expression :package "AITOOLS.PROCESS.APPLICATION" :symbol "%CALL-WITH-DURATION-MS"
   :reason "SB-COVER does not mark the omitted allow-zero default in the lambda list; duration tests omit the option and verify zero is accepted." :expected-uncovered-count 1)
  (:kind :branch :package "AITOOLS.PROCESS.APPLICATION" :symbol "JOB-ENTRY"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; job record tests exercise valid and invalid values for every declared slot type." :expected-uncovered-count 24)
  (:kind :branch :package "AITOOLS.PROCESS.APPLICATION" :symbol "JOB-LEDGER"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; job record tests exercise valid and invalid values for the capacity, last, entries and omitted slots." :expected-uncovered-count 4)
  (:kind :branch :package "AITOOLS.PROCESS.APPLICATION" :symbol "RUN-REQUEST"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; request tests exercise valid and invalid values for the declared slot types." :expected-uncovered-count 16)
  (:kind :expression :package "AITOOLS.PROCESS.APPLICATION" :symbol "SIGNAL-COMMAND/K"
   :reason "SB-COVER does not mark the omitted signal default in the DEFINE-FLOW lambda list; flow tests omit signal and verify TERM is sent." :expected-uncovered-count 1)
  (:kind :branch :package "AITOOLS.PROCESS.APPLICATION" :symbol "WAIT-REQUEST"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; wait request tests exercise valid and invalid values for the declared slot types." :expected-uncovered-count 6)
  (:kind :expression :package "AITOOLS.PROCESS.APPLICATION" :symbol "WAIT-REQUEST"
   :reason "SB-COVER does not mark the omitted timeout default in the DEFSTRUCT constructor; tests construct a request without options and assert the default." :expected-uncovered-count 1)
  (:kind :branch :package "AITOOLS.PROCESS.DOMAIN" :symbol "LOG-SLICE"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; log-slice tests exercise valid and invalid offset and redaction values." :expected-uncovered-count 4)
  (:kind :branch :package "AITOOLS.PROCESS.DOMAIN" :symbol "OUTPUT-REPORT"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; report tests exercise valid and invalid line-count and redaction values." :expected-uncovered-count 4)
  (:kind :branch :package "AITOOLS.PROCESS.DOMAIN" :symbol "PROCESS-OUTCOME"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; outcome tests exercise valid and invalid exit-code, signal, and duration values." :expected-uncovered-count 6)
  (:kind :expression :package "AITOOLS.PROCESS.DOMAIN" :symbol "%LINE-SPANS"
   :reason "SB-COVER does not mark the constant 0 that is the default of the START keyword, even when a call omits START; log slice tests reach such a call through the lines before the reported context." :expected-uncovered-count 1)
  (:kind :expression :package "AITOOLS.PROCESS.DOMAIN" :symbol "SLICE-LOG"
   :reason "SB-COVER does not mark the constant 0 that is the default of the CONTEXT keyword, even when a call omits CONTEXT; log slice tests omit it in tail and paging mode." :expected-uncovered-count 1)
  (:kind :expression :package "AITOOLS.PROCESS.DOMAIN" :symbol "DECODE-OUTPUT-OCTETS"
   :reason "SB-COVER does not mark the omitted end default in the keyword lambda list; decoder tests omit the range and verify the whole octet vector is decoded." :expected-uncovered-count 1)
  (:kind :branch :package "AITOOLS.PROCESS.DOMAIN" :symbol "WAIT-CONDITION"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; wait-condition tests exercise valid and invalid values for every declared slot type." :expected-uncovered-count 8)))
