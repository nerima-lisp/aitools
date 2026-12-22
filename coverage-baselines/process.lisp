(:context :process :state :measured :source :linux-ci
 :expression-covered 5018 :expression-total 5018
 :branch-covered 438 :branch-total 438
 :coverage-exclusions
 ((:kind :expression :package "AITOOLS.PROCESS.APPLICATION" :symbol "BG-LOGS/K"
   :reason "SB-COVER does not mark omitted keyword defaults in the DEFINE-FLOW lambda list; flow tests invoke the command without those options and assert the resulting defaults." :expected-uncovered-count 2)
  (:kind :expression :package "AITOOLS.PROCESS.APPLICATION" :symbol "BG-STOP/K"
   :reason "SB-COVER does not mark the omitted grace default in the DEFINE-FLOW lambda list; flow tests omit grace and assert the five-second behavior." :expected-uncovered-count 1)
  (:kind :expression :package "AITOOLS.PROCESS.APPLICATION" :symbol "%CALL-WITH-DURATION-MS"
   :reason "SB-COVER does not mark the omitted allow-zero default in the lambda list; duration tests omit the option and verify zero is accepted." :expected-uncovered-count 1)
  (:kind :expression :package "AITOOLS.PROCESS.APPLICATION" :symbol "RUN-REQUEST"
   :reason "SB-COVER does not mark omitted DEFSTRUCT constructor defaults; tests construct a request without options and assert every default value." :expected-uncovered-count 5)
  (:kind :branch :package "AITOOLS.PROCESS.APPLICATION" :symbol "RUN-REQUEST"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; request tests exercise valid and invalid values for the declared slot types." :expected-uncovered-count 16)
  (:kind :expression :package "AITOOLS.PROCESS.APPLICATION" :symbol "SIGNAL-COMMAND/K"
   :reason "SB-COVER does not mark the omitted signal default in the DEFINE-FLOW lambda list; flow tests omit signal and verify TERM is sent." :expected-uncovered-count 1)
  (:kind :branch :package "AITOOLS.PROCESS.APPLICATION" :symbol "WAIT-REQUEST"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; wait request tests exercise valid and invalid values for the declared slot types." :expected-uncovered-count 8)
  (:kind :expression :package "AITOOLS.PROCESS.APPLICATION" :symbol "WAIT-REQUEST"
   :reason "SB-COVER does not mark the omitted timeout default in the DEFSTRUCT constructor; tests construct a request without options and assert the default." :expected-uncovered-count 1)
  (:kind :branch :package "AITOOLS.PROCESS.DOMAIN" :symbol "BG-RECORD"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; record tests exercise valid and invalid name and pid values." :expected-uncovered-count 6)
  (:kind :branch :package "AITOOLS.PROCESS.DOMAIN" :symbol "LOG-SLICE"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; log-slice tests exercise valid and invalid offset and redaction values." :expected-uncovered-count 4)
  (:kind :branch :package "AITOOLS.PROCESS.DOMAIN" :symbol "OUTPUT-REPORT"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; report tests exercise valid and invalid line-count and redaction values." :expected-uncovered-count 4)
  (:kind :branch :package "AITOOLS.PROCESS.DOMAIN" :symbol "PROCESS-OUTCOME"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; outcome tests exercise valid and invalid exit-code, signal, and duration values." :expected-uncovered-count 6)
  (:kind :expression :package "AITOOLS.PROCESS.DOMAIN" :symbol "DECODE-OUTPUT-OCTETS"
   :reason "SB-COVER does not mark the omitted end default in the keyword lambda list; decoder tests omit the range and verify the whole octet vector is decoded." :expected-uncovered-count 1)
  (:kind :branch :package "AITOOLS.PROCESS.DOMAIN" :symbol "WAIT-CONDITION"
   :reason "SB-COVER does not instrument DEFSTRUCT-generated slot type checks; wait-condition tests exercise valid and invalid values for every declared slot type." :expected-uncovered-count 10)
  (:kind :expression :package "AITOOLS.PROCESS.INFRASTRUCTURE" :symbol "%OPEN-INPUT-FILE"
   :reason "SB-COVER does not mark the omitted if-does-not-exist default in the keyword lambda list; file tests omit it and verify missing files signal a port error.")
  (:kind :expression :package "AITOOLS.PROCESS.INFRASTRUCTURE" :symbol "*LAUNCHED-SUPERVISORS*"
   :reason "The hash table initializer runs once while loading the source, before coverage instrumentation begins; supervisor tracking tests exercise the initialized table." :expected-uncovered-count 1)
  (:kind :expression :package "AITOOLS.PROCESS.INFRASTRUCTURE" :symbol "*LAUNCHED-SUPERVISORS-LOCK*"
   :reason "The lock initializer runs once while loading the source, before coverage instrumentation begins; supervisor tracking tests exercise the initialized lock." :expected-uncovered-count 3)))
