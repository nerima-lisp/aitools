(:context :protocol
 :state :measured
 :source :linux-ci
 :expression-covered 1740
 :expression-total 1740
 :branch-covered 230
 :branch-total 230
 :coverage-exclusions
 ((:kind :expression :package "AITOOLS.PROTOCOL.DOMAIN" :symbol "*PREMASKED-COUNTS*"
   :reason "A DEFVAR initializer is evaluated only while loading the source with the variable unbound, so no spec can mark the MAKE-HASH-TABLE call and its six arguments; serialization tests store and read counts in the initialized table." :expected-uncovered-count 7)
  (:kind :expression :package "AITOOLS.PROTOCOL.DOMAIN" :symbol "COMMAND-SCHEMA"
   :reason "SB-COVER does not mark keyword defaults in the generated DEFSTRUCT constructor; schema tests exercise the omitted defaults." :expected-uncovered-count 3)
  (:kind :expression :package "AITOOLS.PROTOCOL.DOMAIN" :symbol "MAKE-OK-ENVELOPE"
   :reason "SB-COVER attributes the :STATUS default expression to the DEFUN lambda list rather than calls that omit it; protocol tests exercise the default." :expected-uncovered-count 1)
  (:kind :branch :package "AITOOLS.PROTOCOL.APPLICATION" :symbol "COMMAND-DECLARATION"
   :reason "The group slot OR type is declarative metadata; validation admits only NIL or a non-empty string." :expected-uncovered-count 2)
  (:kind :branch :package "AITOOLS.PROTOCOL.APPLICATION" :symbol "COMMAND-RESULT"
   :reason "The kind slot MEMBER type is declarative metadata; the CPS adapter constructs only the three valid kinds." :expected-uncovered-count 2)
  (:kind :branch :package "AITOOLS.PROTOCOL.DOMAIN" :symbol "COMMAND-SCHEMA"
   :reason "SB-COVER attributes the generated DEFSTRUCT constructor slot type check for (OR NULL STRING) to declarative type metadata; schema tests cover NIL, string, and invalid values." :expected-uncovered-count 2)))
