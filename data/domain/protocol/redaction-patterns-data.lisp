;;;;
;;;; Only known formats are masked. A general entropy detector would mask
;;;; git SHAs, UUIDs, and other long identifiers.
(in-package #:aitools.data)

(defparameter *redaction-literal-prefixes*
  '("ghp_" "gho_" "github_pat_" "sk-")
  "Prefixes that, once seen, mask themselves plus every following token
character (see %TOKEN-CHAR-P in redaction-patterns.lisp). Matched case-sensitively:
issuers emit them in exactly this case.")

(defparameter *redaction-aws-key-prefixes*
  '("AKIA" "ASIA")
  "AWS access key id prefixes. Unlike *REDACTION-LITERAL-PREFIXES* these are
ordinary uppercase letters that also begin words (\"ASIAN\") and names
(\"Asia/Tokyo\"), so a match additionally requires the fixed id shape: the
prefix followed by exactly 16 uppercase letters or digits.")

(defparameter *redaction-aws-key-body-length* 16)

(defparameter *redaction-slack-prefixes*
  '("xoxb-" "xoxp-" "xoxa-" "xoxr-" "xoxs-" "xoxo-")
  "The `xox*` family of Slack token prefixes redaction masks; kept separate
from *REDACTION-LITERAL-PREFIXES* because the family shares a 3-character
stem (`xox`) with a variable 4th character, not one fixed string.")

(defparameter *redaction-secret-key-names*
  '("password" "passwd" "secret" "token" "api_key" "apikey" "access_key"
    "access_token" "auth_token" "client_secret" "secret_key" "private_key")
  "Key names redaction treats as naming a secret: when one of these
(case-insensitively) is immediately followed by `=` or `:` and a value, the
value is masked regardless of its own shape.")

(defparameter *redaction-extra-prefixes* (quote ("ghs_" "ghu_" "ghr_" "AGE-SECRET-KEY-1" "glpat-" "glrt-" "npm_" "pypi-" "whsec_" "sk_live_" "rk_live_" "AIza" "hf_" "xapp-" "xoxe-")))

(defparameter *redaction-extra-key-names* (quote ("api-key" "access-key" "auth-token" "client-secret" "secret-key" "private-key")))

(defparameter *redaction-separator-spellings*
  '((#\: (#xFF1A) (#xFE55) (#xFE13) (#x81 #x46) (#xA1 #xA7) (#xFFFD #x46))
    (#\= (#xFF1D) (#xFE66) (#x81 #x81) (#xA1 #xE1))
    (#\Space (#xA0) (#x202F) (#x205F) (#x3000) (#x81 #x40) (#xA1 #xA1) (#xFFFD #x40)
     "\\u{3000}" "\\u{00A0}")
    (#\Space (#x2000) (#x2001) (#x2002) (#x2003) (#x2004) (#x2005) (#x2006) (#x2007)
     (#x2008) (#x2009) (#x200A)))
  "The other ways a colon, an equals sign and a space are written between a key
name and its value, each a string or a list of character codes. One code is the
character itself. Two are its bytes in Shift_JIS or EUC-JP read as one character
each, or, after #xFFFD, what is left of the Shift_JIS bytes in text decoded as
UTF-8. `read --escape-invisible` writes the two strings.")

(export '(*redaction-literal-prefixes* *redaction-aws-key-prefixes* *redaction-aws-key-body-length* *redaction-slack-prefixes* *redaction-secret-key-names* *redaction-extra-prefixes* *redaction-extra-key-names* *redaction-separator-spellings*))
