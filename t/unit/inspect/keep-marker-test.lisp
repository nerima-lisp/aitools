(in-package #:aitools.inspect.test)

(describe "aitools.inspect.application markers kept between shown lines"
  (it-each ((() t ((nil . :new)))
            (() nil ((nil . :new)))
            (((t . :line)) nil ((nil . :new) (t . :line)))
            (((nil . :first) (t . :line)) nil ((nil . :first) (t . :line)))
            (((nil . :first)) t ((nil . :new) (nil . :first)))
            (((nil . :first) (t . :line)) t ((nil . :new) (nil . :first) (t . :line)))
            (((nil . :last) (nil . :first) (t . :line)) t
             ((nil . :new) (nil . :first) (t . :line))))
      "adds a marker to ~S when more lines are shown ~S"
      (entries more-shown-p expected)
    (expect (aitools.inspect.application::%keep-marker entries '(nil . :new) more-shown-p)
            :to-equal expected)))
