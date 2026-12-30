;;;; The codes of the instructions for lanes, each with its instruction.

(in-package :arm64-encodings)

(defparameter *all-widths* '(1 2 4 8))

(defparameter *short-widths* '(1 2 4))

(defparameter *lane-letters* '((1 . "b") (2 . "h") (4 . "s") (8 . "d")))

;; The name of a code, its instruction and the widths of its lanes.
(defparameter *codes-of-two*
  '(("Add" "add" :all)
    ("Subtract" "sub" :all)
    ("Multiply" "mul" :short)
    ("MultiplyAdd" "mla" :short)
    ("MultiplySubtract" "mls" :short)
    ("AddHeld" "sqadd" :all)
    ("AddHeldUnsigned" "uqadd" :all)
    ("SubtractHeld" "sqsub" :all)
    ("SubtractHeldUnsigned" "uqsub" :all)
    ("Greater" "cmgt" :all)
    ("GreaterUnsigned" "cmhi" :all)
    ("Equal" "cmeq" :all)
    ("SharesOnes" "cmtst" :all)
    ("MoveSigned" "sshl" :all)
    ("MoveUnsigned" "ushl" :all)
    ("Least" "smin" :short)
    ("LeastUnsigned" "umin" :short)
    ("Most" "smax" :short)
    ("MostUnsigned" "umax" :short)
    ("AddPairs" "addp" :all)
    ("LeastOfPairs" "sminp" :short)
    ("LeastOfPairsUnsigned" "uminp" :short)
    ("MostOfPairs" "smaxp" :short)
    ("MostOfPairsUnsigned" "umaxp" :short)
    ("TakeEven" "uzp1" :all)))

(defparameter *logic-codes*
  '(("AndLanes" "and")
    ("AndNotLanes" "bic")
    ("OrLanes" "orr")
    ("XorLanes" "eor")
    ("ChooseByResult" "bsl")
    ("PutWhereSet" "bit")
    ("PutWhereClear" "bif")))

;; The last word of each is what stands behind the registers.
(defparameter *codes-of-one*
  '(("TurnWithinLongs" "rev64" :short "")
    ("Negate" "neg" :all "")
    ("GreaterThanZero" "cmgt" :all ", #0")
    ("EqualToZero" "cmeq" :all ", #0")
    ("LessThanZero" "cmlt" :all ", #0")))

(defparameter *codes-of-pairs*
  '(("WidenPairs" "saddlp")
    ("WidenPairsUnsigned" "uaddlp")
    ("AddWidenedPairs" "sadalp")
    ("AddWidenedPairsUnsigned" "uadalp")))

(defparameter *narrowing-codes*
  '(("CutLow" "xtn") ("HoldLow" "sqxtn") ("HoldLowUnsigned" "sqxtun")))

(defparameter *narrowing-by-number-codes*
  '(("CutRightByNumber" "shrn")
    ("HoldRightByNumber" "sqshrn")
    ("HoldRightUnsignedByNumber" "sqshrun")))

(defparameter *sums-with-half*
  '(("AddHalf" "saddw")
    ("AddHalfUnsigned" "uaddw")
    ("SubtractHalf" "ssubw")
    ("SubtractHalfUnsigned" "usubw")))

(defparameter *product-codes*
  '(("AddProductWide" "smlal")
    ("AddProductWideUnsigned" "umlal")
    ("SubtractProductWide" "smlsl")
    ("SubtractProductWideUnsigned" "umlsl")
    ("MultiplyWide" "smull")
    ("MultiplyWideUnsigned" "umull")))

(defparameter *codes-by-number*
  '(("LeftByNumber" "shl")
    ("RightByNumber" "ushr")
    ("RightSignedByNumber" "sshr")
    ("AddRightByNumber" "usra")
    ("AddRightSignedByNumber" "ssra")))

(defparameter *codes-across*
  '(("AddAcross" "addv")
    ("LeastAcross" "sminv")
    ("LeastAcrossUnsigned" "uminv")
    ("MostAcross" "smaxv")
    ("MostAcrossUnsigned" "umaxv")))

;; The instruction, the code, the register it writes and the one it reads.
(defparameter *single-codes*
  '(("mvn v3.16b, v17.16b" "logic(Invert)" 3 17)
    ("addp d3, v28.2d" "add_two_longs" 3 28)
    ("movi v19.16b, #0" "clear_lanes" 19 0)
    ("mov v19.d[1], x7" "put_second_long" 19 7)
    ("mov d19, v7.d[1]" "second_long" 19 7)
    ("fmov d9, x21" "from_general(true)" 9 21)
    ("fmov s9, w21" "from_general(false)" 9 21)
    ("fmov x21, d9" "to_general" 21 9)))
