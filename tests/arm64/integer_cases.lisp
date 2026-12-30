;;;; Cases of arithmetic and logic on registers and numbers.

(in-package :arm64-encodings)

(defparameter *plain*
  '(("Add" "add") ("AddFlags" "adds") ("Subtract" "sub") ("SubtractFlags" "subs")
    ("AndRegisters" "and") ("AndNot" "bic") ("OrRegisters" "orr") ("OrNot" "orn")
    ("XorRegisters" "eor") ("XorNot" "eon") ("AndFlags" "ands") ("DivideCode" "udiv")
    ("DivideSignedCode" "sdiv") ("MoveLeft" "lsl") ("MoveRight" "lsr") ("MoveRightSigned" "asr")
    ("TurnRight" "ror") ("Choose" "csel") ("ChooseNext" "csinc") ("ChooseNot" "csinv")
    ("ChooseMinus" "csneg") ("MultiplyAdd" "madd") ("MultiplySubtract" "msub")
    ("ExtractBits" "extr")))

(defun find-mnemonic (name)
  (second (assoc name *plain* :test #'string=)))

(defun add-plain-case (name mnemonic is-wide to first-source second-source)
  (let ((code (format nil "Encoder::registers(Encoder::code(~A, ~A), ~D, ~D, ~D)"
                      name (spell-truth is-wide) to first-source second-source))
        (text (format nil "~A ~A, ~A, ~A"
                      mnemonic
                      (name-register to is-wide)
                      (name-register first-source is-wide)
                      (name-register second-source is-wide))))
    (cond ((starts-with "Choose" name)
           (let ((condition-number (mod (+ (* to 3) first-source) 14)))
             (add-case (format nil "~A, ~A" text (name-condition condition-number))
                       (format nil "~A | Encoder::choice_on(~D)" code condition-number))))
          ((starts-with "Multiply" name)
           (add-case (format nil "~A, ~A" text (name-register 9 is-wide))
                     (format nil "~A | Encoder::third_register(9)" code)))
          ((string= name "ExtractBits")
           (let* ((last-bit (if is-wide 45 13))
                  (form (format nil "Encoder::field(ExtractBits, ~A, ~D, ~D)"
                                (spell-truth is-wide) second-source last-bit)))
             (add-case (format nil "~A, #~D" text last-bit)
                       (format nil "Encoder::registers(~A, ~D, ~D, 0)" form to first-source))))
          (t (add-case text code)))))

(defun add-plain-cases ()
  (loop for (name mnemonic) in *plain*
        do (dolist (is-wide *widths*)
             (loop for (to first-source second-source)
                     in '((0 1 2) (30 29 28) (31 5 17) (5 31 18) (19 20 31))
                   do (add-plain-case name mnemonic is-wide to first-source second-source)))))

(defun add-shifted-case (name is-wide shift word places)
  (add-case (format nil "~A ~A, ~A, ~A, ~A #~D"
                    (find-mnemonic name)
                    (name-register 3 is-wide)
                    (name-register 4 is-wide)
                    (name-register 5 is-wide)
                    word
                    places)
            (format nil "Encoder::registers(Encoder::code(~A, ~A), 3, 4, 5) | ~
                         Encoder::shifted(~A, ~D)"
                    name (spell-truth is-wide) shift places)))

(defun add-shifted-cases ()
  (dolist (name '("Add" "SubtractFlags" "AndRegisters" "XorNot"))
    (dolist (is-wide *widths*)
      (loop for (shift word) in '(("LeftShift" "lsl") ("RightShift" "lsr") ("SignedShift" "asr")
                                  ("TurnShift" "ror"))
            unless (and (string= word "ror")
                        (member name '("Add" "SubtractFlags") :test #'string=))
              do (dolist (places (list 1 31 (if is-wide 63 17)))
                   (add-shifted-case name is-wide shift word places))))))

(defun add-extended-cases ()
  (loop for (name mnemonic) in '(("AddExtended" "add") ("AddExtendedFlags" "adds")
                                 ("SubtractExtended" "sub") ("SubtractExtendedFlags" "subs"))
        do (loop for (extend word)
                   in '(("ByteExtend" "uxtb") ("HalfExtend" "uxth") ("WordExtend" "uxtw")
                        ("LongExtend" "uxtx") ("SignedByteExtend" "sxtb")
                        ("SignedHalfExtend" "sxth") ("SignedWordExtend" "sxtw"))
                 do (loop for places from 1 to 4
                          do (add-case
                              (format nil "~A x6, x7, ~A, ~A #~D"
                                      mnemonic
                                      (name-register 8 (string= word "uxtx"))
                                      word
                                      places)
                              (format nil "Encoder::registers(Encoder::code(~A, true), 6, 7, 8) | ~
                                           Encoder::extended(~A, ~D)"
                                      name extend places))))))

(defun add-number-cases ()
  (loop for (name mnemonic) in '(("AddNumber" "add") ("AddNumberFlags" "adds")
                                 ("SubtractNumber" "sub") ("SubtractNumberFlags" "subs"))
        do (dolist (is-wide *widths*)
             (dolist (number '(0 1 4095 4096 #x123000 #xFFF000))
               (add-case (format nil "~A ~A, ~A, #~D"
                                 mnemonic
                                 (name-register 10 is-wide)
                                 (name-register 11 is-wide)
                                 number)
                         (format nil "Encoder::registers(Encoder::code(~A, ~A), 10, 11, 0) | ~
                                      sum(~D)"
                                 name (spell-truth is-wide) number))))))

(defun draw-mask (size chance)
  "A run of bits in a field of this size, turned, and repeated over 64 bits."
  (let* ((count (draw-inclusive chance 1 (1- size)))
         (turn (draw-inclusive chance 0 (1- size)))
         (ones (1- (ash 1 count)))
         (turned (ldb (byte size 0) (logior (ash ones (- turn)) (ash ones (- size turn))))))
    (loop for place from 0 below 64 by size
          sum (ash turned place))))

(defun list-masks (chance)
  (let ((masks (loop for size in '(2 4 8 16 32 64)
                     append (loop repeat 14
                                  collect (draw-mask size chance)))))
    (sort (remove-duplicates masks) #'<)))

(defun add-mask-case (name mnemonic value)
  (add-case (format nil "~A x1, x2, #~A" mnemonic (spell-hex value))
            (format nil "Encoder::registers(Encoder::code(~A, true), 1, 2, 0) | logic(~A, true)"
                    name (spell-hex value)))

  (let ((low (take-low-word value)))
    (when (= low (ash value -32))
      (add-case (format nil "~A w1, w2, #~A" mnemonic (spell-hex low))
                (format nil "Encoder::registers(Encoder::code(~A, false), 1, 2, 0) | ~
                             logic(~A, false)"
                        name (spell-hex low))))))

(defun add-refused-cases (chance)
  "Numbers that no logic instruction takes."
  (dolist (value (append (list 0 #xFFFFFFFFFFFFFFFF 5 #x1234 #xFFFF0001 #x8000000000000005)
                         (loop repeat 40
                               collect (draw-bits chance 64))))
    (add-case ".word 0" (format nil "refused(~A, true)" (spell-hex value))))

  (add-case "and w1, w2, #0xffff0001"
            (format nil "Encoder::registers(Encoder::code(AndNumber, false), 1, 2, 0) | ~
                         logic(0xffff0001, false)"))

  (dolist (value '(0 #xFFFFFFFF 5 #x1234 #xFFFF0005))
    (add-case ".word 0" (format nil "refused(~A, false)" (spell-hex value)))))

(defun add-integer-cases (chance)
  (add-plain-cases)
  (add-shifted-cases)
  (add-extended-cases)
  (add-number-cases)

  (let ((masks (list-masks chance)))
    (loop for (name mnemonic) in '(("AndNumber" "and") ("OrNumber" "orr") ("XorNumber" "eor")
                                   ("AndNumberFlags" "ands"))
          do (dolist (value masks)
               (add-mask-case name mnemonic value))))

  (add-refused-cases chance))
