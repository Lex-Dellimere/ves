;;;; Cases of bit fields, moves, comparisons, jumps, ordered accesses and vector lanes.

(in-package :arm64-encodings)

(defun add-shift-cases (is-wide)
  (let ((truth (spell-truth is-wide))
        (first-name (name-register 1 is-wide))
        (second-name (name-register 2 is-wide)))
    (dolist (places (list 1 5 (if is-wide 63 31)))
      (add-case (format nil "lsl ~A, ~A, #~D" first-name second-name places)
                (format nil "Encoder::registers(Encoder::shift_left(~A, ~D), 1, 2, 0)"
                        truth places))
      (loop for (word is-signed) in '(("lsr" "false") ("asr" "true"))
            do (add-case (format nil "~A ~A, ~A, #~D" word first-name second-name places)
                         (format nil "Encoder::registers(Encoder::shift_right(~A, ~D, ~A), 1, 2, 0)"
                                 truth places is-signed))))))

(defun add-cut-cases (is-wide)
  (let ((truth (spell-truth is-wide))
        (first-name (name-register 1 is-wide))
        (second-name (name-register 2 is-wide)))
    (loop for (place count) in '((0 8) (3 5) (12 20) (31 1) (0 16))
          do (loop for (is-signed letter) in '((nil "u") (t "s"))
                   do (add-case
                       (format nil "~Abfx ~A, ~A, #~D, #~D"
                               letter first-name second-name place count)
                       (format nil "Encoder::registers(Encoder::lift_field(~A, ~D, ~D, ~A), ~
                                    1, 2, 0)"
                               truth place count (spell-truth is-signed))))
             (loop for (kind word) in '(("UnsignedField" "ubfiz") ("SignedField" "sbfiz")
                                        ("InsertField" "bfi"))
                   do (add-case
                       (format nil "~A ~A, ~A, #~D, #~D" word first-name second-name place count)
                       (format nil "Encoder::registers(Encoder::lower_field(~A, ~A, ~D, ~D), ~
                                    1, 2, 0)"
                               kind truth place count))))))

(defun add-part-cases ()
  (loop for (name mnemonic) in '(("MoveOpposite" "movn") ("MoveNumber" "movz") ("MovePart" "movk"))
        do (dolist (is-wide *widths*)
             (dotimes (place (if is-wide 4 2))
               (add-case (format nil "~A ~A, #0xABCD, lsl #~D"
                                 mnemonic (name-register 9 is-wide) (* place 16))
                         (format nil "Encoder::registers(Encoder::part(~A, ~A, 0xABCD, ~D), ~
                                      9, 0, 0)"
                                 name (spell-truth is-wide) place))))))

(defun add-comparison-cases ()
  (dolist (is-wide *widths*)
    (loop for (kind word) in '(("CompareIf" "ccmp") ("CompareMinusIf" "ccmn"))
          do (dolist (condition-number '(0 3 13))
               (add-case (format nil "~A ~A, ~A, #~D, ~A"
                                 word
                                 (name-register 3 is-wide)
                                 (name-register 4 is-wide)
                                 condition-number
                                 (name-condition condition-number))
                         (format nil "Encoder::registers(Encoder::compare_if(~A, ~A, ~D, ~D), ~
                                      0, 3, 4)"
                                 kind (spell-truth is-wide) condition-number condition-number))
               (add-case (format nil "~A ~A, #~D, #5, ~A"
                                 word
                                 (name-register 3 is-wide)
                                 (* condition-number 2)
                                 (name-condition condition-number))
                         (format nil "Encoder::registers(Encoder::compare_number_if(~A, ~A, ~D, ~
                                      5, ~D), 0, 3, 0)"
                                 kind (spell-truth is-wide) condition-number
                                 (* condition-number 2)))))))

(defun add-reversal-cases ()
  (loop for (name word is-wide) in '(("ReverseBits" "rbit" nil) ("ReverseBits" "rbit" t)
                                     ("ReverseHalves" "rev16" nil) ("ReverseHalves" "rev16" t)
                                     ("ReverseWords" "rev" nil) ("ReverseWords" "rev32" t)
                                     ("LeadingZeros" "clz" nil) ("LeadingZeros" "clz" t))
        do (add-case (format nil "~A ~A, ~A"
                             word (name-register 20 is-wide) (name-register 21 is-wide))
                     (format nil "Encoder::registers(Encoder::code(~A, ~A), 20, 21, 0)"
                             name (spell-truth is-wide))))

  (add-case "rev x20, x21" "Encoder::registers(Encoder::long_code(ReverseLong), 20, 21, 0)")

  (loop for (name word) in '(("MultiplyAddLong" "smaddl") ("MultiplySubtractLong" "smsubl")
                             ("MultiplyAddLongUnsigned" "umaddl")
                             ("MultiplySubtractLongUnsigned" "umsubl"))
        do (add-case (format nil "~A x1, w2, w3, x4" word)
                     (format nil "Encoder::registers(Encoder::long_code(~A), 1, 2, 3) | ~
                                  Encoder::third_register(4)"
                             name)))

  (add-case "smulh x1, x2, x3" "Encoder::registers(Encoder::long_code(MultiplyTop), 1, 2, 3)")
  (add-case "umulh x1, x2, x3"
            "Encoder::registers(Encoder::long_code(MultiplyTopUnsigned), 1, 2, 3)"))

(defun add-field-cases ()
  (dolist (is-wide *widths*)
    (add-shift-cases is-wide)
    (add-cut-cases is-wide))

  (add-part-cases)
  (add-comparison-cases)
  (add-reversal-cases))

(defun add-conditional-jumps (distance)
  (let ((low (spell-hex (take-low-word distance))))
    (dotimes (condition-number 14)
      (add-case (format nil "b.~A .~@D" (name-condition condition-number) distance)
                (format nil "Encoder::jump_when(~D, ~A)" condition-number low)))

    (dolist (is-wide *widths*)
      (loop for (word is-zero) in '(("cbz" "true") ("cbnz" "false"))
            do (add-case (format nil "~A ~A, .~@D" word (name-register 9 is-wide) distance)
                         (format nil "Encoder::jump_on_zero(~A, ~A, 9, ~A)"
                                 (spell-truth is-wide) is-zero low))))))

(defun add-jump-cases ()
  (dolist (distance '(-134217728 -4 0 8 134217724))
    (let ((low (spell-hex (take-low-word distance))))
      (add-case (format nil "b .~@D" distance) (format nil "Encoder::jump(~A)" low))
      (add-case (format nil "bl .~@D" distance) (format nil "Encoder::call(~A)" low))))

  (dolist (distance '(-1048576 -4 8 1048572))
    (add-conditional-jumps distance))

  (dolist (distance '(-32768 -4 32764))
    (dolist (place '(0 31 32 63))
      (loop for (word is-zero) in '(("tbz" "true") ("tbnz" "false"))
            do (add-case (format nil "~A x9, #~D, .~@D" word place distance)
                         (format nil "Encoder::jump_on_bit(~D, ~A, 9, ~A)"
                                 place is-zero (spell-hex (take-low-word distance)))))))

  (dolist (distance '(-1048576 -1 0 5 1048575))
    (add-case (format nil "adr x7, .~@D" distance)
              (format nil "Encoder::registers(Encoder::near_address | ~
                           Encoder::split_address(~A), 7, 0, 0)"
                      (spell-hex (take-low-word distance))))))

(defun add-atomic-cases ()
  (loop for letters in '("b" "h" "" "")
        for size from 0
        do (let ((register (name-register 4 (= size 3))))
             (add-case (format nil "ldar~A ~A, [x5]" letters register)
                       (format nil "Encoder::registers(Encoder::ordered_access(~D, true), 4, 5, 0)"
                               size))
             (add-case (format nil "stlr~A ~A, [x5]" letters register)
                       (format nil "Encoder::registers(Encoder::ordered_access(~D, false), 4, 5, 0)"
                               size))
             (add-case (format nil "ldaxr~A ~A, [x5]" letters register)
                       (format nil "Encoder::registers(Encoder::exclusive_load(~D), 4, 5, 0)" size))
             (add-case (format nil "stlxr~A w6, ~A, [x5]" letters register)
                       (format nil "Encoder::registers(Encoder::exclusive_store(~D), 4, 5, 6)"
                               size))))

  (loop for (text value)
          in '(("ldr w3, .+8" "Encoder::load_beside(access(2, true, false)) | 0x43")
               ("ldr x3, .+8" "Encoder::load_beside(access(3, true, false)) | 0x43")
               ("ldrsw x3, .+8" "Encoder::load_beside(access(2, true, true)) | 0x43")
               ("ret" "Encoder::go_back")
               ("br x16" "Encoder::registers(Encoder::jump_to_register, 0, 16, 0)")
               ("blr x16" "Encoder::registers(Encoder::call_register, 0, 16, 0)")
               ("svc #0" "Encoder::system_call")
               ("brk #0" "Encoder::stop")
               ("nop" "Encoder::nothing")
               ("mov x3, x4" "Encoder::registers(Encoder::code_of_move(true), 3, 31, 4)")
               ("mov w3, w4" "Encoder::registers(Encoder::code_of_move(false), 3, 31, 4)"))
        do (add-case text value)))
