;;;; The 32 bit form of the 16 bit instructions of RISC-V (the C extension).

(defpackage :riscv-expansion
  (:use :cl)
  (:export #:read-signed #:expand-instruction))

(in-package :riscv-expansion)

(defun read-signed (value width)
  "The low bits of the value as a signed number."
  (let ((low-bits (ldb (byte width 0) value)))
    (if (logbitp (1- width) low-bits)
        (- low-bits (ash 1 width))
        low-bits)))

(defparameter *immediates*
  '((:six 0 1 2 3 4 nil nil nil nil nil 5)
    (:word nil nil nil 6 2 nil nil nil 3 4 5)
    (:long nil nil nil 6 7 nil nil nil 3 4 5)
    (:stack-place nil nil nil 3 2 6 7 8 9 4 5)
    (:stack-step 5 7 8 6 4 nil nil nil nil nil 9)
    (:word-load 6 7 2 3 4 nil nil nil nil nil 5)
    (:long-load 6 7 8 3 4 nil nil nil nil nil 5)
    (:word-store nil nil nil nil nil 6 7 2 3 4 5)
    (:long-store nil nil nil nil nil 6 7 8 3 4 5)
    (:jump 5 1 2 3 7 6 10 8 9 4 11)
    (:branch 5 1 2 6 7 nil nil nil 3 4 8))
  "For the bits 2 to 12 of an instruction, the place of each in the number, or NIL.")

(defun read-immediate (half name)
  (loop for place in (rest (assoc name *immediates*))
        for bit from 2
        when place
          sum (ash (ldb (byte 1 bit) half) place)))

(defun join-fields (code &rest values-and-places)
  "Puts each value at its place beside the code."
  (loop for (value place) on values-and-places by #'cddr
        do (setf code (logior code (ash value place)))
        finally (return code)))

(defun encode-immediate (code target base number)
  (join-fields code target 7 base 15 (ldb (byte 12 0) number) 20))

(defun encode-store (code source base number)
  (join-fields code (ldb (byte 5 0) number) 7 base 15 source 20 (ldb (byte 7 5) number) 25))

(defun encode-registers (code target one two)
  (join-fields code target 7 one 15 two 20))

(defun encode-branch (code one distance)
  (join-fields code
               (ldb (byte 1 11) distance) 7
               (ldb (byte 4 1) distance) 8
               one 15
               (ldb (byte 6 5) distance) 25
               (ldb (byte 1 12) distance) 31))

(defun encode-jump (target distance)
  (join-fields #x6F
               target 7
               (ldb (byte 8 12) distance) 12
               (ldb (byte 1 11) distance) 20
               (ldb (byte 10 1) distance) 21
               (ldb (byte 1 20) distance) 31))

(defun read-near-register (half place)
  "Three bits name one of the registers 8 to 15."
  (+ 8 (ldb (byte 3 place) half)))

(defun refuse-instruction (half)
  (error "no instruction ~4,'0x" half))

(defun expand-memory-access (half)
  "The instructions whose low bits are 0."
  (let ((near-low (read-near-register half 2))
        (near-high (read-near-register half 7)))
    (case (ash half -13)
      (0 (encode-immediate #x13 near-low 2 (read-immediate half :stack-place)))
      (2 (encode-immediate #x2003 near-low near-high (read-immediate half :word)))
      (3 (encode-immediate #x3003 near-low near-high (read-immediate half :long)))
      (6 (encode-store #x2023 near-low near-high (read-immediate half :word)))
      (7 (encode-store #x3023 near-low near-high (read-immediate half :long)))
      (t (refuse-instruction half)))))

(defparameter *register-codes*
  #(#x40000033 #x4033 #x6033 #x7033 #x4000003B #x3B)
  "sub, xor, or, and, subw, addw.")

(defun expand-near-calculation (half)
  (let ((register (read-near-register half 7))
        (other-register (read-near-register half 2))
        (number (read-immediate half :six)))
    (ecase (ldb (byte 2 10) half)
      (0 (encode-immediate #x5013 register register number))
      (1 (logior (ash 1 30) (encode-immediate #x5013 register register number)))
      (2 (encode-immediate #x7013 register register (read-signed number 6)))
      (3 (encode-registers (aref *register-codes*
                                 (logior (ldb (byte 2 5) half) (ash (ldb (byte 1 12) half) 2)))
                           register
                           register
                           other-register)))))

(defun expand-upper-number (half register)
  "An upper immediate, or a step of the stack pointer for register 2."
  (if (= register 2)
      (encode-immediate #x13 2 2 (read-signed (read-immediate half :stack-step) 10))
      (join-fields #x37
                   register 7
                   (ldb (byte 20 0) (read-signed (read-immediate half :six) 6)) 12)))

(defun expand-number-work (half is-wide)
  "The instructions whose low bits are 1."
  (let ((register (ldb (byte 5 7) half))
        (number (read-signed (read-immediate half :six) 6))
        (jump-distance (read-signed (read-immediate half :jump) 12)))
    (ecase (ash half -13)
      (0 (encode-immediate #x13 register register number))
      (1 (if is-wide
             (encode-immediate #x1B register register number)
             (encode-jump 1 jump-distance)))
      (2 (encode-immediate #x13 register 0 number))
      (3 (expand-upper-number half register))
      (4 (expand-near-calculation half))
      (5 (encode-jump 0 jump-distance))
      ((6 7) (encode-branch (if (logbitp 13 half) #x1063 #x63)
                            (read-near-register half 7)
                            (read-signed (read-immediate half :branch) 9))))))

(defun expand-move (half)
  "Moves, additions and jumps to a register."
  (let ((register (ldb (byte 5 7) half))
        (other-register (ldb (byte 5 2) half))
        (is-second-form (logbitp 12 half)))
    (cond
      ((and is-second-form (zerop register)) #x100073)
      ((plusp other-register)
       (encode-registers #x33 register (if is-second-form register 0) other-register))
      (t (join-fields (if is-second-form #xE7 #x67) register 15)))))

(defun expand-stack-access (half)
  "The instructions whose low bits are 2."
  (let ((register (ldb (byte 5 7) half))
        (other-register (ldb (byte 5 2) half)))
    (case (ash half -13)
      (0 (encode-immediate #x1013 register register (read-immediate half :six)))
      (2 (encode-immediate #x2003 register 2 (read-immediate half :word-load)))
      (3 (encode-immediate #x3003 register 2 (read-immediate half :long-load)))
      (4 (expand-move half))
      (6 (encode-store #x2023 other-register 2 (read-immediate half :word-store)))
      (7 (encode-store #x3023 other-register 2 (read-immediate half :long-store)))
      (t (refuse-instruction half)))))

(defun expand-instruction (half is-wide)
  "A processor with 64 bits is wide."
  (ecase (ldb (byte 2 0) half)
    (0 (expand-memory-access half))
    (1 (expand-number-work half is-wide))
    (2 (expand-stack-access half))))
