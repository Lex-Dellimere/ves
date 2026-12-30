;;;; Says what one instruction does to the flow of a program, and whether ARMv6-M has it.

(in-package :small-thumb)

(defstruct step
  "KIND is :next, :branch, :jump, :call, :return, :stop or :refused."
  kind
  (size 2)
  target
  literal
  reason)

(defun refuse (reason &optional (size 2))
  (make-step :kind :refused :size size :reason reason))

(defun extend-sign (value bits)
  (if (logbitp (1- bits) value) (- value (ash 1 bits)) value))

(defun decode-high-registers (code)
  "The forms of ADD, CMP, MOV, BX and BLX that reach every register."
  (let ((action (ldb (byte 2 8) code))
        (to (logior (ash (ldb (byte 1 7) code) 3) (ldb (byte 3 0) code)))
        (from (ldb (byte 4 3) code)))
    (cond
      ((and (= action 1) (< to 8) (< from 8)) (refuse "CMP of two low registers in the long form"))
      ((and (= action 1) (or (= to 15) (= from 15))) (refuse "CMP with the program counter"))
      ((and (= action 0) (= to 15)) (make-step :kind :jump))
      ((and (= action 2) (= to 15)) (make-step :kind :jump))
      ((< action 3) (make-step :kind :next))
      ((plusp (ldb (byte 3 0) code)) (refuse "BX with bits that have to be 0"))
      ((logbitp 7 code) (make-step :kind :call))
      ((= from 14) (make-step :kind :return))
      (t (make-step :kind :stop)))))

(defun decode-others (code)
  "The instructions from B000 to BFFF."
  (case (ldb (byte 4 8) code)
    (0 (make-step :kind :next))
    ((1 3 9 11) (refuse "CBZ or CBNZ"))
    (2 (make-step :kind :next))
    ((4 5) (if (zerop (ldb (byte 9 0) code)) (refuse "PUSH of nothing") (make-step :kind :next)))
    (6 (if (member code '(#xB662 #xB672))
           (make-step :kind :next)
           (refuse "CPS of the fault mask, or SETEND")))
    (10 (if (= (ldb (byte 2 6) code) 2) (refuse "HLT") (make-step :kind :next)))
    (12 (if (zerop (ldb (byte 9 0) code)) (refuse "POP of nothing") (make-step :kind :next)))
    (13 (make-step :kind :return))
    (14 (make-step :kind :next))
    (15 (cond
          ((plusp (ldb (byte 4 0) code)) (refuse "IT"))
          ((> (ldb (byte 4 4) code) 4) (refuse "a hint that ARMv6-M does not name"))
          (t (make-step :kind :next))))
    (t (refuse "no instruction"))))

(defun decode-literal (code address)
  (make-step :kind :next
             :literal (+ (logandc2 (+ address 4) 3) (* 4 (ldb (byte 8 0) code)))))

(defun decode-many (code)
  (if (zerop (ldb (byte 8 0) code))
      (refuse "LDM or STM of nothing")
      (make-step :kind :next)))

(defun decode-condition (code address)
  (case (ldb (byte 4 8) code)
    (14 (make-step :kind :stop))
    (15 (make-step :kind :next))
    (t (make-step :kind :branch
                  :target (+ address 4 (* 2 (extend-sign (ldb (byte 8 0) code) 8)))))))

(defun decode-short (code address)
  (let ((top (ldb (byte 5 11) code)))
    (cond
      ((and (= top 8) (logbitp 10 code)) (decode-high-registers code))
      ((= top 9) (decode-literal code address))
      ((<= 22 top 23) (decode-others code))
      ((<= 24 top 25) (decode-many code))
      ((<= 26 top 27) (decode-condition code address))
      ((= top 28) (make-step :kind :jump
                             :target (+ address 4 (* 2 (extend-sign (ldb (byte 11 0) code) 11)))))
      (t (make-step :kind :next)))))

(defun find-call-target (first second address)
  (let* ((sign (ldb (byte 1 10) first))
         (upper (- 1 (logxor (ldb (byte 1 13) second) sign)))
         (lower (- 1 (logxor (ldb (byte 1 11) second) sign)))
         (distance (logior (ash sign 24) (ash upper 23) (ash lower 22)
                           (ash (ldb (byte 10 0) first) 12)
                           (ash (ldb (byte 11 0) second) 1))))
    (+ address 4 (extend-sign distance 25))))

(defparameter *special-registers* '(0 1 2 3 5 6 7 8 9 16 20))

(defun decode-long (first second address)
  (let ((is-special (member (ldb (byte 8 0) second) *special-registers*)))
    (cond
      ((and (= (ldb (byte 5 11) first) 30) (= (logand second #xD000) #xD000))
       (make-step :kind :call :size 4 :target (find-call-target first second address)))
      ((and (= first #xF3EF) (= (ldb (byte 4 12) second) 8))
       (if is-special (make-step :kind :next :size 4) (refuse "MRS of BASEPRI or FAULTMASK" 4)))
      ((and (= (logand first #xFFF0) #xF380) (= (ldb (byte 8 8) second) #x88))
       (if is-special (make-step :kind :next :size 4) (refuse "MSR of BASEPRI or FAULTMASK" 4)))
      ((and (= first #xF3BF) (member second '(#x8F4F #x8F5F #x8F6F)))
       (make-step :kind :next :size 4))
      (t (refuse "an instruction of 32 bits that ARMv6-M lacks" 4)))))

(defun decode (image address)
  (let ((first (half-at image address)))
    (cond
      ((null first) (refuse "an address outside the program"))
      ((< first #xE800) (decode-short first address))
      (t (decode-long first (or (half-at image (+ address 2)) 0) address)))))
