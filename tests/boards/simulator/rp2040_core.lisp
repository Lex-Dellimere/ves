;;;; What a Cortex-M0+ has less than a Cortex-M33: most instructions, accesses that are not lined up
;;;; and many registers of the core.

(defpackage :rp2040-core
  (:use :cl :words :core-state :core-registers)
  (:export #:check-code #:check-alignment #:read-small-register #:write-small-register))

(in-package :rp2040-core)

;;; Instructions

(defun is-register-of-the-core (number)
  "The special registers of ARMv6-M: the flags, the numbers of exceptions, both stacks, PRIMASK and
CONTROL."
  (member number '(0 1 2 3 5 6 7 8 9 16 20)))

(defun has-short (code)
  (case (ldb (byte 8 8) code)
    ((#x44 #x45 #x46) t)
    (#x47 (zerop (ldb (byte 3 0) code)))
    ((#xB1 #xB3 #xB9 #xBB) nil)
    (#xB6 (member code '(#xB662 #xB672)))
    (#xBA (/= (ldb (byte 2 6) code) 2))
    (#xBF (and (zerop (ldb (byte 4 0) code)) (<= code #xBF40)))
    ((#xB7 #xB8) nil)
    (t (<= code #xE7FF))))

(defun has-long (one two)
  (or (and (= (logand one #xF800) #xF000) (= (logand two #xD000) #xD000))
      (and (= one #xF3BF) (member two '(#x8F4F #x8F5F #x8F6F)))
      (and (= one #xF3EF)
           (= (logand two #xF000) #x8000)
           (is-register-of-the-core (ldb (byte 8 0) two)))
      (and (= (logand one #xFFF0) #xF380)
           (= (logand two #xFF00) #x8800)
           (is-register-of-the-core (ldb (byte 8 0) two)))))

(defun check-code (address one two)
  "Raises the fault of an instruction that ARMv6-M lacks. Two is NIL for one of 16 bits."
  (unless (if two (has-long one two) (has-short one))
    (raise-fault +undefined+ nil "~(~4,'0x~@[ ~4,'0x~]~) at ~A is no instruction of ARMv6-M"
                 one two (write-hex address))))

;;; Memory

(defun check-alignment (address size)
  (unless (zerop (mod address size))
    (raise-fault +unaligned+ address "~D bytes at ~A, which is no multiple of ~D"
                 size (write-hex address) size)))

;;; Registers of the core. The other half of each reading function is that of the larger core.

(defconstant +number+ #x410CC601 "The Cortex-M0+ in release r0p1.")

(defun is-known (address)
  (let ((offset (- address #xE000E000)))
    (or (<= #x010 offset #x01C)
        (member offset '(#x100 #x180 #x200 #x280))
        (<= #x400 offset #x41C)
        (member offset '(#xD00 #xD04 #xD08 #xD0C #xD10 #xD14 #xD1C #xD20 #xD24)))))

(defun check-register (address what)
  (unless (is-known address)
    (stop-run "a ~A the core register ~A, which a Cortex-M0+ does not have"
              what (write-hex address))))

(defun is-priority (address)
  (or (<= #xE000E400 address #xE000E41C)
      (<= #xE000ED1C address #xE000ED20)))

(defun read-small-register (core address)
  (check-register address "read of")

  (if (= address #xE000ED00)
      +number+
      (read-core-register core address)))

(defun write-small-register (core address value)
  "Priorities have two bits, and a table of 48 vectors starts at a multiple of 256."
  (check-register address "write to")

  (when (and (= address #xE000ED08) (plusp (ldb (byte 8 0) value)))
    (stop-run "the vector table at ~A does not stand on a multiple of 256" (write-hex value)))

  (write-core-register core address (if (is-priority address) (logand value #xC0C0C0C0) value)))
