;;;; Reads the listing of QEMU for instructions whose registers decide an address or a division.

(require :base (merge-pathnames "../base.lisp" *load-truename*))

(defpackage :listing
  (:use :cl)
  (:import-from :ves-base #:split-words #:split-text #:join-texts #:contains #:count-places)
  (:import-from :ves-base/patterns #:find-match #:find-matches)
  (:export #:watched #:watched-place #:watched-first #:watched-second #:watched-shift
           #:watched-is-division #:watched-condition #:list-watched #:describe-watched))

(in-package :listing)

(defstruct watched
  "An instruction with one register or two, by their numbers, a shift for the second one, and the
number of the condition under which it runs, or nil."
  place name text first second (shift 0) is-division condition)

(defstruct processor
  "The numbers of the registers, and what finds the registers to watch in an instruction."
  numbers find-operands)

(defparameter *line*
  (concatenate 'string
               "(?m)^IN: ?(\\S*)\\n0x([0-9a-f]+): +(?:[0-9a-f]{4,8} )+ *(.+?)"
               " *(?:#.*0x.*)?$")
  "A function, an address and an instruction. Its bytes and the note at the end are left out.")

(defparameter *division* "^(?:[us]div|div|rem)\\S*\\s+\\w+, ?(\\w+), ?(\\w+)$")
(defparameter *thumb-address* "\\[(\\w+)(?:, (?!#)(\\w+)(?:, lsl #(\\d))?)?")
(defparameter *thumb-many* "^v?(?:ldm|stm)\\S*\\s+(\\w+)")
(defparameter *riscv-address* "\\((\\w+)\\)$")
(defparameter *block-of-if* "^i(t[te]*)\\s+(\\w\\w)$")

(defparameter *conditions*
  '("eq" "ne" "hs" "lo" "mi" "pl" "vs" "vc" "hi" "ls" "ge" "lt" "gt" "le")
  "Each odd one is the opposite of the one before it.")

(defun number-registers (names)
  (loop for name in names
        for number from 0
        collect (cons name number)))

(defparameter *thumb-registers*
  (append (number-registers (loop for number below 16
                                  collect (format nil "r~D" number)))
          (loop for name in '("sb" "sl" "fp" "ip" "sp" "lr" "pc")
                for number from 9
                collect (cons name number))))

(defparameter *riscv-registers*
  (number-registers
   (split-words (concatenate 'string
                             "zero ra sp gp tp t0 t1 t2 s0 s1 a0 a1 a2 a3 a4 a5 a6 a7 "
                             "s2 s3 s4 s5 s6 s7 s8 s9 s10 s11 t3 t4 t5 t6"))))

(defun find-riscv-operands (text)
  "The register of an address with no second one. The stack pointer tells nothing."
  (let ((register (second (find-match *riscv-address* text))))
    (unless (equal register "sp")
      (list register nil 0))))

(defun find-thumb-operands (text)
  "The base, the index and its shift. A place beside the counter or the stack pointer is fixed."
  (destructuring-bind (&optional whole base index shift)
      (or (find-match *thumb-address* text) (find-match *thumb-many* text))
    (when (and whole
               (string/= base "pc")
               (or index (string/= base "sp")))
      (list base index (if shift (parse-integer shift) 0)))))

(defparameter *thumb*
  (make-processor :numbers *thumb-registers* :find-operands #'find-thumb-operands))

(defparameter *riscv*
  (make-processor :numbers *riscv-registers* :find-operands #'find-riscv-operands))

(defun find-processor (target)
  (if (contains "Thumb" target) *thumb* *riscv*))

(defun find-number (processor register)
  (when register
    (or (cdr (assoc register (processor-numbers processor) :test #'string=))
        (error "no register is named ~A" register))))

(defun watch-line (processor place name text condition)
  "The instruction as one to watch, or nil if no register decides anything."
  (destructuring-bind (&optional is-division divided divisor) (find-match *division* text)
    (destructuring-bind (&optional first second (shift 0))
        (if is-division
            (list divided divisor)
            (funcall (processor-find-operands processor) text))
      (when first
        (make-watched :place place
                      :name name
                      :text text
                      :first (find-number processor first)
                      :second (find-number processor second)
                      :shift shift
                      :is-division (and is-division t)
                      :condition condition)))))

(defun list-conditions (text)
  "The conditions of the instructions after one such as ite eq, or nothing."
  (destructuring-bind (&optional whole letters name) (find-match *block-of-if* text)
    (when whole
      (loop with number = (position name *conditions* :test #'string=)
            for letter across letters
            collect (if (char= letter #\e)
                        (logxor number 1)
                        number)))))

(defun read-lines (log)
  "Lists of an address, a function and an instruction, in the order of the addresses."
  (let ((lines (loop for (nil name place text) in (find-matches *line* log)
                     collect (list (parse-integer place :radix 16) name text))))
    (when (or (null lines) (< (length lines) (count-places (format nil "~%0x") log)))
      (error "the listing was not read whole"))

    (sort (remove-duplicates lines :key #'first) #'< :key #'first)))

(defun list-watched (target log)
  "Every instruction in the log that has to be watched."
  (loop with processor = (find-processor target)
        with conditions = '()
        for (place name text) in (read-lines log)
        for watched = (watch-line processor place name text (pop conditions))
        when (list-conditions text)
          do (setf conditions (list-conditions text))
        when watched
          collect watched))

(defun describe-watched (watched)
  (format nil "~A #x~(~X~) ~A"
          (watched-name watched)
          (watched-place watched)
          (join-texts (split-words (watched-text watched)) " ")))

(provide :listing)
