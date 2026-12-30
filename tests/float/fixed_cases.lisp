;;;; What each job of the fixed point program must give, worked out with fractions.
(defpackage :fixed-cases
  (:use :common-lisp)
  (:export #:fixed-job-letter #:fixed-job-name #:fixed-jobs #:fixed-result))

(in-package :fixed-cases)

(defstruct fixed-type
  scale
  bits)

(defstruct operands
  "Both words, read as fraction16, fraction32 and fixed32, and the second one as an i32 too."
  one two first-long second-long left right number)

(defstruct fixed-job
  letter
  name
  work)

(defparameter *fraction-16* (make-fixed-type :scale 15 :bits 16))
(defparameter *fraction-32* (make-fixed-type :scale 31 :bits 32))
(defparameter *fixed-32* (make-fixed-type :scale 16 :bits 32))
(defparameter *whole-32* (make-fixed-type :scale 0 :bits 32))

(defun read-signed (word bits)
  "The lowest BITS of a word as a number with a sign."
  (let ((part (ldb (byte bits 0) word)))
    (if (logbitp (1- bits) part)
        (- part (ash 1 bits))
        part)))

(defun read-as (word kind)
  (/ (read-signed word (fixed-type-bits kind))
     (expt 2 (fixed-type-scale kind))))

(defun read-operands (one two)
  (make-operands :one (read-as one *fraction-16*)
                 :two (read-as two *fraction-16*)
                 :first-long (read-as one *fraction-32*)
                 :second-long (read-as two *fraction-32*)
                 :left (read-as one *fixed-32*)
                 :right (read-as two *fixed-32*)
                 :number (read-signed two 32)))

(defun round-to-step (value kind)
  "The nearest step of a type, ties to even, as a whole number of steps."
  (values (round (* value (expt 2 (fixed-type-scale kind))))))

(defun stop-at-ends (steps kind)
  (let ((half (ash 1 (1- (fixed-type-bits kind)))))
    (max (- half) (min steps (1- half)))))

(defun stopped (value kind)
  (stop-at-ends (round-to-step value kind) kind))

(defun wrapped (value kind)
  (read-signed (round-to-step value kind) (fixed-type-bits kind)))

(defun divided (left right scale kind)
  "A quotient has the scale of its left side and is cut toward zero."
  (stopped (/ (truncate (* (/ left right) (expt 2 scale)))
              (expt 2 scale))
           kind))

(defun truth (holds)
  (if holds 1 0))

(defmacro define-jobs (name &rest rows)
  "Each row holds the letter, the name and the wanted value of a job, written with the slots of
OPERANDS. A function can't take such a row, since the value is worked out later for each case."
  `(defparameter ,name
     (list ,@(loop for (letter title wanted) in rows
                   collect `(make-fixed-job
                             :letter ,letter
                             :name ,title
                             :work (lambda (given)
                                     (with-accessors ((one operands-one)
                                                      (two operands-two)
                                                      (first-long operands-first-long)
                                                      (second-long operands-second-long)
                                                      (left operands-left)
                                                      (right operands-right)
                                                      (number operands-number))
                                         given
                                       ,wanted)))))))

(define-jobs *jobs*
  (#\a "fraction16 + fraction16 as fixed32" (stopped (+ one two) *fixed-32*))
  (#\b "fraction16 - fraction16 as fixed32" (stopped (- one two) *fixed-32*))
  (#\c "clamp(fraction16 * fraction16, fraction32)" (stopped (* one two) *fraction-32*))
  (#\d "clamp(fraction32 + fraction32, fraction32)"
   (stopped (+ first-long second-long) *fraction-32*))
  (#\e "clamp(fraction32 - fraction32, fraction32)"
   (stopped (- first-long second-long) *fraction-32*))
  (#\f "clamp(fixed32 + fixed32, fixed32)" (stopped (+ left right) *fixed-32*))
  (#\g "clamp(fixed32 - fixed32, fixed32)" (stopped (- left right) *fixed-32*))
  (#\h "clamp(0 - fraction16, fraction16)" (stopped (- one) *fraction-16*))
  (#\i "clamp(fixed32 + i32, fixed32)" (stopped (+ left number) *fixed-32*))
  (#\j "fraction16 < fraction16" (truth (< one two)))
  (#\k "fixed32 < fraction32" (truth (< left first-long)))
  (#\l "fixed32 == fraction16" (truth (= left one)))
  (#\m "fixed32 <= i32" (truth (<= left number)))
  (#\n "clamp(fraction16 * fraction16, fraction16)" (stopped (* one two) *fraction-16*))
  (#\o "clamp(fraction32 * fraction32, fraction32)"
   (stopped (* first-long second-long) *fraction-32*))
  (#\p "clamp(fraction32 * fraction32, fraction16)"
   (stopped (* first-long second-long) *fraction-16*))
  (#\q "clamp(fraction32, fraction16)" (stopped first-long *fraction-16*))
  (#\r "clamp(fixed32 * fixed32, fixed32)" (stopped (* left right) *fixed-32*))
  (#\s "clamp(fixed32 * fraction32, fixed32)" (stopped (* left second-long) *fixed-32*))
  (#\t "clamp(fixed32 * fraction16, fraction16)" (stopped (* left two) *fraction-16*))
  (#\u "clamp(fixed32, fraction32)" (stopped left *fraction-32*))
  (#\v "clamp(fraction32, fixed32)" (stopped first-long *fixed-32*))
  (#\w "clamp(fixed32, i32)" (stopped left *whole-32*))
  (#\x "fixed32 as i32" (stopped left *whole-32*))
  (#\y "clamp(fraction32, i32)" (stopped first-long *whole-32*))
  (#\A "sum of 4 fraction16 as fixed32" (stopped (+ (* 3 one) two) *fixed-32*))
  (#\B "clamp(sum of 4 fraction16 / 4, fraction16)"
   (divided (+ (* 3 one) two) 4 15 *fraction-16*))
  (#\C "clamp(fixed32 / i32, fixed32)" (divided left number 16 *fixed-32*))
  (#\D "clamp(fixed32 / fixed32, fixed32)" (divided left right 16 *fixed-32*))
  (#\E "clamp(fraction16 / fraction16, fixed32)" (divided one two 15 *fixed-32*))
  (#\F "clamp(fixed32 / fraction16, fixed32)" (divided left two 16 *fixed-32*))
  (#\G "clamp(fixed32 % fixed32, fixed32)" (stopped (rem left right) *fixed-32*))
  (#\H "clamp(fraction32 / fraction16, fraction32)" (divided first-long two 31 *fraction-32*))
  (#\0 "fraction16 +% fraction16" (wrapped (+ one two) *fraction-16*))
  (#\1 "fraction16 -% fraction16" (wrapped (- one two) *fraction-16*))
  (#\2 "fraction16 *% fraction16" (wrapped (* one two) *fraction-16*))
  (#\3 "fraction16 +| fraction16" (stopped (+ one two) *fraction-16*))
  (#\4 "fraction16 -| fraction16" (stopped (- one two) *fraction-16*))
  (#\5 "fraction16 *| fraction16" (stopped (* one two) *fraction-16*))
  (#\6 "fraction32 +% fraction32" (wrapped (+ first-long second-long) *fraction-32*))
  (#\7 "fraction32 *% fraction32" (wrapped (* first-long second-long) *fraction-32*))
  (#\8 "fraction32 *| fraction32" (stopped (* first-long second-long) *fraction-32*))
  (#\9 "fixed32 +% fixed32" (wrapped (+ left right) *fixed-32*))
  (#\: "fixed32 +| fixed32" (stopped (+ left right) *fixed-32*))
  (#\; "fixed32 -| fixed32" (stopped (- left right) *fixed-32*))
  (#\< "fixed32 *% fixed32" (wrapped (* left right) *fixed-32*))
  (#\= "fixed32 *| fixed32" (stopped (* left right) *fixed-32*)))

(defun fixed-jobs ()
  *jobs*)

(defun fixed-result (job one two)
  "The number that the program must write for both words, with its sign."
  (funcall (fixed-job-work job) (read-operands one two)))
