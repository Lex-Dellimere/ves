;;;; The health tests of SP 800-90B section 4.4 for a false alarm once in 2^40 samples.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :roots (merge-pathnames "roots.lisp" *load-truename*))

(defpackage :noise-limits
  (:use :cl :octets :roots)
  (:export #:find-limits-of-bits #:find-limits-of-words #:list-healthy
           #:limits-most-in-a-row #:limits-most-in-a-window))

(in-package :noise-limits)

(defconstant +rare+ 40)

(defconstant +start-up+ 1024
  "The samples that a source has to give before its noise counts.")

(defconstant +precision+ 240
  "The bits behind the point in the sums of small chances.")

(defstruct limits
  window most-in-a-row most-in-a-window)

(defun find-most-in-a-row (entropy)
  "Section 4.4.1."
  (1+ (ceiling +rare+ entropy)))

(defun find-chance (entropy)
  "2 to the power of minus entropy, which is a ratio, as a ratio with +precision+ bits."
  (let ((degree (denominator entropy)))
    (/ (find-root (ash 1 (- (* degree +precision+) (numerator entropy))) degree)
       (ash 1 +precision+))))

(defun round-ratio (ratio)
  "Cuts a ratio to a size that stays quick to work with."
  (/ (round (* ratio (ash 1 (* 4 +precision+)))) (ash 1 (* 4 +precision+))))

(defun list-powers (base count)
  "The powers of base from 0 to count."
  (loop repeat (1+ count)
        for power = 1 then (round-ratio (* power base))
        collect power))

(defun find-most-in-a-window (size entropy)
  "Section 4.4.2: the smallest count that is rare enough."
  (loop with chance = (find-chance entropy)
        with powers = (coerce (list-powers chance size) 'vector)
        with others = (coerce (list-powers (- 1 chance) size) 'vector)
        for count from size downto 0
        for ways = 1 then (/ (* ways (1+ count)) (- size count))
        sum (* ways (aref powers count) (aref others (- size count))) into share
        when (> share (expt 2 (- +rare+)))
          return (1+ count)))

(defvar *found-limits* (make-hash-table :test 'equal :synchronized t)
  "Each limit takes a good part of a second to work out.")

(defun find-limits (window entropy)
  (let ((key (list window entropy)))
    (or (gethash key *found-limits*)
        (setf (gethash key *found-limits*)
              (make-limits :window window
                           :most-in-a-row (find-most-in-a-row entropy)
                           :most-in-a-window (find-most-in-a-window window entropy))))))

(defun find-limits-of-bits (tenths)
  "The limits for samples of one bit with so many tenths of a bit of entropy."
  (find-limits 1024 (/ tenths 10)))

(defun find-limits-of-words (bits)
  "The limits for samples of one byte with so many bits of entropy."
  (find-limits 512 bits))

(defun list-healthy (samples limits)
  "Tells for each sample whether the noise up to it may be used."
  (loop with is-broken = nil
        with row = 0
        with count = 0
        with first = 0
        for last = 0 then sample
        for sample across samples
        for place from 0
        do (setf row (if (= sample last) (1+ row) 1))
           (cond ((zerop (mod place (limits-window limits)))
                  (setf first sample)
                  (setf count 1))
                 ((= sample first) (incf count)))
           (when (or (>= row (limits-most-in-a-row limits))
                     (>= count (limits-most-in-a-window limits)))
             (setf is-broken t))
        collect (and (>= (1+ place) +start-up+) (not is-broken))))

(provide :noise-limits)
