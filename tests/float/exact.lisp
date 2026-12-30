;;;; The operations on floats worked out with whole numbers and fractions, to test against.

(defpackage :exact
  (:use :common-lisp :formats)
  (:export #:exact-result #:resize-float #:signed-word))

(in-package :exact)

(defun add-floats (one two form rounding)
  (cond ((or (is-not-a-number one form) (is-not-a-number two form)) (not-a-number form))
        ((and (is-infinity one form) (is-infinity two form) (/= one two)) (not-a-number form))
        ((is-infinity one form) one)
        ((is-infinity two form) two)
        (t (let ((both-negative (and (has-sign one form) (has-sign two form)))
                 (differs (not (eq (has-sign one form) (has-sign two form)))))
             (round-to-bits (+ (exact-value one form) (exact-value two form))
                            form
                            rounding
                            :is-negative-zero (or both-negative
                                                  (and differs (eq rounding :down))))))))

(defun subtract-floats (one two form rounding)
  (add-floats one
              (if (is-not-a-number two form)
                  two
                  (logxor two (format-sign form)))
              form
              rounding))

(defun differ-in-sign (one two form)
  (has-sign (logxor one two) form))

(defun multiply-floats (one two form rounding)
  (let ((is-negative (differ-in-sign one two form)))
    (cond ((or (is-not-a-number one form) (is-not-a-number two form)) (not-a-number form))
          ((and (is-number one form) (is-number two form))
           (round-to-bits (* (exact-value one form) (exact-value two form))
                          form
                          rounding
                          :is-negative-zero is-negative))
          ((or (is-zero one form) (is-zero two form)) (not-a-number form))
          (t (bits-infinity is-negative form)))))

(defun divide-floats (one two form rounding)
  (let ((is-negative (differ-in-sign one two form)))
    (cond ((or (is-not-a-number one form) (is-not-a-number two form)) (not-a-number form))
          ((and (is-infinity one form) (is-infinity two form)) (not-a-number form))
          ((and (is-zero one form) (is-zero two form)) (not-a-number form))
          ((or (is-infinity one form) (is-zero two form)) (bits-infinity is-negative form))
          ((is-infinity two form) (if is-negative (format-sign form) 0))
          (t (round-to-bits (/ (exact-value one form) (exact-value two form))
                            form
                            rounding
                            :is-negative-zero is-negative)))))

(defparameter *root-bits* 2200
  "Bits below one of a root, more than any float has, so that a lost rest never makes a tie.")

(defun bracket-root (value)
  "The square root when it ends within *ROOT-BITS*, else a fraction between it and the next one."
  (let* ((scaled (floor (* value (expt 2 (* 2 *root-bits*)))))
         (root (isqrt scaled))
         (is-whole (= (* root root) scaled)))
    (/ (+ (* 2 root) (if is-whole 0 1))
       (expt 2 (1+ *root-bits*)))))

(defun find-square-root (one form rounding)
  (cond ((or (is-zero one form) (= one (format-infinity form))) one)
        ((or (is-not-a-number one form) (has-sign one form)) (not-a-number form))
        (t (round-to-bits (bracket-root (exact-value one form)) form rounding))))

(defun find-remainder (one two form)
  (cond ((not (is-number one form)) (not-a-number form))
        ((or (is-not-a-number two form) (is-zero two form)) (not-a-number form))
        ((is-infinity two form) one)
        (t (round-to-bits (rem (exact-value one form) (exact-value two form))
                          form
                          :nearest
                          :is-negative-zero (has-sign one form)))))

(defun order-of (bits form)
  "A whole number that stands in the same order as the float."
  (if (has-sign bits form)
      (- (size-bits bits form))
      (size-bits bits form)))

(defun compare-floats (one two form holds)
  (cond ((or (is-not-a-number one form) (is-not-a-number two form)) 0)
        ((funcall holds (order-of one form) (order-of two form)) 1)
        (t 0)))

(defun resize-float (one form rounding)
  (let ((other (other-format form)))
    (cond ((is-not-a-number one form) (not-a-number other))
          ((is-infinity one form) (bits-infinity (has-sign one form) other))
          (t (round-to-bits (exact-value one form)
                            other
                            rounding
                            :is-negative-zero (has-sign one form))))))

(defun signed-word (word)
  (if (logbitp 63 word)
      (- word (ash 1 64))
      word))

(defun convert-to-whole (one form rounding low high)
  "The whole number as 64 bits and 1, or 0 and 0 when it lies outside LOW to HIGH."
  (let ((whole (and (is-number one form)
                    (round-to-whole (exact-value one form) rounding))))
    (if (and whole (<= low whole high))
        (values (ldb (byte 64 0) whole) 1)
        (values 0 0))))

(defun convert-to-short (one form rounding)
  (multiple-value-bind (whole fits)
      (convert-to-whole one form rounding (- (ash 1 31)) (1- (ash 1 31)))
    (values (ldb (byte 32 0) whole) fits)))

(defun calculate-float (operation one two form rounding)
  (ecase operation
    (#\a (add-floats one two form rounding))
    (#\s (subtract-floats one two form rounding))
    (#\m (multiply-floats one two form rounding))
    (#\d (divide-floats one two form rounding))
    (#\q (find-square-root one form rounding))
    (#\r (find-remainder one two form))
    (#\l (compare-floats one two form #'<))
    (#\t (compare-floats one two form #'<=))
    (#\e (compare-floats one two form #'=))
    (#\n (logxor one (format-sign form)))
    (#\b (size-bits one form))
    (#\o (if (is-zero one form) 0 one))
    (#\z (resize-float one form rounding))
    (#\u (round-to-bits one form rounding))
    (#\i (round-to-bits (signed-word one) form rounding))
    (#\f (if (is-number one form) 1 0))
    (#\c (round-to-bits (/ one (expt 10 two)) form rounding))))

(defun exact-result (operation one two form rounding)
  "The two words that the test program writes for a case."
  (case operation
    (#\x (convert-to-whole one form rounding 0 (1- (ash 1 64))))
    (#\y (convert-to-whole one form rounding (- (ash 1 63)) (1- (ash 1 63))))
    (#\X (convert-to-whole one form rounding 0 (1- (ash 1 32))))
    (#\Y (convert-to-short one form rounding))
    (t (values (calculate-float operation one two form rounding) 0))))
