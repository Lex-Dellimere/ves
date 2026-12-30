;;;; What ranges, conversions and programs with f32 and f64 must give, worked out exactly.

(defpackage :native-exact
  (:use :common-lisp :formats :exact)
  (:export #:is-word-operation #:is-step-operation #:native-result #:native-takes #:nearest-result
           #:range-result))

(in-package :native-exact)

(defstruct step-type
  scale
  is-signed
  bits)

(defun find-ends (is-signed bits)
  "The lowest and the highest whole number of a type."
  (if is-signed
      (values (- (ash 1 (1- bits))) (1- (ash 1 (1- bits))))
      (values 0 (1- (ash 1 bits)))))

(defun list-corners (operation low high least most)
  (loop for one in (list low high)
        append (loop for two in (list least most)
                     collect (funcall operation one two))))

(defun spread-range (operation low high least most)
  "The exact ends of an operation on two ranges, or nil when the second one holds zero."
  (ecase operation
    (#\1 (list (+ low least) (+ high most)))
    (#\2 (list (- low most) (- high least)))
    (#\3 (let ((corners (list-corners #'* low high least most)))
           (list (reduce #'min corners) (reduce #'max corners))))
    (#\4 (unless (<= least 0 most)
           (let ((corners (list-corners #'/ low high least most)))
             (list (reduce #'min corners) (reduce #'max corners)))))))

(defun range-result (operation words form)
  "The two ends of an operation on two ranges, each rounded away from the middle."
  (let ((ends (apply #'spread-range
                     operation
                     (mapcar (lambda (word) (exact-value word form)) words))))
    (if ends
        (values (drop-zero-sign (round-to-bits (first ends) form :down) form)
                (drop-zero-sign (round-to-bits (second ends) form :up) form))
        (values (bits-infinity t form) (bits-infinity nil form)))))

(defun drop-zero-sign (bits form)
  (if (is-zero bits form)
      0
      bits))

(defun nearest-whole (one form is-signed bits)
  "The nearest whole number as BITS bits, or nil when it doesn't fit."
  (when (is-number one form)
    (let ((whole (round-to-whole (exact-value one form) :nearest)))
      (multiple-value-bind (low high) (find-ends is-signed bits)
        (when (<= low whole high)
          (ldb (byte bits 0) whole))))))

(defun nearest-result (operation one size)
  "The word of a conversion for numbers known to fit, or nil when this one doesn't."
  (ecase operation
    (#\j (round-to-bits (signed-word one) (format-of-size 4) :nearest))
    (#\k (round-to-bits one (format-of-size 4) :nearest))
    (#\g (nearest-whole one (format-of-size 4) t 64))
    (#\h (nearest-whole one (format-of-size 4) nil 64))
    (#\p (nearest-whole one (format-of-size size) t (* 8 size)))
    (#\v (nearest-whole one (format-of-size size) nil (* 8 size)))))

(defun make-types (rows)
  (loop for (operation scale is-signed bits) in rows
        collect (cons operation (make-step-type :scale scale :is-signed is-signed :bits bits))))

(defparameter *types-from-float*
  (make-types '((#\x 0 nil 64) (#\y 0 t 64) (#\X 0 nil 32) (#\Y 0 t 32) (#\B 0 nil 8)
                (#\C 0 t 8) (#\D 15 t 16) (#\E 31 t 32) (#\F 16 t 32))))

(defparameter *types-to-float*
  (make-types '((#\u 0 nil 64) (#\i 0 t 64) (#\U 0 nil 32) (#\I 0 t 32) (#\J 0 t 16)
                (#\K 31 t 32) (#\L 16 t 32))))

(defparameter *orders*
  (list (cons #\l #'<) (cons #\t #'<=) (cons #\e #'=) (cons #\g #'>) (cons #\h #'>=)
        (cons #\k #'/=) (cons #\w #'=)))

(defun find-entry (operation table)
  (cdr (assoc operation table)))

(defun is-word-operation (operation)
  "Whether the operation starts from a whole number or a fixed point number."
  (and (find-entry operation *types-to-float*) t))

(defun is-step-operation (operation)
  "Whether the operation ends in a whole number or a fixed point number."
  (and (find-entry operation *types-from-float*) t))

(defun native-takes (operation one two form)
  "Whether the program can run a case. It faults on an operand that is no number."
  (or (is-word-operation operation)
      (and (is-number one form)
           (is-number two form)
           (not (and (char= operation #\d) (is-zero two form)))
           (not (and (char= operation #\q) (minusp (exact-value one form)))))))

(defun stop-at-largest (bits form)
  (if (is-infinity bits form)
      (1- bits)
      bits))

(defun convert-to-type (one form kind)
  "The nearest step of a type as 64 bits, stopped at the ends of the type."
  (multiple-value-bind (low high) (find-ends (step-type-is-signed kind) (step-type-bits kind))
    (let ((whole (round-to-whole (* (exact-value one form) (expt 2 (step-type-scale kind)))
                                 :nearest)))
      (ldb (byte 64 0) (max low (min high whole))))))

(defun convert-from-type (one form kind)
  (let* ((bits (step-type-bits kind))
         (word (ldb (byte bits 0) one))
         (whole (if (and (step-type-is-signed kind) (logbitp (1- bits) word))
                    (- word (ash 1 bits))
                    word)))
    (round-to-bits (/ whole (expt 2 (step-type-scale kind))) form :nearest)))

(defun compare-values (operation one two form)
  (if (funcall (find-entry operation *orders*) (exact-value one form) (exact-value two form))
      1
      0))

(defun native-result (operation one two form)
  "The word that a program with f32 and f64 gives when each result is clamped to its type."
  (cond ((find operation "asmdq")
         (stop-at-largest (exact-result operation one two form :nearest) form))
        ((char= operation #\n) (logxor one (format-sign form)))
        ((char= operation #\z)
         (stop-at-largest (resize-float one form :nearest) (other-format form)))
        ((find-entry operation *orders*) (compare-values operation one two form))
        ((is-step-operation operation)
         (convert-to-type one form (find-entry operation *types-from-float*)))
        (t (convert-from-type one form (find-entry operation *types-to-float*)))))
