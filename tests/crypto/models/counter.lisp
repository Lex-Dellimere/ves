;;;; Numbers that go on above the stored limit after a reset, as RFC 8613 appendix B.1.1 asks.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))

(defpackage :counter
  (:use :cl :octets)
  (:export #:counter #:make-counter #:run-events #:+last+))

(in-package :counter)

(defconstant +last+ (1- (expt 2 64)))

(defparameter *refused* (encode-text "-"))

(defstruct (counter (:constructor make-counter (stored step largest-jump
                                                &aux (following stored) (limit stored))))
  "following is the next number, those below limit are free, and stored is what the flash holds."
  stored step largest-jump following limit (is-writable t))

(defun restart-counter (counter)
  (setf (counter-following counter) (counter-stored counter))
  (setf (counter-limit counter) (counter-stored counter)))

(defun store-limit (counter limit)
  "Whether the flash holds the limit after it."
  (when (counter-is-writable counter)
    (setf (counter-stored counter) limit))

  (= (counter-stored counter) limit))

(defun raise-limit (counter above)
  "Whether a further step of numbers after the given one could be stored."
  (let ((limit (min (+ above (counter-step counter)) +last+)))
    (when (store-limit counter limit)
      (setf (counter-limit counter) limit))))

(defun give-number (counter number)
  (setf (counter-following counter) (1+ number))

  (join-octets (write-wide number) #(1)))

(defun take-next-from (counter least)
  (let ((number (max least (counter-following counter))))
    (cond ((> (- number (counter-following counter)) (counter-largest-jump counter)) *refused*)
          ((< number (counter-limit counter)) (give-number counter number))
          ((= number +last+) *refused*)
          ((raise-limit counter number) (give-number counter number))
          (t *refused*))))

(defun take-prepared (counter)
  (if (< (counter-following counter) (counter-limit counter))
      (give-number counter (counter-following counter))
      *refused*))

(defun has-enough (counter)
  (> (- (counter-limit counter) (counter-following counter)) (floor (counter-step counter) 2)))

(defun can-rise (counter)
  (> (min (+ (counter-following counter) (counter-step counter)) +last+) (counter-limit counter)))

(defun prepare-numbers (counter)
  "Whether numbers are ready."
  (or (has-enough counter)
      (and (can-rise counter) (raise-limit counter (counter-following counter)))))

(defun run-events (counter events clock)
  "The answers to take_next_from (n), take_prepared (q), prepare (p) and a reset (r). The flash
breaks (b) and works again (g). clock holds the least number for each event."
  (let ((answers '()))
    (loop for event in events
          for least in clock
          do (ecase event
               (#\n (push (take-next-from counter least) answers))
               (#\q (push (take-prepared counter) answers))
               (#\p (push (octets (if (prepare-numbers counter) 1 0)) answers))
               (#\r (restart-counter counter))
               (#\b (setf (counter-is-writable counter) nil))
               (#\g (setf (counter-is-writable counter) t))))

    (join-list (reverse answers))))

(provide :counter)
