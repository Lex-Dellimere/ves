;;;; Estimates how much chance lies in bits, after NIST SP 800-90B.

(defpackage :entropy
  (:use :cl)
  (:export #:bits #:unpack-bits #:count-ones #:estimate-most-common #:estimate-markov
           #:find-echo #:find-chance-of))

(in-package :entropy)

(deftype bits () '(simple-array bit (*)))

(defconstant +word-size+ 32)

(defconstant +sure+ 2.576d0
  "The bound of a share holds in 99 of 100 cases.")

(defconstant +path-length+ 128
  "Section 6.3.3 looks at the likeliest path of so many bits.")

(defun unpack-bits (words)
  "The bits in the order in which the unit took them, the lowest of a word first."
  (declare (type (simple-array (unsigned-byte 32) (*)) words)
           (optimize speed))

  (let ((bits (make-array (* +word-size+ (length words)) :element-type 'bit)))
    (dotimes (index (length words) bits)
      (dotimes (place +word-size+)
        (setf (aref bits (+ (* index +word-size+) place))
              (ldb (byte 1 place) (aref words index)))))))

(defun count-ones (bits)
  (count 1 (the bits bits)))

(defun measure-chance (chance)
  "The bits of entropy in something with this chance."
  (if (plusp chance)
      (- 0d0 (log chance 2d0))
      sb-ext:double-float-positive-infinity))

(defun divide (count total)
  (coerce (/ count (max total 1)) 'double-float))

(defun estimate-most-common (bits)
  "The entropy of a bit by the most common value, section 6.3.1."
  (let* ((count (length bits))
         (ones (count-ones bits))
         (share (divide (max ones (- count ones)) count))
         (doubt (* +sure+ (sqrt (/ (* share (- 1 share)) (1- count))))))
    (measure-chance (min 1d0 (+ share doubt)))))

(defun count-pairs (bits)
  "How often each bit follows each other one, in the order 00, 01, 10 and 11."
  (declare (type bits bits)
           (optimize speed))

  (let ((counts (make-array 4 :element-type 'fixnum :initial-element 0)))
    (loop for index of-type fixnum from 1 below (length bits)
          do (incf (aref counts (+ (* 2 (aref bits (1- index))) (aref bits index)))))

    counts))

(defun measure-step (pairs one two)
  "The entropy of a step from one bit to another."
  (let ((count (aref pairs (+ (* 2 one) two)))
        (total (+ (aref pairs (* 2 one)) (aref pairs (1+ (* 2 one))))))
    (measure-chance (divide count total))))

(defun list-paths (begin first pairs)
  "The entropy of the paths that stay at the first bit, that change with each step and that change
once."
  (let ((other (- 1 first)))
    (list (+ begin (* 127 (measure-step pairs first first)))
          (+ begin (* 64 (measure-step pairs first other)) (* 63 (measure-step pairs other first)))
          (+ begin (measure-step pairs first other) (* 126 (measure-step pairs other other))))))

(defun estimate-markov (bits)
  "The entropy of a bit when it may depend on the one before, section 6.3.3."
  (let* ((count (length bits))
         (ones (count-ones bits))
         (pairs (count-pairs bits))
         (paths (append (list-paths (measure-chance (divide (- count ones) count)) 0 pairs)
                        (list-paths (measure-chance (divide ones count)) 1 pairs))))
    (min 1d0 (/ (reduce #'min paths) +path-length+))))

(defun count-changes (bits distance)
  "How many bits differ from the one so many places on."
  (declare (type bits bits)
           (type (integer 1 1000) distance)
           (optimize speed))

  (loop for index of-type fixnum from distance below (length bits)
        count (/= (aref bits index) (aref bits (- index distance)))))

(defun find-echo (bits &optional (most 64))
  "The distance at which bits resemble each other most, and how much, from 0 to 1."
  (loop with best-distance = 0
        with best = 0
        for distance from 1 to most
        for likeness = (abs (- 1 (/ (* 2 (count-changes bits distance))
                                    (- (length bits) distance))))
        when (> likeness best)
          do (setf best likeness)
             (setf best-distance distance)
        finally (return (values best-distance (coerce best 'double-float)))))

(defun sum-logarithms (first last)
  "The logarithm of the product of all whole numbers from first to last."
  (loop for number from first to last
        sum (log (coerce number 'double-float))))

(defun measure-ways (count chosen)
  "The logarithm of how many ways there are to choose some of count things."
  (- (sum-logarithms (1+ (- count chosen)) count)
     (sum-logarithms 1 chosen)))

(defun find-chance-of (count share least)
  "The chance that at least so many of count events happen when each has this share."
  (if (>= share 1)
      1d0
      (loop for number from least to count
            sum (exp (+ (measure-ways count number)
                        (* number (log share))
                        (* (- count number) (log (- 1 share))))))))

(provide :entropy)
