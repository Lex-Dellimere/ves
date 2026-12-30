;;;; SHA-512 of FIPS 180-4, which turns a text into a seed.

(defpackage :ves-base/sha-512
  (:use :cl :ves-base/buckets)
  (:export #:compute-sha-512))

(in-package :ves-base/sha-512)

(deftype word () '(unsigned-byte 64))

(deftype words () '(simple-array (unsigned-byte 64) (*)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun list-primes (count)
    (loop with primes = nil
          for number from 2
          while (< (length primes) count)
          do (when (notany (lambda (prime) (zerop (mod number prime))) primes)
               (setf primes (append primes (list number))))
          finally (return primes)))

  (defun find-root (number degree)
    "The whole part of the root, found bit by bit."
    (loop with root = 0
          for place downfrom (ceiling (integer-length number) degree) to 0
          do (let ((larger (logior root (ash 1 place))))
               (when (<= (expt larger degree) number)
                 (setf root larger)))
          finally (return root)))

  (defun list-root-words (count degree)
    "The first 64 bits behind the point of the roots of the first primes."
    (loop for prime in (list-primes count)
          collect (ldb (byte 64 0) (find-root (ash prime (* 64 degree)) degree)))))

(declaim (type words *first-state* *round-words*))

(defparameter *first-state* (coerce '#.(list-root-words 8 2) 'words))

(defparameter *round-words* (coerce '#.(list-root-words 80 3) 'words))

(defun rotate-right (word count)
  (declare (type word word)
           (type (integer 1 63) count))

  (logior (ash word (- count)) (ldb (byte 64 0) (ash word (- 64 count)))))

(defun read-big (bytes start size)
  (loop with number = 0
        for place from start below (+ start size)
        do (setf number (logior (ash number 8) (aref bytes place)))
        finally (return number)))

(defun write-big (number bytes start size)
  (dotimes (index size)
    (setf (aref bytes (+ start index)) (ldb (byte 8 (* 8 (- size index 1))) number))))

(defun pad-message (message)
  "The message, a one bit, zeros and the count of bits, in whole blocks of 128 bytes."
  (let* ((size (length message))
         (padded (make-bytes (* 128 (ceiling (+ size 17) 128)))))
    (replace padded message)
    (setf (aref padded size) #x80)
    (write-big (* 8 size) padded (- (length padded) 16) 16)

    padded))

(defun spread-block (message start)
  "The 80 words of the rounds, made from the 16 of the block."
  (let ((schedule (make-array 80 :element-type 'word)))
    (dotimes (index 16)
      (setf (aref schedule index) (read-big message (+ start (* 8 index)) 8)))

    (loop for index from 16 below 80
          for early = (aref schedule (- index 15))
          for late = (aref schedule (- index 2))
          do (setf (aref schedule index)
                   (ldb (byte 64 0)
                        (+ (aref schedule (- index 16))
                           (logxor (rotate-right early 1) (rotate-right early 8) (ash early -7))
                           (aref schedule (- index 7))
                           (logxor (rotate-right late 19) (rotate-right late 61) (ash late -6))))))

    schedule))

(defun do-round (working round-word schedule-word)
  "The eight working words move on by one place, and the first and the fifth get a sum."
  (flet ((at (index)
           (aref working index)))
    (let* ((choice (logxor (logand (at 4) (at 5)) (logandc1 (at 4) (at 6))))
           (late-mix (logxor (rotate-right (at 4) 14)
                             (rotate-right (at 4) 18)
                             (rotate-right (at 4) 41)))
           (late-sum (+ (at 7) late-mix choice round-word schedule-word))
           (majority (logxor (logand (at 0) (at 1)) (logand (at 0) (at 2)) (logand (at 1) (at 2))))
           (early-mix (logxor (rotate-right (at 0) 28)
                              (rotate-right (at 0) 34)
                              (rotate-right (at 0) 39))))
      (replace working working :start1 1 :end2 7)
      (setf (aref working 4) (ldb (byte 64 0) (+ (at 4) late-sum)))
      (setf (aref working 0) (ldb (byte 64 0) (+ late-sum early-mix majority))))))

(defun mix-block (state schedule)
  "Adds the outcome of the 80 rounds to the state."
  (let ((working (copy-seq state)))
    (dotimes (index 80)
      (do-round working (aref *round-words* index) (aref schedule index)))

    (map-into state (lambda (old new) (ldb (byte 64 0) (+ old new))) state working)))

(defun compute-sha-512 (message)
  "The digest of the bytes, as 64 bytes."
  (let ((padded (pad-message message))
        (state (copy-seq *first-state*))
        (digest (make-bytes 64)))
    (loop for start from 0 below (length padded) by 128
          do (mix-block state (spread-block padded start)))

    (dotimes (index 8)
      (write-big (aref state index) digest (* 8 index) 8))

    digest))
