;;;; The generator MT19937, with seeds as Python takes them.

(defpackage :ves-base/mersenne-twister
  (:use :cl :ves-base/buckets :ves-base/sha-512 :ves-base/texts)
  (:export #:chance #:make-chance #:draw-word))

(in-package :ves-base/mersenne-twister)

(defconstant word-count 624)
(defconstant middle 397)

(deftype word () '(unsigned-byte 32))

(deftype word-list () '(simple-array (unsigned-byte 32) (624)))

(defstruct (chance (:constructor make-raw-chance))
  (words (make-array word-count :element-type 'word) :type word-list)
  (place word-count :type (integer 0 624)))

(defun cut-word (number)
  (ldb (byte 32 0) number))

(defun mix-neighbour (words index factor)
  (let ((before (aref words (1- index))))
    (cut-word (* (logxor before (ash before -30)) factor))))

(defun fill-words (words number)
  (setf (aref words 0) number)

  (loop for index from 1 below word-count
        do (setf (aref words index) (cut-word (+ (mix-neighbour words index 1812433253) index)))))

(defun step-place (words place)
  "The place after this one. Behind the last word stands the second, and the first gets the last."
  (cond ((< (1+ place) word-count) (1+ place))
        (t (setf (aref words 0) (aref words (1- word-count)))
           1)))

(defun mix-key-in (words key)
  (let ((place 1))
    (loop repeat (max word-count (length key))
          for index = 0 then (mod (1+ index) (length key))
          for mixed = (logxor (aref words place) (mix-neighbour words place 1664525))
          do (setf (aref words place) (cut-word (+ mixed (aref key index) index)))
             (setf place (step-place words place)))

    (loop repeat (1- word-count)
          for mixed = (logxor (aref words place) (mix-neighbour words place 1566083941))
          do (setf (aref words place) (cut-word (- mixed place)))
             (setf place (step-place words place)))

    (setf (aref words 0) #x80000000)))

(defun split-number (number)
  "Its words of 32 bits, the lowest first."
  (coerce (loop for shift from 0 below (max 1 (integer-length number)) by 32
                collect (ldb (byte 32 shift) number))
          'vector))

(defun join-bytes-big (bytes)
  (reduce (lambda (number byte) (logior (ash number 8) byte)) bytes :initial-value 0))

(defun find-seed-number (seed)
  (etypecase seed
    (integer (abs seed))
    (string (let ((bytes (encode-text seed)))
              (join-bytes-big (concatenate 'bytes bytes (compute-sha-512 bytes)))))))

(defun make-chance (seed)
  "Random(seed). The seed is a whole number or a text."
  (let* ((chance (make-raw-chance))
         (words (chance-words chance)))
    (fill-words words 19650218)
    (mix-key-in words (split-number (find-seed-number seed)))

    chance))

(defun renew-words (words)
  (declare (type word-list words))

  (dotimes (index word-count)
    (let* ((next (aref words (mod (1+ index) word-count)))
           (joined (logior (logand (aref words index) #x80000000) (logand next #x7FFFFFFF)))
           (other (aref words (mod (+ index middle) word-count))))
      (setf (aref words index)
            (logxor other (ash joined -1) (if (oddp joined) #x9908B0DF 0))))))

(defun draw-word (chance)
  (when (= (chance-place chance) word-count)
    (renew-words (chance-words chance))
    (setf (chance-place chance) 0))

  (let ((word (aref (chance-words chance) (chance-place chance))))
    (declare (type word word))

    (incf (chance-place chance))
    (setf word (logxor word (ash word -11)))
    (setf word (logxor word (logand (ash word 7) #x9D2C5680)))
    (setf word (logxor word (logand (ash word 15) #xEFC60000)))

    (logxor word (ash word -18))))
