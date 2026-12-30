;;;; The expanded key of AES, written from FIPS 197, and the form in which the library holds it.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))

(defpackage :aes
  (:use :cl :octets)
  (:export #:expand-key #:slice-round-keys))

(in-package :aes)

(defconstant +polynomial+ #x11B)
(defconstant +affine-constant+ #x63)

(defun double-octet (octet)
  (let ((doubled (ash octet 1)))
    (if (logbitp 8 doubled)
        (logxor doubled +polynomial+)
        doubled)))

(defun multiply-octets (one two)
  (let ((product 0))
    (dotimes (bit 8 product)
      (when (logbitp bit two)
        (setf product (logxor product one)))

      (setf one (double-octet one)))))

(defun invert-octet (octet)
  "The inverse of 0 is 0."
  (or (loop for other below 256
            when (= 1 (multiply-octets octet other))
              return other)
      0))

(defun substitute-octet (octet)
  "Section 5.1.1: the inverse, then the affine map."
  (let* ((inverse (invert-octet octet))
         (twice (logior inverse (ash inverse 8)))
         (turned (loop for count in '(0 4 5 6 7)
                       collect (ldb (byte 8 count) twice))))
    (logxor +affine-constant+ (reduce #'logxor turned))))

(defparameter *box*
  (coerce (loop for octet below 256
                collect (substitute-octet octet))
          'octets))

(defun substitute-word (word)
  (map 'octets (lambda (octet) (aref *box* octet)) word))

(defun turn-word (word)
  (join-octets (subseq word 1) (subseq word 0 1)))

(defun expand-key (key)
  "The words of all round keys, 4 bytes each, from section 5.2."
  (let* ((size (floor (length key) 4))
         (words (split-octets key 4))
         (last (car (last words)))
         (made (reverse words))
         (constant 1))
    (loop for index from size below (+ (length key) 28)
          do (cond ((zerop (mod index size))
                    (setf last (xor-octets (substitute-word (turn-word last))
                                           (octets constant 0 0 0)))
                    (setf constant (double-octet constant)))
                   ((and (= size 8) (= (mod index size) 4))
                    (setf last (substitute-word last))))

             (setf last (xor-octets last (nth (1- size) made)))
             (push last made))

    (reverse made)))

(defun slice-pair (round-key turn constant pair)
  "Two of the eight planes of bits in one word. Each row is turned as ShiftRows would turn it."
  (let ((word 0))
    (dotimes (row 4 word)
      (dotimes (place 8)
        (let* ((column (mod (- place (* turn row)) 4))
               (octet (logxor (aref (elt round-key column) row) constant))
               (bit (ldb (byte 1 (+ (* 2 pair) (floor place 4))) octet)))
          (setf word (logior word (ash bit (+ (- 24 (* 8 row)) place)))))))))

(defun slice-round-keys (words)
  "Four numbers of 32 bits for each round key. All but the first take in the affine constant."
  (loop for round from 0 below (floor (length words) 4)
        for round-key = (subseq words (* 4 round) (* 4 (1+ round)))
        for constant = (if (zerop round) 0 +affine-constant+)
        append (loop for pair below 4
                     collect (slice-pair round-key round constant pair))))

(provide :aes)
