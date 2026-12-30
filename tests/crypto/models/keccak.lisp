;;;; Keccak-p[1600, 24], its sponge and cSHAKE128, written from FIPS 202 and SP 800-185.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))

(defpackage :keccak
  (:use :cl :octets)
  (:export #:permute #:make-states #:compute-cshake-128))

(in-package :keccak)

(deftype lane () '(unsigned-byte 64))
(deftype state () '(simple-array lane (25)))

(defun make-state ()
  (make-array 25 :element-type 'lane :initial-element 0))

(defun step-register (register)
  (logxor (ash register 1) (if (logtest register #x80) #x171 0)))

(defun make-round-constants ()
  "The round constants, from the bits of the shift register in FIPS 202, algorithm 5."
  (let ((register 1))
    (loop repeat 24
          collect (loop for power from 0 below 7
                        sum (ash (logand register 1) (1- (ash 1 power)))
                        do (setf register (step-register register))))))

(defparameter *round-constants* (make-round-constants))

(declaim (inline find-place turn-left))

(defun find-place (column row)
  (+ (mod column 5) (* 5 (mod row 5))))

(defun turn-left (lane count)
  (declare (type lane lane)
           (type (mod 64) count))
  (logior (ldb (byte 64 0) (ash lane count)) (ash lane (- count 64))))

(defun add-column-sums (state)
  "Theta of FIPS 202, section 3.2.1."
  (declare (type state state))

  (let ((sums (make-array 5 :element-type 'lane :initial-element 0)))
    (dotimes (place 25)
      (setf (aref sums (mod place 5)) (logxor (aref sums (mod place 5)) (aref state place))))

    (dotimes (place 25)
      (let ((left (aref sums (mod (+ place 4) 5)))
            (right (aref sums (mod (1+ place) 5))))
        (setf (aref state place) (logxor (aref state place) left (turn-left right 1)))))))

(defun move-lanes (state)
  "Rho and pi of FIPS 202, sections 3.2.2 and 3.2.3."
  (declare (type state state))

  (let ((moved (make-state))
        (column 1)
        (row 0))
    (declare (type (mod 5) column row))
    (setf (aref moved 0) (aref state 0))

    (dotimes (step 24 moved)
      (let ((next-row (mod (+ (* 2 column) (* 3 row)) 5))
            (distance (mod (/ (* (+ step 1) (+ step 2)) 2) 64)))
        (setf (aref moved (find-place row next-row))
              (turn-left (aref state (find-place column row)) distance))
        (setf column row)
        (setf row next-row)))))

(defun choose-bits (moved)
  "Chi of FIPS 202, section 3.2.4."
  (declare (type state moved))

  (let ((chosen (make-state)))
    (dotimes (row 5 chosen)
      (dotimes (column 5)
        (let ((next (aref moved (find-place (+ column 1) row)))
              (after-next (aref moved (find-place (+ column 2) row))))
          (setf (aref chosen (find-place column row))
                (logxor (aref moved (find-place column row)) (logandc1 next after-next))))))))

(defun permute (state)
  "25 lanes in, 25 lanes out. Lane x + 5y stands at column x and row y."
  (let ((state (copy-seq state)))
    (dolist (constant *round-constants* state)
      (add-column-sums state)
      (setf state (choose-bits (move-lanes state)))
      (setf (aref state 0) (logxor (aref state 0) constant)))))

(defun pad-message (message rate ending)
  (let* ((size (* rate (ceiling (1+ (length message)) rate)))
         (padded (make-octets size)))
    (replace padded message)
    (setf (aref padded (length message)) ending)
    (setf (aref padded (1- size)) (logior (aref padded (1- size)) #x80))
    padded))

(defun add-block (state block)
  (let ((state (copy-seq state)))
    (loop for lane in (split-octets block 8)
          for place from 0
          do (setf (aref state place) (logxor (aref state place) (read-little lane))))

    state))

(defun write-lanes (state size)
  (join-list (loop for place from 0 below (/ size 8)
                   collect (write-little (aref state place) 8))))

(defun squeeze (state rate size)
  "The output of the given size, and the states that came up on the way."
  (loop for made = (write-lanes state rate) then (join-octets made (write-lanes state rate))
        until (>= (length made) size)
        do (setf state (permute state))
        collect state into seen
        finally (return (values (subseq made 0 size) seen))))

(defun make-states (message rate ending &optional (size 0))
  "The state after each permutation in a list, then the output of the given size."
  (let* ((state (make-state))
         (absorbed (loop for block in (split-octets (pad-message message rate ending) rate)
                         do (setf state (permute (add-block state block)))
                         collect state)))
    (multiple-value-bind (output squeezed) (squeeze state rate size)
      (values (append absorbed squeezed) output))))

(defun encode-left (number)
  (let ((size (max 1 (ceiling (integer-length number) 8))))
    (join-octets (write-little size 1) (write-big number size))))

(defun encode-string (octets)
  (join-octets (encode-left (* 8 (length octets))) octets))

(defun fill-block (octets rate)
  (join-octets octets (make-octets (mod (- (length octets)) rate))))

(defun compute-cshake-128 (message size name customization)
  (let ((is-plain (and (zerop (length name)) (zerop (length customization))))
        (front (join-octets (encode-left 168) (encode-string name) (encode-string customization))))
    (nth-value 1 (if is-plain
                     (make-states message 168 #x1F size)
                     (make-states (join-octets (fill-block front 168) message) 168 #x04 size)))))

(provide :keccak)
