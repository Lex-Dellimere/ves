;;;; The message schedules and the states of SHA-256 and SHA-512, written from FIPS 180-4.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :roots (merge-pathnames "roots.lisp" *load-truename*))

(defpackage :sha-2
  (:use :cl :octets :roots)
  (:export #:*sha-256* #:*sha-512* #:shape-first-state #:mix-block #:make-states
           #:hash-first-block #:hash-with-size))

(in-package :sha-2)

(defstruct shape
  "What tells two hashes of the family apart. The last count of early and late is a shift, and all
the others are turns."
  word-bits early late first-turns fifth-turns first-state constants)

(defun cut-word (shape number)
  (ldb (byte (shape-word-bits shape) 0) number))

(defun turn-right (shape word count)
  (let ((upper (ash word (- (shape-word-bits shape) count))))
    (logior (ash word (- count)) (cut-word shape upper))))

(defun is-prime (number smaller)
  "smaller holds every prime below the number."
  (notany (lambda (prime) (zerop (mod number prime))) smaller))

(defun list-primes (count)
  (loop with found = '()
        for number from 2
        while (< (length found) count)
        do (when (is-prime number found)
             (push number found))
        finally (return (reverse found))))

(defun list-root-bits (count degree word-bits)
  "The first bits behind the point of the roots of so many primes."
  (loop for prime in (list-primes count)
        for root = (find-root (ash prime (* word-bits degree)) degree)
        collect (ldb (byte word-bits 0) root)))

(defparameter *sha-256*
  (make-shape :word-bits 32
              :early '(7 18 3)
              :late '(17 19 10)
              :first-turns '(2 13 22)
              :fifth-turns '(6 11 25)
              :first-state (list-root-bits 8 2 32)
              :constants (list-root-bits 64 3 32)))

(defparameter *sha-512*
  (make-shape :word-bits 64
              :early '(1 8 7)
              :late '(19 61 6)
              :first-turns '(28 34 39)
              :fifth-turns '(14 18 41)
              :first-state (list-root-bits 8 2 64)
              :constants (list-root-bits 80 3 64)))

(defun find-word-size (shape)
  (floor (shape-word-bits shape) 8))

(defun find-block-size (shape)
  (* 16 (find-word-size shape)))

(defun pad-message (shape message &optional (size (length message)))
  "The size in bits fills the last two words, which keep its lowest bits."
  (let* ((field-size (* 2 (find-word-size shape)))
         (rest (mod (- (+ (length message) 1 field-size)) (find-block-size shape))))
    (join-octets message
                 #(#x80)
                 (make-octets rest)
                 (write-big (ldb (byte (* 8 field-size) 0) (* 8 size)) field-size))))

(defun spread-word (shape word counts)
  (destructuring-bind (one two shift) counts
    (logxor (turn-right shape word one) (turn-right shape word two) (ash word (- shift)))))

(defun sum-turns (shape word counts)
  (reduce #'logxor (loop for count in counts
                         collect (turn-right shape word count))))

(defun find-next-word (shape words place)
  (cut-word shape (+ (aref words (- place 16))
                     (spread-word shape (aref words (- place 15)) (shape-early shape))
                     (aref words (- place 7))
                     (spread-word shape (aref words (- place 2)) (shape-late shape)))))

(defun make-schedule (shape block)
  "The words of a block, one for each round, FIPS 180-4 sections 6.2.2 and 6.4.2."
  (let ((words (make-array (length (shape-constants shape)))))
    (loop for part in (split-octets block (find-word-size shape))
          for place from 0
          do (setf (aref words place) (read-big part)))

    (loop for place from 16 below (length words)
          do (setf (aref words place) (find-next-word shape words place)))

    (coerce words 'list)))

(defun mix-word (shape working word constant)
  "One round over the eight working words."
  (destructuring-bind (first second third fourth fifth sixth seventh eighth) working
    (let* ((change (+ eighth word constant
                      (sum-turns shape fifth (shape-fifth-turns shape))
                      (logxor (logand fifth sixth) (logandc1 fifth seventh))))
           (other (+ (sum-turns shape first (shape-first-turns shape))
                     (logxor (logand first second) (logand first third) (logand second third)))))
      (list (cut-word shape (+ change other)) first second third
            (cut-word shape (+ fourth change)) fifth sixth seventh))))

(defun find-state-after (shape state schedule)
  (loop with working = state
        for word in schedule
        for constant in (shape-constants shape)
        do (setf working (mix-word shape working word constant))
        finally (return (loop for old in state
                              for new in working
                              collect (cut-word shape (+ old new))))))

(defun mix-block (shape state block)
  "The state after one more block."
  (find-state-after shape state (make-schedule shape block)))

(defun make-states (shape message)
  "Pairs of the schedule of each block and the state after it."
  (loop with state = (shape-first-state shape)
        for block in (split-octets (pad-message shape message) (find-block-size shape))
        for schedule = (make-schedule shape block)
        do (setf state (find-state-after shape state schedule))
        collect (list schedule state)))

(defun hash-with-size (shape message size)
  "The digest of a message whose last block claims that it has size bytes."
  (loop with state = (shape-first-state shape)
        for block in (split-octets (pad-message shape message size) (find-block-size shape))
        do (setf state (mix-block shape state block))
        finally (return (join-list (loop for word in state
                                         collect (write-big word (find-word-size shape)))))))

(defun hash-first-block (shape block)
  "The state after one whole block, without any padding."
  (mix-block shape (shape-first-state shape) block))

(provide :sha-2)
