;;;; The four Ascon functions, written from SP 800-232 with its table of the substitution.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))

(defpackage :ascon
  (:use :cl :octets)
  (:export #:permute #:start-aead #:seal #:unseal #:make-sponge #:compute-hash-256 #:make-xof-128
           #:make-cxof-128 #:+aead-128+ #:+hash-256+ #:+xof-128+ #:+cxof-128+))

(in-package :ascon)

(deftype word () '(unsigned-byte 64))
(deftype state () '(simple-array word (5)))

(declaim (type (simple-array (unsigned-byte 8) (*)) *substitution*))

(defparameter *substitution*
  (parse-hex "040b1f141a1509021b0508121d03061c1e13070e000d1118100c0119160a0f17"))

(defparameter *turns* '((19 28) (61 39) (1 6) (10 17) (7 41)))

(defparameter *round-constants*
  '(#x3C #x2D #x1E #x0F #xF0 #xE1 #xD2 #xC3 #xB4 #xA5 #x96 #x87 #x78 #x69 #x5A #x4B))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun find-first-value (number first-rounds rounds tag-bits rate)
    "The initial value that appendix B builds from the parameters of a function."
    (logior number
            (ash first-rounds 16)
            (ash rounds 20)
            (ash tag-bits 24)
            (ash rate 40))))

(defconstant +aead-128+ (find-first-value 1 12 8 128 16))
(defconstant +hash-256+ (find-first-value 2 12 12 256 8))
(defconstant +xof-128+ (find-first-value 3 12 12 0 8))
(defconstant +cxof-128+ (find-first-value 4 12 12 0 8))

(defun make-state (words)
  (make-array 5 :element-type 'word :initial-contents words))

(defun turn-right (word count)
  (logior (ash word (- count)) (ldb (byte 64 0) (ash word (- 64 count)))))

(defun substitute-bits (state)
  "The substitution of section 3.3, one column of five bits at a time."
  (declare (type state state))

  (let ((made (make-state '(0 0 0 0 0))))
    (dotimes (bit 64 made)
      (let ((column 0))
        (declare (type (unsigned-byte 5) column))

        (dotimes (place 5)
          (setf (ldb (byte 1 (- 4 place)) column) (ldb (byte 1 bit) (aref state place))))

        (let ((substituted (aref *substitution* column)))
          (dotimes (place 5)
            (setf (ldb (byte 1 bit) (aref made place)) (ldb (byte 1 (- 4 place)) substituted))))))))

(defun spread-bits (state)
  "The linear layer of section 3.4."
  (make-state (loop for word across state
                    for (one two) in *turns*
                    collect (logxor word (turn-right word one) (turn-right word two)))))

(defun permute (state rounds)
  (dolist (constant (last *round-constants* rounds) state)
    (let ((next (copy-seq state)))
      (setf (aref next 2) (logxor (aref next 2) constant))
      (setf state (spread-bits (substitute-bits next))))))

(defun pad-octets (octets rate)
  (let ((size (* rate (ceiling (1+ (length octets)) rate))))
    (join-octets octets (make-octets 1 1) (make-octets (- size (length octets) 1)))))

(defun list-words (octets)
  (mapcar #'read-little (split-octets octets 8)))

(defun add-octets (state octets &optional (first 0))
  "Adds the words of a list of bytes to the words of the state from the given one on."
  (let ((state (copy-seq state)))
    (loop for word in (list-words octets)
          for place from first
          do (setf (aref state place) (logxor (aref state place) word)))

    state))

(defun write-words (state size &optional (first 0))
  (subseq (join-list (loop for place from first below 5
                           collect (write-little (aref state place) 8)))
          0
          size))

(defun separate-domains (state)
  (let ((state (copy-seq state)))
    (setf (aref state 4) (logxor (aref state 4) (ash 1 63)))
    state))

(defun start-aead (key nonce extra)
  "The state after the extra part."
  (let* ((first (make-state (cons +aead-128+ (append (list-words key) (list-words nonce)))))
         (state (add-octets (permute first 12) key 3)))
    (when (plusp (length extra))
      (dolist (block (split-octets (pad-octets extra 16) 16))
        (setf state (permute (add-octets state block) 8))))

    (separate-domains state)))

(defun finish-aead (state key)
  "The tag."
  (let ((last (permute (add-octets state key 2) 12)))
    (write-words (add-octets last key 3) 16 3)))

(defun seal (key nonce extra message)
  "The cipher text and the tag."
  (let ((state (start-aead key nonce extra))
        (made '()))
    (loop for (block . more) on (split-octets (pad-octets message 16) 16)
          do (setf state (add-octets state block))
             (push (write-words state 16) made)

          when more
            do (setf state (permute state 8)))

    (values (subseq (join-list (nreverse made)) 0 (length message))
            (finish-aead state key))))

(defun replace-words (state octets)
  (let ((state (copy-seq state)))
    (replace state (list-words octets))
    state))

(defun unseal (key nonce extra sealed tag)
  "The message, or nil for a wrong tag."
  (let* ((state (start-aead key nonce extra))
         (whole (* 16 (floor (length sealed) 16)))
         (made (loop for block in (split-octets (subseq sealed 0 whole) 16)
                     collect (xor-octets (write-words state 16) block)
                     do (setf state (permute (replace-words state block) 8))))
         (last (xor-octets (write-words state 16) (subseq sealed whole)))
         (end (add-octets state (pad-octets last 16))))
    (when (equalp (finish-aead end key) tag)
      (join-list (append made (list last))))))

(defun absorb (state octets)
  "The state after each block in a list."
  (loop for block in (split-octets (pad-octets octets 8) 8)
        do (setf state (permute (add-octets state block) 12))
        collect state))

(defun start-sponge (first-value customization)
  "The state after each permutation before the message, in a list."
  (let ((state (permute (make-state (list first-value 0 0 0 0)) 12)))
    (if customization
        (let ((size (write-little (* 8 (length customization)) 8)))
          (cons state (absorb (permute (add-octets state size) 12) customization)))
        (list state))))

(defun squeeze (state size)
  "The output of the given size, and the states that came up on the way."
  (loop for made = (write-words state 8) then (join-octets made (write-words state 8))
        until (>= (length made) size)
        do (setf state (permute state 12))
        collect state into seen
        finally (return (values (subseq made 0 size) seen))))

(defun make-sponge (first-value message size &optional customization)
  "The state after each permutation in a list, then the output of the given size."
  (let* ((started (start-sponge first-value customization))
         (absorbed (absorb (car (last started)) message)))
    (multiple-value-bind (output squeezed) (squeeze (car (last absorbed)) size)
      (values (append started absorbed squeezed) output))))

(defun compute-hash-256 (message)
  (nth-value 1 (make-sponge +hash-256+ message 32)))

(defun make-xof-128 (message size)
  (nth-value 1 (make-sponge +xof-128+ message size)))

(defun make-cxof-128 (message size customization)
  (nth-value 1 (make-sponge +cxof-128+ message size customization)))

(provide :ascon)
