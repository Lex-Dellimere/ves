;;;; What ML-KEM must not leave in memory.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :ml-kem (merge-pathnames "../../models/ml_kem.lisp" *load-truename*))
(require :kept-states (merge-pathnames "../../models/kept_states.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../../models/openssl_digests.lisp" *load-truename*))
(require :lattice-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :lattice-leftovers
  (:use :cl :octets :questions :groups :ml-kem :kept-states :lattice-works)
  (:export #:list-kem-leftovers))

(in-package :lattice-leftovers)

(defconstant +vector-size+ 1152
  "The bytes of a packed vector of ML-KEM-768.")

(defun is-telling (octets place)
  "Whether at least five of the eight bytes from here on are not zero."
  (>= (count-if #'plusp octets :start place :end (+ place 8)) 5))

(defun find-telling (octets)
  "The longest part in which every eight bytes tell enough to be found again."
  (loop with best = (octets)
        with first = 0
        for place from 0 to (- (length octets) 8)
        do (cond ((not (is-telling octets place))
                  (setf first (1+ place)))
                 ((> (- (+ place 8) first) (length best))
                  (setf best (subseq octets first (+ place 8)))))
        finally (return best)))

(defun list-polynomials (name polynomials)
  (loop for polynomial in polynomials
        for index from 0
        collect (cons (format nil "~A ~D" name index)
                      (find-telling (store-polynomial polynomial)))))

(defun list-states (name message rate ending size &optional (known 0))
  "What Keccak holds after each permutation, without the bytes at its start that are known."
  (loop for (part . state) in (rest (make-sponge-parts message rate ending size))
        collect (cons (format nil "~A, ~A" name part) (subseq state known))))

(defun list-noise-states (seed count)
  "The states of SHAKE256 that the noise of ML-KEM-768 comes from."
  (loop for number below count
        append (list-states (format nil "noise ~D" number)
                            (join-octets seed (vector number)) 136 #x1F 128)))

(defun list-key-parts (seed key)
  (append (list (cons "seed d" (subseq seed 0 32))
                (cons "seed z" (subseq seed 32))
                (cons "noise seed" (key-noise-seed key))
                (cons "packed s" (subseq (key-secret key) 0 +vector-size+)))
          (list-polynomials "s" (key-plain key))
          (list-polynomials "transformed s" (key-transformed key))
          (list-polynomials "e" (key-errors key))
          (list-states "seed d" (join-octets (subseq seed 0 32) #(3)) 72 #x06 64 32)
          (list-noise-states (key-noise-seed key) 6)))

(defun list-mask-parts (key message)
  (let ((masks (derive-masks 768 (key-public key) message))
        (digest (openssl-digests:compute-digest "SHA3-256" (key-public key))))
    (append (list (cons "message" message)
                  (cons "shared secret" (masks-shared masks))
                  (cons "noise seed" (masks-seed masks)))
            (list-polynomials "r" (masks-plain masks))
            (list-polynomials "transformed r" (masks-transformed masks))
            (list-states "message" (join-octets message digest) 72 #x06 64 32)
            (list-noise-states (masks-seed masks) 7))))

(defun list-opening-parts (seed key sealed mask-parts)
  (append (list (cons "packed s" (subseq (key-secret key) 0 +vector-size+))
                (cons "seed z" (subseq seed 32)))
          mask-parts
          (list-states "seed z" (join-octets (subseq seed 32) sealed) 136 #x1F 32)))

(defun list-kem-leftovers (mark)
  (let* ((seed (funcall mark 64 5))
         (message (funcall mark 32 6))
         (key (generate 768 seed))
         (sealed (nth-value 1 (encapsulate 768 (key-public key) message)))
         (quiet (encode-text "quiet"))
         (key-parts (list-key-parts seed key))
         (mask-parts (list-mask-parts key message)))
    (list (make-leftover "ML-KEM-768 key alone" (make-probe +make-key-alone+ seed) key-parts)
          (make-leftover "ML-KEM-768 generate"
                         (make-probe (find-kem-work "generate" 768) seed) key-parts)
          (make-leftover "ML-KEM-768 encapsulate"
                         (make-probe (find-kem-work "encapsulate" 768)
                                     (key-public key) message quiet)
                         mask-parts)
          (make-leftover "ML-KEM-768 decapsulate"
                         (make-probe (find-kem-work "decapsulate" 768)
                                     (key-secret key) sealed quiet)
                         (list-opening-parts seed key sealed mask-parts)))))

(provide :lattice-leftovers)
