;;;; LMS and HSS signatures after RFC 8554, for the parameter sets with no published vector.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "openssl_digests.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "seeded_random.lisp" *load-truename*))

(defpackage :lms
  (:use :cl :octets)
  (:export #:make-tree #:find-tree-type #:sign-message #:make-chain))

(in-package :lms)

(defstruct one-time number chains shift)

(defstruct (tree (:constructor make-tree (size width height &key leaf (node-size size)))
                 (:copier nil))
  "The sizes of a tree. A node size that differs from the one time keys is allowed by RFC 8554."
  size
  width
  height
  leaf
  node-size)

(defstruct signer
  "What one signature works with: the source of its secrets, its identifier and its leaf."
  source
  identifier
  leaf)

(defparameter *one-time-sets*
  '((32 1 1 265 7) (32 2 2 133 6) (32 4 3 67 4) (32 8 4 34 0)
    (24 1 5 200 8) (24 2 6 101 6) (24 4 7 51 4) (24 8 8 26 0)))

(defun find-one-time (tree)
  (loop for (size width number chains shift) in *one-time-sets*
        when (and (= size (tree-size tree)) (= width (tree-width tree)))
          return (make-one-time :number number :chains chains :shift shift)))

(defun find-tree-type (size height)
  (+ (floor height 5) (if (= size 32) 4 9)))

(defun cut-digits (octets width count)
  (loop with number = (read-big octets)
        for place from 1 to count
        collect (ldb (byte width (- (* 8 (length octets)) (* width place))) number)))

(defun make-digits (digest width one-time)
  "The digits of a digest with those of its checksum behind them."
  (let* ((digits (cut-digits digest width (floor (* 8 (length digest)) width)))
         (most (1- (ash 1 width)))
         (total (reduce #'+ digits :key (lambda (digit) (- most digit))))
         (checksum (ldb (byte 16 0) (ash total (one-time-shift one-time)))))
    (cut-digits (join-octets digest (write-big checksum 2)) width (one-time-chains one-time))))

(defun hash-parts (signer size &rest parts)
  (let ((data (join-octets (signer-identifier signer) (join-list parts))))
    (subseq (openssl-digests:compute-digest "SHA256" data) 0 size)))

(defun mark-part (number)
  "The two equal bytes that tell the uses of the hash apart."
  (make-octets 2 number))

(defun run-chain (signer tree chain digit)
  "The value of a chain that a signature gives away, and the end of the chain."
  (let ((value (seeded-random:draw-bytes (signer-source signer) (tree-size tree)))
        (given nil)
        (leaf (write-big (signer-leaf signer) 4)))
    (dotimes (step (1- (ash 1 (tree-width tree))))
      (when (= step digit)
        (setf given value))

      (setf value (hash-parts signer (tree-size tree)
                              leaf (write-big chain 2) (write-big step 1) value)))

    (values (or given value) value)))

(defun sign-once (signer tree one-time digest)
  "The values of a one time signature, and the hash of its public key."
  (loop for digit in (make-digits digest (tree-width tree) one-time)
        for chain from 0
        for (given end) = (multiple-value-list (run-chain signer tree chain digit))
        collect given into values
        collect end into ends
        finally (return (values values
                                (hash-parts signer (tree-size tree)
                                            (write-big (signer-leaf signer) 4)
                                            (mark-part #x80)
                                            (join-list ends))))))

(defun climb-tree (signer tree key path)
  "The root over a one time key and the nodes beside its way up."
  (let* ((size (tree-node-size tree))
         (place (ldb (byte 32 0) (+ (ash 1 (tree-height tree)) (signer-leaf signer))))
         (node (hash-parts signer size (write-big place 4) (mark-part #x82) key)))
    (dolist (beside path node)
      (let ((pair (if (oddp place)
                      (join-octets beside node)
                      (join-octets node beside))))
        (setf place (ash place -1))
        (setf node (hash-parts signer size (write-big place 4) (mark-part #x83) pair))))))

(defun prepare-signer (tree seed)
  (let* ((source (seeded-random:make-chance seed))
         (identifier (seeded-random:draw-bytes source 16))
         (leaf (or (tree-leaf tree)
                   (seeded-random:draw-below source (ash 1 (tree-height tree))))))
    (make-signer :source source :identifier identifier :leaf leaf)))

(defun draw-path (signer tree)
  "Random nodes. They cost the same for any height, since no tree has to be built."
  (loop repeat (tree-height tree)
        collect (seeded-random:draw-bytes (signer-source signer) (tree-node-size tree))))

(defun sign-message (message tree seed)
  "A public key and its signature of the message."
  (let* ((signer (prepare-signer tree seed))
         (one-time (find-one-time tree))
         (leaf (write-big (signer-leaf signer) 4))
         (randomizer (seeded-random:draw-bytes (signer-source signer) (tree-size tree)))
         (digest (hash-parts signer (tree-size tree) leaf (mark-part #x81) randomizer message))
         (kind (write-big (one-time-number one-time) 4))
         (tree-kind (write-big (find-tree-type (tree-node-size tree) (tree-height tree)) 4)))
    (multiple-value-bind (values key) (sign-once signer tree one-time digest)
      (let* ((path (draw-path signer tree))
             (root (climb-tree signer tree key path)))
        (values (join-octets tree-kind kind (signer-identifier signer) root)
                (join-octets leaf kind randomizer (join-list values)
                             tree-kind (join-list path)))))))

(defun make-chain (message trees seed)
  "An HSS public key and its signature of the message. The top tree comes first."
  (let ((signed message)
        (parts '()))
    (loop for level from (1- (length trees)) downto 0
          for is-lowest = (= level (1- (length trees)))
          for tree in (reverse trees)
          do (multiple-value-bind (key signature)
                 (sign-message signed tree (format nil "~A ~D" seed level))
               (push (if is-lowest signature (join-octets signature signed)) parts)
               (setf signed key)))

    (values (join-octets (write-big (length trees) 4) signed)
            (join-octets (write-big (1- (length trees)) 4) (join-list parts)))))

(provide :lms)
