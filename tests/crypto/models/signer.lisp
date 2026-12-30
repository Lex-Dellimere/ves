;;;; A small LMS signer of RFC 8554 with SHA-256, 32 bytes, height 5 and width 8.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "openssl_digests.lisp" *load-truename*))

(defpackage :signer
  (:use :cl :octets)
  (:export #:make-signer #:signer-key #:sign-message))

(in-package :signer)

(defconstant +tree-type+ 5)
(defconstant +one-time-type+ 4)
(defconstant +leaf-count+ 32)
(defconstant +chain-count+ 34)
(defconstant +last-step+ 255)

(defstruct (signer (:constructor make-raw-signer (seed identifier leaf)))
  "nodes holds the root at 1 and the children of a node at twice its place."
  seed
  identifier
  leaf
  (nodes (make-array (* 2 +leaf-count+))))

(defun write-number (number)
  (write-big number 4))

(defun hash-parts (&rest parts)
  (openssl-digests:compute-digest "SHA256" (join-list parts)))

(defun mark-part (number)
  "The two equal bytes that tell the uses of the hash apart."
  (make-octets 2 number))

(defun run-chain (signer leaf chain steps)
  (let ((octets (hash-parts (signer-seed signer) (write-number leaf) (write-number chain)))
        (place (join-octets (signer-identifier signer) (write-number leaf) (write-big chain 2))))
    (dotimes (step steps octets)
      (setf octets (hash-parts place (vector step) octets)))))

(defun hash-one-time-key (signer leaf)
  (let ((ends (loop for chain below +chain-count+
                    collect (run-chain signer leaf chain +last-step+))))
    (hash-parts (signer-identifier signer) (write-number leaf) (mark-part #x80)
                (join-list ends))))

(defun fill-leaves (signer)
  (dotimes (leaf +leaf-count+)
    (let ((place (+ +leaf-count+ leaf)))
      (setf (aref (signer-nodes signer) place)
            (hash-parts (signer-identifier signer) (write-number place) (mark-part #x82)
                        (hash-one-time-key signer leaf))))))

(defun fill-tree (signer)
  (loop with nodes = (signer-nodes signer)
        for place from (1- +leaf-count+) downto 1
        do (setf (aref nodes place)
                 (hash-parts (signer-identifier signer) (write-number place) (mark-part #x83)
                             (aref nodes (* 2 place)) (aref nodes (1+ (* 2 place)))))))

(defun make-signer (seed &key (leaf 9))
  "It signs every message with one leaf, which a signer in use must never do."
  (let* ((identifier (subseq (hash-parts seed (encode-text "identifier")) 0 16))
         (signer (make-raw-signer seed identifier leaf)))
    (fill-leaves signer)
    (fill-tree signer)

    signer))

(defun signer-key (signer)
  "The public key."
  (join-octets (write-number +tree-type+) (write-number +one-time-type+)
               (signer-identifier signer) (aref (signer-nodes signer) 1)))

(defun make-digits (digest)
  "The bytes of a digest with those of their checksum behind them."
  (join-octets digest
               (write-big (reduce #'+ digest :key (lambda (digit) (- +last-step+ digit))) 2)))

(defun list-path (signer)
  "The nodes beside the way from the leaf up to the root."
  (loop for place = (+ +leaf-count+ (signer-leaf signer)) then (floor place 2)
        while (> place 1)
        collect (aref (signer-nodes signer) (logxor place 1))))

(defun sign-message (signer message)
  (let* ((leaf (signer-leaf signer))
         (salt (hash-parts (signer-seed signer) message))
         (digest (hash-parts (signer-identifier signer) (write-number leaf) (mark-part #x81)
                             salt message))
         (chains (loop for digit across (make-digits digest)
                       for chain from 0
                       collect (run-chain signer leaf chain digit))))
    (join-octets (write-number leaf) (write-number +one-time-type+) salt (join-list chains)
                 (write-number +tree-type+) (join-list (list-path signer)))))

(provide :signer)
