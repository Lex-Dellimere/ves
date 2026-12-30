;;;; Signed boot with LMS signatures, against a model of the checks.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :signer (merge-pathnames "../models/signer.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :boot-manifest (merge-pathnames "../models/boot_manifest.lisp" *load-truename*))

(defpackage :boot-group
  (:use :cl :octets :questions :groups :signer :seeded-random :boot-manifest))

(in-package :boot-group)

(defconstant +room+ 5000)

(defparameter *bad-signature* #(1))

(defparameter *bad-manifest* #(2))

(defparameter *bad-image* #(3))

(defun mark-started (entry &key (version +least-version+) (release +release+))
  "The answer for an image that starts at an address."
  (join-octets (write-big entry 8) (write-big version 8) (write-big release 8)))

(defun ask-to-start (name manifest image wanted &key
                                                  (signature (sign-message *signer* manifest))
                                                  (room +room+))
  (let ((policy (join-octets (write-big 2 4) (write-big +least-version+ 4) (write-big room 4)
                             *vendor* *class*)))
    (make-question name 1
                   (list manifest policy image signature #() (signer-key *signer*))
                   (coerce wanted 'octets))))

(defun change-octet (octets place)
  (flip-bit octets (* 8 place)))

(defun list-good-parts (image)
  "Images whose sizes lie around the blocks of the hash."
  (loop for size in '(1 63 64 65 1499)
        for part = (subseq image 0 size)
        collect (ask-to-start (format nil "good, ~D bytes" size) (make-manifest part) part
                              (mark-started +load-address+))))

(defun list-good-numbers (image)
  (let ((entry (+ +load-address+ 64))
        (newer (1+ +least-version+)))
    (cons (ask-to-start "good, newer" (make-manifest image :version newer :entry 64) image
                        (mark-started entry :version newer))
          (loop for release in (list 0 1 (1- (expt 2 32)))
                collect (ask-to-start (format nil "good, release ~D" release)
                                      (make-manifest image :entry 64 :release release)
                                      image
                                      (mark-started entry :release release))))))

(defun list-limits (image manifest)
  (let ((size (length image)))
    (list (ask-to-start "good, full room" manifest image (mark-started (+ +load-address+ 64))
                        :room size)
          (ask-to-start "room too small" manifest image *bad-manifest* :room (1- size))
          (ask-to-start "too old" (make-manifest image :version (1- +least-version+) :entry 64)
                        image *bad-manifest*)
          (ask-to-start "entry at the end" (make-manifest image :entry size) image *bad-manifest*)
          (ask-to-start "empty image" (make-manifest #()) #() *bad-manifest*))))

(defun list-fields ()
  "The name of each field of a manifest, its place, and the answer when one bit of it is wrong."
  (let ((entry (+ +load-address+ 64)))
    `(("mark" 0 ,*bad-manifest*)
      ("format" 4 ,*bad-manifest*)
      ("algorithm" 6 ,*bad-manifest*)
      ("vendor" 8 ,*bad-manifest*)
      ("class" 24 ,*bad-manifest*)
      ("security version" 40 ,*bad-manifest*)
      ("size" 44 ,*bad-image*)
      ("load address" 48 ,*bad-manifest*)
      ("entry offset" 56 ,(mark-started (1+ entry)))
      ("release" 60 ,(mark-started entry :release (logxor +release+ 1)))
      ("digest" 64 ,*bad-image*)
      ("reserved" 96 ,*bad-manifest*)
      ("end of reserved" 127 ,*bad-manifest*))))

(defun list-changed-fields (image manifest)
  (loop with signature = (sign-message *signer* manifest)
        for (name place wanted) in (list-fields)
        for wrong = (change-octet manifest place)
        collect (ask-to-start (format nil "~A changed after signing" name) wrong image
                              *bad-signature* :signature signature)
        collect (ask-to-start (format nil "~A signed wrong" name) wrong image wanted)))

(defun list-other-formats (image manifest)
  (loop for number in '(2 256 257)
        for wrong = (replace (copy-seq manifest) (write-little number 2) :start1 4)
        collect (ask-to-start (format nil "format ~D" number) wrong image *bad-manifest*)))

(defun list-changed-images (source image manifest)
  (append
   (loop repeat 40
         for wrong = (change-octet image (draw-below source (length image)))
         collect (ask-to-start "image changed" manifest wrong *bad-image*))
   (list (ask-to-start "image cut" manifest (subseq image 0 (1- (length image))) *bad-image*)
         (ask-to-start "image longer" manifest (join-octets image #(0)) *bad-image*))))

(defun list-changed-signatures (image manifest)
  (let* ((signature (sign-message *signer* manifest))
         (size (length signature))
         (other (sign-message (make-signer (encode-text "another signer")) manifest)))
    (flet ((refuse (name wrong)
             (ask-to-start name manifest image *bad-signature* :signature wrong)))
      (append (list (refuse "signature cut" (subseq signature 0 (1- size)))
                    (refuse "signature longer" (join-octets signature #(0))))
              (loop for place from 0 below size by 29
                    collect (refuse (format nil "signature changed at ~D" place)
                                    (change-octet signature place)))
              (list (refuse "signature of another key" other))))))

(defun list-questions ()
  (let* ((source (make-chance 4))
         (image (draw-bytes source 1500))
         (manifest (make-manifest image :entry 64)))
    (append (list-good-parts image)
            (list-good-numbers image)
            (list-limits image manifest)
            (list-changed-fields image manifest)
            (list-other-formats image manifest)
            (list-changed-images source image manifest)
            (list-changed-signatures image manifest))))

(add-group (make-group "boot" :list-questions #'list-questions))
