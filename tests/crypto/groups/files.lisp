;;;; Sealed files against a model, with chunks that are changed, moved, repeated and left out.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../models/openssl_ciphers.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../models/openssl_codes.lisp" *load-truename*))

(defpackage :files-group
  (:use :cl :octets :questions :groups :seeded-random :openssl-ciphers :openssl-codes))

(in-package :files-group)

(defconstant +seal+ 1)
(defconstant +open+ 2)

(defconstant +tag-size+ 16)

(defstruct (sealed-file (:conc-name file-))
  source name chunks)

(defun derive-root (source)
  (extract-root "SHA256" source (encode-text "test files")))

(defun derive-file-key (source name)
  (expand-root "SHA256" (derive-root source) (join-octets (encode-text "Sealed file ") name) 32))

(defun seal-chunks (file)
  (loop with key = (derive-file-key (file-source file) (file-name file))
        for (chunk . later) on (file-chunks file)
        for place from 0
        for nonce = (join-octets (make-octets 7) (write-big place 4) (vector (if later 0 1)))
        collect (seal-message "ChaCha20-Poly1305" key nonce #() chunk)))

(defun join-with-sizes (chunks &optional (tag-size 0))
  "Each chunk stands behind two bytes with the size of what it holds."
  (join-list (loop for chunk in chunks
                   collect (write-big (- (length chunk) tag-size) 2)
                   collect chunk)))

(defun mark-chunks (arrived plain good-count)
  "What a reader says of chunks when it takes the first ones and refuses the others."
  (join-list (loop for chunk in arrived
                   for place from 0
                   for is-good = (< place good-count)
                   collect (vector (if is-good 1 0))
                   collect (if is-good
                               (elt plain place)
                               (subseq chunk 0 (- (length chunk) +tag-size+))))))

(defun ask-to-seal (name file sealed)
  (make-question (format nil "~A sealed" name) +seal+
                 (list (file-source file) (file-name file) (join-with-sizes (file-chunks file)))
                 (join-list sealed)))

(defun ask-to-open (name file arrived good-count)
  (make-question name +open+
                 (list (file-source file) (file-name file) (join-with-sizes arrived +tag-size+))
                 (mark-chunks arrived (file-chunks file) good-count)))

(defun replace-chunk (chunks place chunk)
  (append (subseq chunks 0 place) (list chunk) (nthcdr (1+ place) chunks)))

(defun swap-chunks (chunks early late)
  (let ((swapped (copy-list chunks)))
    (rotatef (elt swapped early) (elt swapped late))

    swapped))

(defun list-one-chunk-attacks (source sealed other)
  "Each attack has a name, how many chunks are still good, and the chunks that arrive."
  (let ((place (draw-below source (length sealed))))
    `(("changed" ,place
                 ,(replace-chunk sealed place (draw-damaged source (elt sealed place))))
      ("of another file" ,place ,(replace-chunk sealed place (elt other place)))
      ("goes on" ,(1- (length sealed)) ,(append sealed (last sealed))))))

(defun list-order-attacks (source sealed)
  (let* ((count (length sealed))
         (early (draw-below source (1- count))))
    `(("cut off" ,(- count 2) ,(butlast sealed))
      ("moved" ,early ,(swap-chunks sealed early (1+ early)))
      ("left out" ,early ,(append (subseq sealed 0 early) (nthcdr (1+ early) sealed)))
      ("repeated" ,(1+ early)
                  ,(append (subseq sealed 0 (1+ early)) (nthcdr early sealed))))))

(defun list-attacks (source sealed other)
  (append (list-one-chunk-attacks source sealed other)
          (when (rest sealed)
            (list-order-attacks source sealed))))

(defun list-file-questions (source index)
  (let* ((secret (draw-bytes source 32))
         (name (draw-bytes source 12))
         (other-name (draw-bytes source 12))
         (sizes (loop repeat (draw-range source 1 7)
                      collect (choose source '(0 1 16 63 64 65 200))))
         (chunks (loop for size in sizes
                       collect (draw-bytes source size)))
         (file (make-sealed-file :source secret :name name :chunks chunks))
         (other (make-sealed-file :source secret :name other-name :chunks chunks))
         (sealed (seal-chunks file))
         (title (format nil "file ~D" index)))
    (list* (ask-to-seal title file sealed)
           (ask-to-open (format nil "~A opened" title) file sealed (length sealed))
           (loop for (attack good-count arrived) in (list-attacks source sealed
                                                                  (seal-chunks other))
                 collect (ask-to-open (format nil "~A ~A" title attack) file arrived
                                      good-count)))))

(defun list-long-file (source)
  "A file with more chunks than one byte can count."
  (let* ((secret (draw-bytes source 32))
         (name (draw-bytes source 12))
         (chunks (loop repeat 300
                       collect (draw-bytes source 1)))
         (file (make-sealed-file :source secret :name name :chunks chunks))
         (sealed (seal-chunks file)))
    (list* (ask-to-seal "file of 300 chunks" file sealed)
           (ask-to-open "file of 300 chunks opened" file sealed 300)
           (loop for (early late) in '((3 19) (3 259))
                 collect (ask-to-open (format nil "chunks ~D and ~D swapped" early late) file
                                      (swap-chunks sealed early late) early)))))

(defun list-questions ()
  (let ((source (make-chance 9)))
    (append (loop for index below 80
                  append (list-file-questions source index))
            (list-long-file source))))

(defun probe-writing (source chunk)
  (make-probe +seal+ source (make-octets 12) (join-with-sizes (list chunk (encode-text "end")))))

(defun list-secrets ()
  (list (make-secret "SealedFile write"
                     (lambda (filling)
                       (probe-writing (make-filling 32 filling) (make-filling 40 filling))))))

(defun list-leftovers (mark)
  (let ((source (funcall mark 32 8))
        (chunk (funcall mark 40 9)))
    (list (make-leftover "SealedFile write"
                         (probe-writing source chunk)
                         `(("source" . ,source)
                           ("root" . ,(derive-root source))
                           ("key" . ,(derive-file-key source (make-octets 12)))
                           ("chunk" . ,chunk))))))

(add-group (make-group "files"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers))
