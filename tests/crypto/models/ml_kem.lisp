;;;; ML-KEM written from FIPS 203, which gives the inner values to search for.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :modular (merge-pathnames "modular.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "openssl_digests.lisp" *load-truename*))

(defpackage :ml-kem
  (:use :cl :octets)
  (:export #:generate #:derive-masks #:encapsulate #:store-polynomial #:transform #:transform-back
           #:make-noise #:make-entry #:make-product #:add-polynomials #:pack-values
           #:key #:key-level #:key-public #:key-secret #:key-seed #:key-noise-seed #:key-errors
           #:key-plain #:key-transformed
           #:masks #:masks-shared #:masks-seed #:masks-plain #:masks-transformed))

(in-package :ml-kem)

(defconstant +modulus+ 3329)

(defstruct level rank noise-width vector-bits scalar-bits)

(defparameter *levels*
  (list (cons 512 (make-level :rank 2 :noise-width 3 :vector-bits 10 :scalar-bits 4))
        (cons 768 (make-level :rank 3 :noise-width 2 :vector-bits 10 :scalar-bits 4))
        (cons 1024 (make-level :rank 4 :noise-width 2 :vector-bits 11 :scalar-bits 5))))

(defstruct key level public secret seed noise-seed errors plain transformed)

(defstruct masks
  "The shared secret, the seed of the noise and the vector r in both forms."
  shared
  seed
  plain
  transformed)

(defun find-level (number)
  (cdr (assoc number *levels*)))

(defun reverse-bits (index)
  (loop for bit from 0 below 7
        sum (ash (ldb (byte 1 bit) index) (- 6 bit))))

(defparameter *roots*
  (coerce (loop for index below 128
                collect (modular:raise-modulo 17 (reverse-bits index) +modulus+))
          'vector))

(defparameter *pair-roots*
  (coerce (loop for index below 128
                collect (modular:raise-modulo 17 (1+ (* 2 (reverse-bits index))) +modulus+))
          'vector))

(defun transform-group (values root first distance)
  (loop for low-place from first below (+ first distance)
        for high-place = (+ low-place distance)
        for low = (aref values low-place)
        for turned = (* root (aref values high-place))
        do (setf (aref values low-place) (mod (+ low turned) +modulus+))
           (setf (aref values high-place) (mod (- low turned) +modulus+))))

(defun transform (values)
  "Algorithm 9."
  (let ((values (copy-seq values))
        (number 0))
    (loop for distance = 128 then (/ distance 2)
          while (>= distance 2)
          do (loop for first from 0 below 256 by (* 2 distance)
                   do (transform-group values (aref *roots* (incf number)) first distance)))

    values))

(defun restore-group (values root first distance)
  (loop for low-place from first below (+ first distance)
        for high-place = (+ low-place distance)
        for low = (aref values low-place)
        for high = (aref values high-place)
        do (setf (aref values low-place) (mod (+ low high) +modulus+))
           (setf (aref values high-place) (mod (* root (- high low)) +modulus+))))

(defun transform-back (values)
  "Algorithm 10."
  (let ((values (copy-seq values))
        (number 128))
    (loop for distance = 2 then (* distance 2)
          while (<= distance 128)
          do (loop for first from 0 below 256 by (* 2 distance)
                   do (restore-group values (aref *roots* (decf number)) first distance)))

    (map 'vector (lambda (value) (mod (* value 3303) +modulus+)) values)))

(defun make-product (one two)
  "Algorithm 11."
  (let ((product (make-array 256)))
    (dotimes (pair 128 product)
      (let* ((even (* 2 pair))
             (odd (1+ even))
             (odd-product (* (aref one odd) (aref two odd) (aref *pair-roots* pair))))
        (setf (aref product even)
              (mod (+ (* (aref one even) (aref two even)) odd-product) +modulus+))
        (setf (aref product odd)
              (mod (+ (* (aref one even) (aref two odd)) (* (aref one odd) (aref two even)))
                   +modulus+))))))

(defun add-pair (one two)
  (map 'vector (lambda (left right) (mod (+ left right) +modulus+)) one two))

(defun add-polynomials (polynomials)
  (reduce #'add-pair polynomials))

(defun pack-values (values width)
  (write-little (loop for value across values
                      for shift from 0 by width
                      sum (ash value shift))
                (* 32 width)))

(defun unpack-values (octets width)
  (let ((number (read-little octets))
        (values (make-array 256)))
    (dotimes (index 256 values)
      (setf (aref values index) (ldb (byte width (* width index)) number)))))

(defun compress-value (value width)
  (ldb (byte width 0) (floor (+ (* 2 (ash value width)) +modulus+) (* 2 +modulus+))))

(defun expand-value (value width)
  (ash (+ (* 2 value +modulus+) (ash 1 width)) (- (1+ width))))

(defun compress-polynomial (values width)
  (pack-values (map 'vector (lambda (value) (compress-value value width)) values) width))

(defun make-entry (seed column row)
  "An entry of the public matrix, from algorithm 7."
  (let* ((start (join-octets seed (vector column row)))
         (stream (openssl-digests:compute-stream "SHAKE128" start (* 3 700)))
         (found (loop for part in (split-octets stream 3)
                      for number = (read-little part)
                      append (remove-if-not (lambda (value) (< value +modulus+))
                                            (list (ldb (byte 12 0) number)
                                                  (ldb (byte 12 12) number))))))
    (coerce (subseq found 0 256) 'vector)))

(defun make-noise (seed number width)
  "A small polynomial, from algorithm 8."
  (let* ((start (join-octets seed (vector number)))
         (stream (read-little (openssl-digests:compute-stream "SHAKE256" start (* 64 width))))
         (noise (make-array 256)))
    (dotimes (index 256 noise)
      (let ((first (* 2 width index)))
        (setf (aref noise index)
              (mod (- (logcount (ldb (byte width first) stream))
                      (logcount (ldb (byte width (+ first width)) stream)))
                   +modulus+))))))

(defun make-noise-vector (seed first rank width)
  (loop for number from first below (+ first rank)
        collect (make-noise seed number width)))

(defun multiply-row (make-place vector)
  "The sum of the products of a row of the matrix with a vector."
  (add-polynomials (loop for polynomial in vector
                         for column from 0
                         collect (make-product (funcall make-place column) polynomial))))

(defun make-public-key (public-seed errors transformed)
  (join-octets (join-list
                (loop for error in errors
                      for row from 0
                      collect (let ((product (multiply-row (lambda (column)
                                                             (make-entry public-seed column row))
                                                           transformed)))
                                (pack-values (add-polynomials (list product (transform error)))
                                             12))))
               public-seed))

(defun make-secret-key (transformed public seed)
  (join-octets (join-list (mapcar (lambda (polynomial) (pack-values polynomial 12)) transformed))
               public
               (openssl-digests:compute-digest "SHA3-256" public)
               (subseq seed 32)))

(defun generate (number seed)
  "The key that a seed of 64 bytes gives at level 512, 768 or 1024."
  (let* ((level (find-level number))
         (rank (level-rank level))
         (width (level-noise-width level))
         (start (join-octets (subseq seed 0 32) (vector rank)))
         (parts (openssl-digests:compute-digest "SHA3-512" start))
         (public-seed (subseq parts 0 32))
         (noise-seed (subseq parts 32))
         (plain (make-noise-vector noise-seed 0 rank width))
         (errors (make-noise-vector noise-seed rank rank width))
         (transformed (mapcar #'transform plain))
         (public (make-public-key public-seed errors transformed)))
    (make-key :level number
              :public public
              :secret (make-secret-key transformed public seed)
              :seed seed
              :noise-seed noise-seed
              :errors errors
              :plain plain
              :transformed transformed)))

(defun derive-masks (number public message)
  (let* ((level (find-level number))
         (start (join-octets message (openssl-digests:compute-digest "SHA3-256" public)))
         (parts (openssl-digests:compute-digest "SHA3-512" start))
         (seed (subseq parts 32))
         (plain (make-noise-vector seed 0 (level-rank level) (level-noise-width level))))
    (make-masks :shared (subseq parts 0 32)
                :seed seed
                :plain plain
                :transformed (mapcar #'transform plain))))

(defun seal-vector (level public-seed masks)
  (let ((rank (level-rank level))
        (width (level-vector-bits level)))
    (join-list
     (loop for row from 0 below rank
           for product = (multiply-row (lambda (column) (make-entry public-seed row column))
                                       (masks-transformed masks))
           for noise = (make-noise (masks-seed masks) (+ rank row) 2)
           collect (compress-polynomial (add-polynomials (list (transform-back product) noise))
                                        width)))))

(defun expand-message (message)
  (let ((number (read-little message))
        (values (make-array 256)))
    (dotimes (index 256 values)
      (setf (aref values index) (expand-value (ldb (byte 1 index) number) 1)))))

(defun seal-message (level vector masks message)
  (let* ((product (multiply-row (lambda (column) (nth column vector)) (masks-transformed masks)))
         (noise (make-noise (masks-seed masks) (* 2 (level-rank level)) 2))
         (mixed (add-polynomials (list (transform-back product) noise (expand-message message)))))
    (compress-polynomial mixed (level-scalar-bits level))))

(defun encapsulate (number public message)
  "The shared secret and the cipher text for a message of 32 random bytes."
  (let* ((level (find-level number))
         (masks (derive-masks number public message))
         (parts (split-octets public 384))
         (rank (level-rank level))
         (vector (mapcar (lambda (part) (unpack-values part 12)) (subseq parts 0 rank))))
    (values (masks-shared masks)
            (join-octets (seal-vector level (nth rank parts) masks)
                         (seal-message level vector masks message)))))

(defun store-polynomial (values)
  "A polynomial as a little-endian processor keeps it, two bytes for each coefficient."
  (join-list (map 'list (lambda (value) (write-little value 2)) values)))

(provide :ml-kem)
