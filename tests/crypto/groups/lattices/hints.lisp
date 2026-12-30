;;;; Hints of ML-DSA signatures written in other ways, which only the check of their form refuses.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../../models/seeded_random.lisp" *load-truename*))
(require :openssl-post-quantum
         (merge-pathnames "../../models/openssl_post_quantum.lisp" *load-truename*))
(require :lattice-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :lattice-hints
  (:use :cl :octets :questions :seeded-random :openssl-post-quantum :lattice-works)
  (:export #:list-parts #:list-other-hints #:list-lonely-hints))

(in-package :lattice-hints)

(defconstant +row-size+ 320
  "The bytes of a public key for each row, behind a seed of 32 bytes.")

(defparameter *message* (encode-text "hints"))

(defparameter *parts*
  '((44 32 4 576) (65 48 5 640) (87 64 7 640))
  "The size of the first part of a signature, the count of its columns and the size of each.")

(defun list-parts (level)
  (rest (assoc level *parts*)))

(defstruct hinted
  "A signature cut into what stands before the hints and the places of each row. room is the count
of bytes for all places."
  key signature front rows room)

(defun find-first-hint (level)
  (destructuring-bind (start columns size) (list-parts level)
    (+ start (* columns size))))

(defun read-hinted (level key signature)
  (let* ((first (find-first-hint level))
         (row-count (floor (- (length key) 32) +row-size+))
         (tail (subseq signature first))
         (room (- (length tail) row-count))
         (ends (coerce (subseq tail room) 'list)))
    (make-hinted :key key
                 :signature signature
                 :front (subseq signature 0 first)
                 :rows (loop for start in (cons 0 ends)
                             for end in ends
                             collect (subseq tail start end))
                 :room room)))

(defun write-hints (rows room)
  "The end of a signature: the places of all rows, a rest of zeros and the end of each row."
  (let* ((places (join-list rows))
         (ends (loop for row in rows
                     sum (length row) into end
                     collect end)))
    (join-octets places (make-octets (- room (length places))) (coerce ends 'octets))))

(defun count-hints (hinted)
  (reduce #'+ (hinted-rows hinted) :key #'length))

(defun is-usable (hinted fits)
  "There is a rest of zeros, and fits takes the sizes of the rows."
  (and (< (count-hints hinted) (hinted-room hinted))
       (funcall fits (mapcar #'length (hinted-rows hinted)))))

(defun sign-until (level name fits)
  "Tries keys until the rows of hints fit."
  (loop with source = (make-chance (format nil "~A ~D" name level))
        with algorithm = (format nil "ML-DSA-~D" level)
        for seed = (draw-bytes source 32)
        for (key signature) = (multiple-value-list (sign-message algorithm seed *message*))
        for hinted = (read-hinted level key signature)
        when (is-usable hinted fits)
          do (assert (equalp signature
                             (join-octets (hinted-front hinted)
                                          (write-hints (hinted-rows hinted)
                                                       (hinted-room hinted)))))
             (return hinted)))

(defun ask-about-hints (level name hinted tail wanted)
  "The signature with other bytes for its hints."
  (make-question (format nil "ML-DSA-~D ~A" level name)
                 (find-verify-work level)
                 (list (hinted-key hinted) *message* #()
                       (join-octets (hinted-front hinted) tail))
                 (octets wanted)))

(defun accept-hints (level name hinted)
  (ask-about-hints level name hinted
                   (write-hints (hinted-rows hinted) (hinted-room hinted))
                   1))

(defun refuse-hints (level name hinted tail)
  (ask-about-hints level name hinted tail 0))

(defun replace-row (rows number row)
  (loop for old in rows
        for index from 0
        collect (if (= index number) row old)))

(defun turn-first-two (row)
  (join-octets (reverse (subseq row 0 2)) (subseq row 2)))

(defun list-row-changes (level hinted)
  (loop with rows = (hinted-rows hinted)
        for row in rows
        for number from 0
        append (loop for (name other) in
                     `(("last hint twice" ,(join-octets row (subseq row (1- (length row)))))
                       ("first hint twice" ,(join-octets (subseq row 0 1) row))
                       ("hints turned" ,(turn-first-two row)))
                     collect (refuse-hints level (format nil "~A in row ~D" name number)
                                           hinted
                                           (write-hints (replace-row rows number other)
                                                        (hinted-room hinted))))))

(defun list-rest-changes (level hinted)
  "One bit at each end of the rest that must be zero."
  (loop with room = (hinted-room hinted)
        with tail = (write-hints (hinted-rows hinted) room)
        for place in (list (count-hints hinted) (1- room))
        collect (refuse-hints level (format nil "~D of the rest not zero" place)
                              hinted (flip-bit tail (* 8 place)))))

(defun replace-octet (octets place octet)
  (let ((changed (copy-seq octets)))
    (setf (aref changed place) octet)
    changed))

(defun list-end-changes (level hinted)
  (let* ((room (hinted-room hinted))
         (tail (write-hints (hinted-rows hinted) room))
         (above-second (1+ (aref tail (1+ room)))))
    (list (refuse-hints level "an end that falls" hinted (replace-octet tail room above-second))
          (refuse-hints level "an end above the room" hinted
                        (replace-octet tail (1- (length tail)) (1+ room))))))

(defun list-other-hints (level)
  (let ((hinted (sign-until level "hints" (lambda (sizes) (>= (reduce #'min sizes) 2)))))
    (append (list (accept-hints level "hints" hinted))
            (list-row-changes level hinted)
            (list-rest-changes level hinted)
            (list-end-changes level hinted))))

(defun list-lonely-hints (level)
  "A row with one hint, and that hint twice, which no other part of the check notices."
  (let* ((hinted (sign-until level "lonely" (lambda (sizes) (member 1 sizes))))
         (twice (loop for row in (hinted-rows hinted)
                      collect (if (= (length row) 1)
                                  (join-octets row row)
                                  row))))
    (list (accept-hints level "lonely hint" hinted)
          (refuse-hints level "lonely hint twice" hinted
                        (write-hints twice (hinted-room hinted))))))

(provide :lattice-hints)
