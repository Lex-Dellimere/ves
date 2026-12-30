;;;; Works out expected.txt with a hash table of Common Lisp and its keys in their order.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "../shared/expected")

(defpackage :maps-and-sets
  (:use :cl :ves-base :ves-expected))

(in-package :maps-and-sets)

(defconstant map-size 9)

(defstruct ordered-map
  (values (make-hash-table))
  (order (make-array map-size :fill-pointer 0)))

(defun put-key (map key value)
  "1 if the value is kept, 2 if the map is full."
  (cond ((and (not (gethash key (ordered-map-values map)))
              (= (length (ordered-map-order map)) map-size))
         2)
        (t
         (unless (gethash key (ordered-map-values map))
           (vector-push key (ordered-map-order map)))

         (setf (gethash key (ordered-map-values map)) value)

         1)))

(defun remove-key (map key)
  "Takes the key out, and the last key takes its place."
  (when (remhash key (ordered-map-values map))
    (let* ((order (ordered-map-order map))
           (last-key (vector-pop order)))
      (unless (= last-key key)
        (setf (aref order (position key order)) last-key)))))

(defun run-steps (noise map has-values)
  (let ((total 0))
    (dotimes (i 200 total)
      (let* ((key (mod (draw-noise noise) 16))
             (value (if has-values (draw-noise noise) 1))
             (kind (mod (draw-noise noise) 8)))
        (cond ((<= kind 3)
               (let ((is-kept (put-key map key value)))
                 (setf total (mix-by-31 total is-kept is-kept))))
              ((<= kind 5)
               (let ((found (gethash key (ordered-map-values map) (if has-values 77 2))))
                 (setf total (mix-by-31 total found found))))
              (t
               (remove-key map key)
               (setf total (mix-by-31 total (length (ordered-map-order map))))))))))

(defun list-pairs (map)
  (loop for key across (ordered-map-order map)
        append (list key (gethash key (ordered-map-values map)))))

(defun sum-twice (total numbers)
  (apply #'mix-by-31 total (append numbers numbers)))

(defun write-round (noise held seen)
  "The line for 200 steps of the map and 200 of the set."
  (let* ((held-sum (sum-twice (run-steps noise held t) (list-pairs held)))
         (held-count (length (ordered-map-order held)))
         (seen-steps (run-steps noise seen nil))
         (seen-sum (sum-twice seen-steps (coerce (ordered-map-order seen) 'list))))
    (format nil "~D ~D ~D ~D " held-sum held-count seen-sum (length (ordered-map-order seen)))))

(defun main ()
  (let* ((noise (make-noise :state 3))
         (held (make-ordered-map))
         (seen (make-ordered-map))
         (lines (loop repeat 40
                      collect (write-round noise held seen))))
    (write-expected (this-folder) lines)

    0))

(run-driver #'main :about "Writes expected.txt of this program.")
