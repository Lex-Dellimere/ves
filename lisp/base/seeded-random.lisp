;;;; Random numbers, the same as those of random.Random of Python for the same seed.

(defpackage :ves-base/seeded-random
  (:use :cl :ves-base/buckets :ves-base/mersenne-twister)
  (:export #:chance #:make-chance #:draw-fraction #:draw-bits #:draw-bytes #:draw-below
           #:draw-range #:draw-inclusive #:choose #:choose-many #:choose-some #:shuffle))

(in-package :ves-base/seeded-random)

(defun draw-fraction (chance)
  "random(): from 0 to below 1, in steps of 2^-53."
  (let ((upper (ash (draw-word chance) -5))
        (lower (ash (draw-word chance) -6)))
    (/ (coerce (+ (* upper (expt 2 26)) lower) 'double-float) (expt 2 53))))

(defun draw-bits (chance count)
  "getrandbits(count): a number below 2^count."
  (loop for shift from 0 below count by 32
        for wanted = (min 32 (- count shift))
        sum (ash (ash (draw-word chance) (- wanted 32)) shift)))

(defun draw-bytes (chance size)
  "randbytes(size)."
  (let ((bytes (make-bytes size)))
    (loop for start from 0 below size by 4
          for wanted = (min 4 (- size start))
          for word = (ash (draw-word chance) (* 8 (- wanted 4)))
          do (dotimes (index wanted)
               (setf (aref bytes (+ start index)) (ldb (byte 8 (* 8 index)) word))))

    bytes))

(defun draw-below (chance limit)
  "randrange(limit): a whole number from 0 up to the one before the limit."
  (check-type limit (integer 1))

  (loop with width = (integer-length limit)
        for number = (draw-bits chance width)
        when (< number limit)
          return number))

(defun draw-range (chance first limit &optional (step 1))
  "randrange(first, limit, step): the limit itself never comes."
  (+ first (* step (draw-below chance (ceiling (- limit first) step)))))

(defun draw-inclusive (chance first last)
  "randint(first, last): the last may come too."
  (draw-range chance first (1+ last)))

(defun choose (chance items)
  "choice(items)."
  (elt items (draw-below chance (length items))))

(defun add-up (weights)
  (loop for weight in (coerce weights 'list)
        sum weight into total
        collect total))

(defun choose-by-weight (chance items limits total)
  (let ((mark (* (draw-fraction chance) total)))
    (elt items (min (count-if (lambda (limit) (<= limit mark)) limits) (1- (length items))))))

(defun choose-many (chance items count &optional weights)
  "choices(items, weights, k=count): a list, in which an item may come again.
A weight is a whole number or a double float."
  (assert (every (lambda (weight) (typep weight '(or integer double-float))) weights))

  (if weights
      (let* ((limits (add-up weights))
             (total (coerce (first (last limits)) 'double-float)))
        (loop repeat count
              collect (choose-by-weight chance items limits total)))
      (loop with size = (coerce (length items) 'double-float)
            repeat count
            collect (elt items (floor (* (draw-fraction chance) size))))))

(defun choose-from-pool (chance items count)
  "Each choice leaves the pool, and the last item of the pool takes its place."
  (loop with pool = (coerce (copy-seq items) 'vector)
        for size downfrom (length pool)
        repeat count
        collect (let ((place (draw-below chance size)))
                  (prog1 (aref pool place)
                    (setf (aref pool place) (aref pool (1- size)))))))

(defun choose-apart (chance items count)
  "Draws again whenever a place comes a second time."
  (loop with taken = (make-hash-table)
        repeat count
        collect (loop for place = (draw-below chance (length items))
                      unless (gethash place taken)
                        return (progn
                                 (setf (gethash place taken) t)
                                 (elt items place)))))

(defun find-pool-limit (count)
  "Up to this many items Python takes the way with the pool."
  (if (> count 5)
      (+ 21 (loop for size = 1 then (* 4 size)
                  when (>= size (* 3 count))
                    return size))
      21))

(defun choose-some (chance items count)
  "sample(items, count): a list, in which each item comes at most once."
  (assert (<= 0 count (length items)))

  (if (<= (length items) (find-pool-limit count))
      (choose-from-pool chance items count)
      (choose-apart chance items count)))

(defun shuffle (chance items)
  "shuffle(items), but as a new list or vector."
  (let ((mixed (coerce (copy-seq items) 'vector)))
    (loop for index from (1- (length mixed)) downto 1
          do (rotatef (aref mixed index) (aref mixed (draw-below chance (1+ index)))))

    (if (listp items)
        (coerce mixed 'list)
        mixed)))
