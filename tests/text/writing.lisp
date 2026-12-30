;;;; How a number is written: the shortest decimal that reads back as it.

(in-package :text-expected)

(defun make-zeros (count)
  (make-string count :initial-element #\0))

(defun lay-out (is-minus digits point)
  (let ((sign (if is-minus "-" ""))
        (count (length digits)))
    (cond ((not (<= -3 point 16))
           (format nil "~A~A~@[.~A~]e~D"
                   sign (subseq digits 0 1) (and (> count 1) (subseq digits 1)) (1- point)))
          ((<= point 0)
           (format nil "~A0.~A~A" sign (make-zeros (- point)) digits))
          ((>= point count)
           (format nil "~A~A~A.0" sign digits (make-zeros (- point count))))
          (t
           (format nil "~A~A.~A" sign (subseq digits 0 point) (subseq digits point))))))

(defun find-top (size)
  "The least power of ten above the size."
  (let ((top 0))
    (loop while (<= (expt 10 top) size)
          do (incf top))

    (loop while (> (expt 10 (1- top)) size)
          do (decf top))

    top))

(defun cut-zeros (digits)
  (string-right-trim "0" digits))

(defun is-nearer (one other size unit)
  "Whether the first is nearer the size, or as near and even in the unit, or else smaller."
  (let ((one-distance (abs (- one size)))
        (other-distance (abs (- other size)))
        (one-parity (mod (round (/ one unit)) 2))
        (other-parity (mod (round (/ other unit)) 2)))
    (cond ((/= one-distance other-distance) (< one-distance other-distance))
          ((/= one-parity other-parity) (< one-parity other-parity))
          (t (< one other)))))

(defun find-shortest (size is-right is-minus)
  (if (zerop size)
      (if is-minus "-0.0" "0.0")
      (let ((top (find-top size)))
        (loop for count from 1 below 60
              for unit = (expt 10 (- top count))
              for near = (list (* (floor size unit) unit) (* (1+ (floor size unit)) unit))
              for good = (remove-if-not (lambda (number)
                                          (and (plusp number) (funcall is-right number)))
                                        near)
              when good
                return (let* ((best (first (sort good
                                                 (lambda (one other)
                                                   (is-nearer one other size unit)))))
                              (digits (format nil "~D" (truncate (/ best unit)))))
                         (lay-out is-minus
                                  (cut-zeros digits)
                                  (- (+ (length digits) top) count)))))))

(defun write-float (raw bits least top width)
  (let* ((size (logand raw (1- (ash 1 (1- width)))))
         (field (ash size (- (1- bits))))
         (part (logand size (1- (ash 1 (1- bits)))))
         (value (* (+ part (if (plusp field) (ash 1 (1- bits)) 0))
                   (expt 2 (+ least (max field 1) -1)))))
    (find-shortest value
                   (lambda (number)
                     (eql (find-float-bits number bits least top) size))
                   (= 1 (ash raw (- (1- width)))))))

(defun write-steps (steps scale)
  "The decimal with the fewest places that rounds to the steps, and of those the nearest."
  (if (zerop steps)
      "0.0"
      (loop with size = (/ (abs steps) (expt 2 scale))
            for places from 0
            for whole = (round (* size (expt 10 places)))
            when (and (plusp whole)
                      (= (round (* (/ whole (expt 10 places)) (expt 2 scale))) (abs steps)))
              return (let ((digits (format nil "~D" whole)))
                       (lay-out (minusp steps) (cut-zeros digits) (- (length digits) places))))))
