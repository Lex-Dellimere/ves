;;;; The items of the lists and their sums, worked out in exact numbers.

(in-package :arm64-list-sums)

(defparameter *seed* (parse-integer (environment-text "SEED" "20261223")))

;; The widest comes first, so that a narrow sum finds old bytes in the vector registers.
(defparameter *kinds* '("i64" "u64" "i32" "u32" "i16" "u16" "i8" "u8"))

(defconstant list-room 65600)
(defconstant factor #x9E3779B97F4A7C15)

(defun take-long (value)
  (ldb (byte 64 0) value))

(defun find-width (kind)
  "The bytes of an item."
  (floor (parse-integer kind :start 1) 8))

(defun narrow-value (value kind)
  (let* ((bits (* (find-width kind) 8))
         (low (ldb (byte bits 0) value)))
    (if (and (char= (char kind 0) #\i) (logbitp (1- bits) low))
        (- low (ash 1 bits))
        low)))

(defun mix-index (index)
  (let* ((first-step (take-long (* (+ index *seed*) factor)))
         (second-step (take-long (* (logxor first-step (ash first-step -30))
                                    #xBF58476D1CE4E5B9)))
         (third-step (take-long (* (logxor second-step (ash second-step -27))
                                   #x94D049BB133111EB))))
    (logxor third-step (ash third-step -31))))

(defun sum-up-to (items kind)
  "A vector whose element at a place is the sum of the items before it."
  (let ((sums (make-array (1+ (length items)) :initial-element 0)))
    (loop for item across items
          for place from 0
          do (setf (aref sums (1+ place)) (+ (aref sums place) (narrow-value item kind))))

    sums))

(defparameter *items*
  (let ((items (make-array list-room)))
    (dotimes (index list-room items)
      (setf (aref items index) (mix-index index)))))

(defparameter *sums*
  (loop for kind in *kinds*
        collect (cons kind (sum-up-to *items* kind))))

(defun find-total (kind begin first-item count)
  (let ((sums (cdr (assoc kind *sums* :test #'string=))))
    (narrow-value (- (+ begin (aref sums (+ first-item count))) (aref sums first-item)) kind)))

(defun weigh-values (values first-sum second-sum)
  (+ (loop for value in values
           for at from 0
           sum (* value (1+ (* 2 at))))
     first-sum
     (* 3 second-sum)))
