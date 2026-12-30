;;;; Works out expected.txt of this program with a model of the filters in exact numbers.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "../shared/expected" "kinds")

(defpackage :filters-of-readings
  (:use :cl :ves-base :ves-expected :reading-kinds))

(in-package :filters-of-readings)

(defstruct low-pass
  share
  (value nil))

(defun step-low-pass (filter kind reading)
  (let ((wanted (* (count-steps reading) 4096)))
    (if (low-pass-value filter)
        (incf (low-pass-value filter)
              (ash (* (- wanted (low-pass-value filter)) (low-pass-share filter)) -16))
        (setf (low-pass-value filter) wanted))

    (round-to-kind kind (/ (ash (1+ (ash (low-pass-value filter) -11)) -1) 65536))))

(defun find-median (kind recent size)
  "The median of the newest size readings. recent: the newest reading first."
  (let ((ordered (sort (subseq recent 0 (min size (length recent))) #'<)))
    (read-raw kind (nth (floor (1- (length ordered)) 2) ordered))))

(defun find-mean (kind recent size)
  (let ((steps (mapcar #'count-steps (subseq recent 0 (min size (length recent))))))
    (read-raw kind (round-to-kind kind (/ (truncate (reduce #'+ steps) (length steps)) 65536)))))

(defstruct stream-sums
  (turn 0)
  (whole 0)
  (part 0)
  (least nil)
  (greatest nil))

(defun add-reading (sums reading)
  (let ((steps (count-steps reading)))
    (incf (stream-sums-turn sums))
    (incf (stream-sums-whole sums) (ash steps -16))
    (incf (stream-sums-part sums) (logand steps #xFFFF))
    (setf (stream-sums-least sums) (min reading (or (stream-sums-least sums) reading)))
    (setf (stream-sums-greatest sums) (max reading (or (stream-sums-greatest sums) reading)))))

(defun find-mean-of-all (kind sums)
  (let* ((turn (stream-sums-turn sums))
         (near (truncate (stream-sums-whole sums) turn))
         (rest (+ (* (- (stream-sums-whole sums) (* near turn)) 65536) (stream-sums-part sums))))
    (read-raw kind (round-to-kind kind (/ (+ (* near 65536) (truncate rest turn)) 65536)))))

(defun sum-stream (kind sums reading)
  (add-reading sums reading)

  (mix-by-prime 0
                (read-raw kind (stream-sums-least sums))
                (read-raw kind (stream-sums-greatest sums))
                (find-mean-of-all kind sums)))

(defun sum-kind (seed kind)
  (let ((quick (make-low-pass :share (round (* 0.3d0 65536))))
        (slow (make-low-pass :share (round (* 0.001d0 65536))))
        (sums (make-stream-sums))
        (recent nil)
        (noise seed)
        (total #x811C9DC5))
    (loop for turn from 1 to 1500
          do (setf noise (shift-noise noise))
             (let* ((reading (if (zerop (mod turn 4)) 0 (make-reading kind noise)))
                    (stream (sum-stream kind sums reading)))
               (push reading recent)
               (setf recent (subseq recent 0 (min 8 (length recent))))
               (setf total (mix-by-prime total
                                         (read-raw kind (step-low-pass quick kind reading))
                                         (read-raw kind (step-low-pass slow kind reading))
                                         (find-median kind recent 3)
                                         (find-median kind recent 8)
                                         (find-mean kind recent 4)
                                         (find-mean kind recent 7)
                                         (find-median kind recent 1)
                                         (find-mean kind recent 1)
                                         stream))))

    total))

(defun main ()
  (let ((sums (loop for seed from 1
                    for kind in (list-kinds)
                    collect (sum-kind seed kind))))
    (write-expected (this-folder) (list (format nil "~{~D ~}" sums)))

    0))

(run-driver #'main :about "Writes expected.txt of this program.")
