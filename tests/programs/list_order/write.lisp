;;;; Works out expected.txt with sorting and searching in lists of Common Lisp.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "../shared/expected")

(defpackage :list-order
  (:use :cl :ves-base :ves-expected))

(in-package :list-order)

(defstruct reading
  level
  sensor)

(defun sum-numbers (total numbers)
  (map nil (lambda (number)
             (setf total (mix-by-31 total number)))
       numbers)

  total)

(defun is-read-first (left right)
  "Whether left comes first: the higher level, and then the lower sensor."
  (or (> (reading-level left) (reading-level right))
      (and (= (reading-level left) (reading-level right))
           (< (reading-sensor left) (reading-sensor right)))))

(defun sum-readings (total readings)
  (dolist (reading (stable-sort (copy-list readings) #'is-read-first) total)
    (setf total (mix-by-31 total (mask-word (reading-level reading)) (reading-sensor reading)))))

(defun draw-short-reading (noise span)
  (let* ((level (read-signed (- (mod (draw-noise noise) span) 20) 16))
         (sensor (logand (draw-noise noise) 255)))
    (make-reading :level level :sensor sensor)))

(defun draw-items (noise span)
  "Up to 40 numbers, and as many readings."
  (let ((items nil)
        (readings nil))
    (dotimes (i (mod (draw-noise noise) 41))
      (push (mod (draw-noise noise) span) items)
      (push (draw-short-reading noise span) readings))

    (values (reverse items) (reverse readings))))

(defun sum-searches (total noise span items)
  "What five searches of the ordered items find."
  (dotimes (i 5 total)
    (let* ((wanted (mod (draw-noise noise) (+ span 2)))
           (first-place (count-if (lambda (item) (< item wanted)) items))
           (end-place (count-if (lambda (item) (<= item wanted)) items)))
      (setf total (mix-by-31 total
                             first-place
                             (if (plusp end-place) (nth (1- end-place) items) 70000)
                             (if (< end-place (length items)) (nth end-place items) 70000))))))

(defun sum-short-lists (noise)
  (let ((span (1+ (logand (draw-noise noise) 63))))
    (multiple-value-bind (items readings) (draw-items noise span)
      (let* ((more (loop repeat (mod (draw-noise noise) 10)
                         collect (draw-noise noise)))
             (is-fitting (<= (+ (length items) (length more)) 40))
             (ordered (sort (if is-fitting (append items more) items) #'<))
             (total (sum-numbers (if is-fitting 1 2) ordered)))
        (setf total (sum-searches total noise span ordered))

        (sum-readings (sum-numbers total (reverse ordered)) readings)))))

(defun sum-twenty-lists (noise)
  (let ((total 0))
    (dotimes (i 20 total)
      (setf total (mix-by-31 total (sum-short-lists noise))))))

(defun write-long-lists (noise shift)
  "The line for 600 numbers and 600 readings."
  (let ((many nil)
        (records nil))
    (dotimes (i 600)
      (push (ash (draw-noise noise) (- shift)) many)

      (let* ((level (read-signed (ash (draw-noise noise) (- shift)) 16))
             (sensor (logand (draw-noise noise) 255)))
        (push (make-reading :level level :sensor sensor) records)))

    (setf many (sort many #'<))

    (let ((up (sum-numbers 0 many)))
      (format nil "~D ~D ~D ~D " up up (sum-numbers 0 (reverse many))
              (sum-readings 0 (reverse records))))))

(defun main ()
  (let* ((noise (make-noise :state 5))
         (short-lines (loop repeat 30
                            collect (format nil "~D " (sum-twenty-lists noise))))
         (long-lines (loop for shift below 16
                           collect (write-long-lists noise shift))))
    (write-expected (this-folder) (append short-lines long-lines))

    0))

(run-driver #'main :about "Writes expected.txt of this program.")
