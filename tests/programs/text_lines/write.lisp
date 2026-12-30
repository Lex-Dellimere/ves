;;;; Works out expected.txt with the exact numbers of Common Lisp.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "../shared/expected" "line")

(defpackage :text-lines
  (:use :cl :ves-base :ves-expected :bounded-line))

(in-package :text-lines)

(defun draw-word (noise)
  (let ((high (draw-noise noise)))
    (logior (ash high 16) (draw-noise noise))))

(defun draw-long (noise)
  (let ((high (draw-word noise)))
    (logior (ash high 32) (draw-word noise))))

(defun write-pointed (value places)
  "The value with so many places after the point. Halves go to the even digit."
  (let ((steps (round (* value (expt 10 places)))))
    (multiple-value-bind (whole part) (truncate (abs steps) (expt 10 places))
      (format nil "~:[~;-~]~D~:[~;.~v,'0D~]" (minusp steps) whole (plusp places) places part))))

(defun sum-letters (total text)
  (loop for byte across (encode-text text)
        do (setf total (mix-by-31 total byte)))

  total)

(defun build-whole-line (noise)
  (let* ((drawn (draw-long noise))
         (raw (ash drawn (- (logand (draw-noise noise) 63))))
         (line (make-line :size 24)))
    (add-number line (format nil "~D" (read-signed raw 64)))
    (add-text line "|")
    (add-number line (format nil "~D" raw))
    (add-text line "|")
    (add-number line (format nil "~v,'0X" (1+ (logand (draw-noise noise) 15)) raw))

    line))

(defun build-decimal-line (noise)
  (let* ((drawn (read-signed (draw-long noise) 64))
         (value (ash drawn (- (logand (draw-noise noise) 63))))
         (line (make-line :size 60))
         (places (mod (draw-noise noise) 10)))
    (add-number line (write-pointed (/ value (expt 10 places)) places))
    (add-text line "|")

    (let ((steps (read-signed (draw-word noise) 32)))
      (add-number line (write-pointed (/ steps 65536) (mod (draw-noise noise) 10))))

    line))

(defun build-float-line (noise)
  (let* ((raw (draw-word noise))
         (bits (if (<= (logand raw #x7FFFFFFF) #x5F7FFFFF) raw 0))
         (value (rational (sb-kernel:make-single-float (read-signed bits 32))))
         (line (make-line :size 40)))
    (add-number line (write-pointed value (mod (draw-noise noise) 10)))

    line))

(defun sum-lines (noise &key build rounds rarity one-name all-name)
  "The lines that are shown for so many built lines, and the sum of all of them."
  (let ((total 0)
        (line nil)
        (shown nil))
    (dotimes (i rounds)
      (setf line (funcall build noise))
      (setf total (sum-letters total (line-text line)))

      (when (zerop (logand (draw-noise noise) rarity))
        (push (format nil "~A ~D ~A" one-name total (line-text line)) shown)))

    (values (reverse shown) total (format nil "~A ~D ~A" all-name total (line-text line)))))

(defun write-ties (total)
  "The last line: the sum of the floats with values halfway between two texts."
  (let ((line nil))
    (dolist (tie '(1/2 3/2 -5/2 1/8 3/8 -2097153/2))
      (dotimes (places 4)
        (setf line (make-line :size 40))
        (add-number line (write-pointed tie places))
        (setf total (sum-letters total (line-text line)))))

    (format nil "floats ~D ~A" total (line-text line))))

(defun write-wholes (noise)
  (multiple-value-bind (shown total last-line)
      (sum-lines noise
                 :build #'build-whole-line
                 :rounds 400
                 :rarity 31
                 :one-name "whole"
                 :all-name "wholes")
    (declare (ignore total))

    (append shown (list last-line))))

(defun write-decimals (noise)
  (multiple-value-bind (shown total last-line)
      (sum-lines noise
                 :build #'build-decimal-line
                 :rounds 400
                 :rarity 31
                 :one-name "decimal"
                 :all-name "decimals")
    (declare (ignore total))

    (append shown (list last-line))))

(defun write-floats (noise)
  (multiple-value-bind (shown total)
      (sum-lines noise
                 :build #'build-float-line
                 :rounds 2000
                 :rarity 63
                 :one-name "float"
                 :all-name "floats")
    (append shown (list (write-ties total)))))

(defun main ()
  (let* ((noise (make-noise :state 7))
         (wholes (write-wholes noise))
         (decimals (write-decimals noise))
         (floats (write-floats noise)))
    (write-expected (this-folder) (append wholes decimals floats))

    0))

(run-driver #'main :about "Writes expected.txt of this program.")
