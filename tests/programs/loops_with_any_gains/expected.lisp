;;;; Works out expected.txt of this program with a model of the loop in exact numbers.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "../shared/expected" "loop")

(defpackage :loops-with-any-gains
  (:use :cl :ves-base :ves-expected :gain-loop))

(in-package :loops-with-any-gains)

(defstruct kind
  make
  low
  high
  fit
  raw)

(defun round-to-scale (scale)
  (lambda (value)
    (/ (round (* value scale)) scale)))

(defun truncate-value (value)
  (values (truncate value)))

(defun list-kinds ()
  (list (make-kind :make (lambda (noise) (read-signed noise 16))
                   :low 0
                   :high 1000
                   :fit (round-to-scale 1)
                   :raw #'truncate-value)
        (make-kind :make (lambda (noise) (read-signed noise 32))
                   :low -100
                   :high 100
                   :fit (round-to-scale 1)
                   :raw #'truncate-value)
        (make-kind :make (lambda (noise) (/ (read-signed noise 32) one-step))
                   :low -7/2
                   :high 49/4
                   :fit (round-to-scale one-step)
                   :raw (lambda (value) (truncate-value (* value one-step))))
        (make-kind :make (lambda (noise)
                           (make-single (* (make-single (read-signed noise 32))
                                           (make-single 0.00001d0))))
                   :low -1
                   :high 1
                   :fit #'make-single
                   :raw #'read-single-bits)
        (make-kind :make #'identity
                   :low 0
                   :high (1- (ash 1 32))
                   :fit (round-to-scale 1)
                   :raw #'truncate-value)))

(defun sum-run (kind noise total)
  "One loop over 30 turns. Returns the noise and the sum after it."
  (let* ((loop-state (start-loop noise (kind-low kind) (kind-high kind) (kind-fit kind)))
         (measured (funcall (kind-make kind) noise))
         (wanted measured))
    (loop for turn from 1 to 30
          do (setf noise (shift-noise noise))
             (case (mod turn 10)
               (0 (setf wanted (funcall (kind-make kind) noise)))
               (5 (setf wanted measured))
               (9 (restart-loop loop-state)))

             (when (logtest noise #x300)
               (setf measured (funcall (kind-make kind) noise)))

             (let ((given (step-loop loop-state wanted measured)))
               (setf total (mix-by-prime total
                                         (ash (read-sum loop-state) -32)
                                         (read-sum loop-state)
                                         (funcall (kind-raw kind) given)))))

    (values noise total)))

(defun sum-kind (seed kind)
  (let ((noise seed)
        (total #x811C9DC5))
    (dotimes (run 200 total)
      (multiple-value-setq (noise total) (sum-run kind (shift-noise noise) total)))))

(defun main ()
  (let ((sums (loop for seed from 1
                    for kind in (list-kinds)
                    collect (sum-kind seed kind))))
    (write-expected (this-folder) (list (format nil "~{~D ~}" sums)))

    0))

(run-driver #'main :about "Writes expected.txt of this program.")
