;;;; Sums over lists on Arm64: as vector loops, as plain loops, and as Common Lisp works them out.

;; RUN names the program that runs them, qemu-aarch64 when left out. SEED changes the items. PARTS
;; names some parts only, such as PARTS=random,given.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(defpackage :arm64-list-sums
  (:use :cl :ves-base))

(in-package :arm64-list-sums)

(ves-loader:load-parts "sums/model" "sums/part" "sums/sources" "sums/length_parts"
                       "sums/pressed_parts" "sums/random_lines" "sums/random_part" "sums/runs")

(defun list-parts ()
  (append (list (make-given-part) (make-crowded-part) (make-far-part) (make-random-part))
          (loop for kind in *kinds*
                collect (make-known-part kind))
          (list (make-distant-part "u8") (make-distant-part "i64"))
          (loop for kind in *kinds*
                collect (make-fault-part kind))))

(defun choose-parts (parts)
  (let ((chosen (environment-text "PARTS")))
    (if chosen
        (let ((names (split-text chosen ",")))
          (remove-if-not (lambda (part) (member (part-name part) names :test #'string=)) parts))
        parts)))

(defun main ()
  (with-work-folder (folder)
    (let* ((parts (choose-parts (list-parts)))
           (failed (count-failed-programs parts folder)))
      (if (or (plusp failed) (null parts))
          (print-line "~D programs failed" failed)
          (print-line "all sums are right"))

      (if (and parts (zerop failed)) 0 1))))

(run-driver #'main
            :about "Compares sums over lists on Arm64 with what Common Lisp works out.")
