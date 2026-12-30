;;;; Random loops for the vector lanes, on each size of lanes that this processor has.

(defpackage :lanes
  (:use :cl :ves-base :lanes-writer :lanes-text :lanes-model :lanes-judging)
  (:import-from :routines #:make-program)
  (:import-from :lanes-planted #:check-mistakes)
  (:export #:write-program #:judge-in-folder #:summarize #:check-planted))

(in-package :lanes)

(defun write-program (seed &key target &allow-other-keys)
  (let ((program (draw-lane-program seed)))
    (make-program :text (print-lane-program program (is-board (find-target target)))
                  :wanted (loop for (nil . value) in (work-out-program program)
                                collect (format nil "~d" value))
                  :proof "Flow"
                  :most-faults 2)))

(defun judge-in-folder (compiler folder seed &key target lanes &allow-other-keys)
  "A program that differs with any size is wrong, and broken when it does not even run."
  (let* ((own-target (find-target target))
         (found (try-program (make-bench :compiler compiler :target own-target)
                             (draw-lane-program seed)
                             folder
                             (choose-sizes own-target lanes))))
    (if found
        (let ((detail (format nil "~{~a~^;~}" (mapcar #'describe-found found))))
          (values (if (some #'found-loops found) :wrong :broken)
                  (string-trim " " detail)
                  found))
        (values :right "" nil))))

(defun summarize (notes)
  (declare (ignore notes))

  '())

(defun check-planted (compiler &key target jobs &allow-other-keys)
  (check-mistakes compiler (find-target target) (or jobs (count-default-jobs))))
