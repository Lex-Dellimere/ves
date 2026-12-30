;;;; Holds the depth of the stack of a run to the figure of ves report.

(defpackage :deepest-judging
  (:use :cl :ves-base :ves-base/json :boards :reports :levels-text :levels-model
        :deepest-stack)
  (:export #:judge-depth))

(in-package :deepest-judging)

(defun judge-figure (compiler folder board)
  "The verdict on a built program, and the share of its figure that it uses."
  (let* ((report (read-report compiler folder))
         (room (find-json report "stack" "room"))
         (whole (find-json report "stack" "whole"))
         (label (find-json report "stack" "label"))
         (used (- (+ (board-fault-room board) room) (find-deepest-word folder board))))
    (if (and (<= used whole) (equal label "proven"))
        (values :right "" (/ used whole))
        (values :wrong (format nil "used ~d bytes, and the figure is ~d, ~a" used whole label)
                nil))))

(defun judge-depth (compiler folder board plan)
  "A program that the model finds too long, or that the compiler refuses, is left out."
  (let ((lines (board-lines board)))
    (if (or (null (nth-value 1 (run-core (make-core plan lines))))
            (build-on-board compiler folder board (print-plan plan lines)))
        (values :skipped "" nil)
        (judge-figure compiler folder board))))
