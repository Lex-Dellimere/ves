;;;; Builds a program for the board of a clock and runs it in QEMU at the speed of the clock.

(defpackage :interrupts-running
  (:use :cl :ves-base :interrupts-boards)
  (:export #:build-on-board #:run-on-board))

(in-package :interrupts-running)

(defparameter *seconds-of-a-build* 60)

(defparameter *seconds-of-a-run* 60)

(defun print-settings (board proof fault-limit)
  (format nil "~a
build: Project = Project {
    entry = \"src/main.ves\",
    board = ~a,
    regions = [flash, sram],
    proof = ~a,
    faults = Restart { limit = ~d, within = 1s, then = Exit },
}
"
          (board-regions board) (board-name board) proof fault-limit))

(defun describe-failed-build (outcome)
  "What the compiler says, or that its time ran out."
  (if (outcome-timed-out outcome)
      (format nil "the build ran out of time after ~d seconds" *seconds-of-a-build*)
      (format nil "refused: ~{~a~^ ~}"
              (loop for line in (split-lines (outcome-output outcome))
                    repeat 2
                    collect line))))

(defun build-on-board (compiler folder board text &key (proof "Flow") (fault-limit 0))
  "NIL when the program is there, or what stopped the build."
  (write-text (join-path folder "build.ves") (print-settings board proof fault-limit))
  (write-text (join-path folder "src" "main.ves") text)

  (let ((outcome (run-program (list compiler folder)
                              :stack :unlimited
                              :join-errors t
                              :seconds *seconds-of-a-build*)))
    (unless (is-file (join-path folder "build" "program"))
      (describe-failed-build outcome))))

(defun list-logged-lines (printed)
  "The lines of the program without what the log puts in front of them."
  (loop for whole-line in (split-lines printed)
        for line = (string-right-trim '(#\Return) whole-line)
        unless (or (string= line "") (starts-with "qemu" line))
          collect line))

(defun run-on-board (folder clock)
  "The lines that the program logs."
  (let* ((speed (format nil "shift=~d,sleep=off" (clock-speed clock)))
         (words (append (board-runner (clock-board clock))
                        (list "-icount" speed "-kernel" (join-path folder "build" "program")))))
    (list-logged-lines
     (outcome-output (run-program words :join-errors t :seconds *seconds-of-a-run*)))))
