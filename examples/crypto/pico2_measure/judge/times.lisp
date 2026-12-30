;;;; Judges whether the time of a function depends on its key.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :board-log (merge-pathnames "board_log.lisp" *load-truename*))

(defpackage :times
  (:use :cl :board-log)
  (:import-from :ves-base #:starts-with)
  (:export #:judge-times))

(in-package :times)

(defconstant +leak+ 4.5d0 "A t value from here on says that the time depends on the key.")

(defconstant +message-size+ 1024)

(defun find-mean (numbers)
  "The board counts its sums from the first run on."
  (+ (find-number "first" numbers)
     (/ (find-number "sum" numbers) (find-number "runs" numbers))))

(defun find-variance (numbers)
  (let* ((runs (find-number "runs" numbers))
         (distance (- (find-mean numbers) (find-number "first" numbers))))
    (max 0 (/ (- (find-number "squares" numbers) (* runs distance distance))
              (max 1 (1- runs))))))

(defun find-difference (timing)
  "The t value of Welch: how far two means lie apart, counted in their own uncertainty. nil stands
for means that differ without any uncertainty."
  (let* ((same (timing-same timing))
         (fresh (timing-fresh timing))
         (distance (- (find-mean same) (find-mean fresh)))
         (doubt (+ (/ (find-variance same) (find-number "runs" same))
                   (/ (find-variance fresh) (find-number "runs" fresh)))))
    (cond ((plusp doubt) (/ distance (sqrt (coerce doubt 'double-float))))
          ((zerop distance) 0d0)
          (t nil))))

(defun is-even (difference)
  (and difference
       (< (abs difference) +leak+)))

(defun find-smallest (timing)
  (min (find-number "smallest" (timing-same timing))
       (find-number "smallest" (timing-fresh timing))))

(defun find-largest (timing)
  (max (find-number "largest" (timing-same timing))
       (find-number "largest" (timing-fresh timing))))

(defun takes-message (timing)
  (some (lambda (start)
          (starts-with start (timing-name timing)))
        '("SHA" "ChaCha" "AES")))

(defun print-timing (timing difference hertz)
  (let ((mean (find-mean (timing-fresh timing))))
    (format t "~20A~12D~12D~12D~9,3F~:[     inf~;~:*~8,2F~]~
               ~:[  LOOK: the time depends on the key~;~]~%"
            (timing-name timing) (find-smallest timing) (find-largest timing) (round mean)
            (coerce (/ (* mean 1000) hertz) 'double-float) difference (is-even difference))

    (when (takes-message timing)
      (format t "~20T~,1F cycles a byte~%" (coerce (/ mean +message-size+) 'double-float)))))

(defun judge-timing (timing hertz)
  "Prints the times of one function and gives whether they tell nothing about its key."
  (cond ((find-number "squares" (timing-fresh timing))
         (let ((difference (find-difference timing)))
           (print-timing timing difference hertz)
           (is-even difference)))
        (t
         (format t "~20ALOOK: the board went away in the middle~%" (timing-name timing))
         nil)))

(defun judge-times (log)
  (format t "~%~20A~12@A~12@A~12@A~9@A~8@A~%" "function" "smallest" "largest" "mean" "ms" "t")

  (let* ((hertz (find-number "clock" (board-log-facts log)))
         (verdicts (loop for timing in (board-log-timings log)
                         collect (judge-timing timing hertz)))
         (is-good (every #'identity verdicts)))
    (format t (if is-good
                  "good: no time depends on the key~%"
                  "LOOK: a t value of 4.5 or more says that the time gives something away about ~
                   the key~%"))

    is-good))

(provide :times)
