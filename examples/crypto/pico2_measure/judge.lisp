;;;; Judges a run of the program on a Pico 2, from its serial port or from a kept log.

(require :base (merge-pathnames "judge/base.lisp" *load-truename*))
(require :board-port (merge-pathnames "judge/board_port.lisp" *load-truename*))
(require :board-log (merge-pathnames "judge/board_log.lisp" *load-truename*))
(require :results (merge-pathnames "judge/results.lisp" *load-truename*))
(require :verdict (merge-pathnames "judge/verdict.lisp" *load-truename*))

(defpackage :judge-board
  (:use :cl :ves-base :board-port :board-log :results :verdict))

(in-package :judge-board)

(defun note-blocks (count)
  "Counts on one line how much has come."
  (format *error-output* "~C~D KiB read" #\Return count)
  (finish-output *error-output*))

(defun read-board (path folder)
  "The lines of the board, which are kept at once."
  (let ((lines (read-port path "the end" #'note-blocks)))
    (terpri *error-output*)
    (keep-lines lines folder)

    lines))

(defun read-source (path folder)
  (cond ((not (probe-file path))
         (error "~A is not there: is the program on the board?" path))
        ((is-port path) (read-board path folder))
        (t (split-lines (read-text path)))))

(defun print-board (facts)
  (format t "clock ~D MHz, chip 0x~(~8,'0x~), ~D degrees~%"
          (round (find-number "clock" facts) 1000000) (find-number "chip" facts)
          (round (find-warmth facts))))

(defun main (&key keep words)
  (let ((log (read-board-log (read-source (or (first words) "/dev/ttyACM0") keep))))
    (unless (board-log-facts log)
      (error "the board went away before its first line"))

    (print-board (board-log-facts log))
    (keep-facts log keep)
    (keep-noise log keep)

    (let ((is-good (every #'identity (judge-log log))))
      (format t (if is-good
                    "~%everything is as it should be~%"
                    "~%please pass the folder on to the crypto work~%"))
      (format t "the results are in ~A~%" keep)

      (if is-good 0 1))))

(run-driver #'main
            :about "Judges a run of the program on a Pico 2."
            :words "the port of the board, /dev/ttyACM0 if there is none, or a kept log"
            :options '(("--keep FOLDER" :text "pico2_results" "where the results go")))
