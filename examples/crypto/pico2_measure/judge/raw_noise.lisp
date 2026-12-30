;;;; Judges the raw noise of the board, each start of its unit and how long a checked read takes.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :board-log (merge-pathnames "board_log.lisp" *load-truename*))
(require :entropy (merge-pathnames "entropy.lisp" *load-truename*))

(defpackage :raw-noise
  (:use :cl :board-log :entropy)
  (:export #:judge-noise))

(in-package :raw-noise)

(defconstant +group-bits+ 192)
(defconstant +start-words+ 36 "What the board reads after each start of the unit.")
(defconstant +start-bits+ 1000 "How many bits of them the test of restarts takes.")
(defconstant +least-entropy+ 0.1d0)
(defconstant +long-read+ 400000)
(defconstant +allowed-mistakes+ 0.01d0)

(defparameter *restarted-setting* '(0 25)
  "The chain and the distance with which the unit starts again and again.")

(defun read-number (name sample)
  (find-number name (sample-facts sample)))

(defun is-whole (sample)
  (eql (read-number "whole" sample) 1))

(defun read-setting (sample)
  (list (read-number "chain" sample) (read-number "distance" sample)))

(defun list-samples (kind log)
  (remove kind (board-log-samples log) :key #'sample-kind :test-not #'string=))

;;; Streams

(defun print-stream-lines (sample bits entropy)
  (multiple-value-bind (distance likeness) (find-echo bits)
    (format t "chain ~D distance ~4D: ~6,2F% ones, ~,3F bits of entropy a bit, echo ~,3F at ~D, ~
               a look every ~,1F cycles, longest gap ~D cycles~:[, NOT WHOLE~;~]~%"
            (read-number "chain" sample) (read-number "distance" sample)
            (/ (* 100d0 (count-ones bits)) (length bits)) entropy likeness distance
            (/ (read-number "least" sample) (coerce +group-bits+ 'double-float))
            (read-number "most" sample) (is-whole sample))))

(defun judge-stream (sample)
  "Prints what the noise of one setting is like and gives the entropy of a bit."
  (let* ((bits (unpack-bits (sample-words sample)))
         (entropy (min (estimate-most-common bits) (estimate-markov bits))))
    (print-stream-lines sample bits entropy)

    entropy))

;;; Starts

(defun list-rows (words starts)
  "The first bits after each start."
  (loop for start below starts
        for place = (* start +start-words+)
        collect (subseq (unpack-bits (subseq words place (+ place +start-words+)))
                        0 +start-bits+)))

(defun list-columns (rows)
  "The bits with the same place after each start."
  (loop for place below +start-bits+
        collect (map 'bits (lambda (row)
                             (aref (the bits row) place))
                     rows)))

(defun count-most-common (bits)
  (let ((ones (count-ones bits)))
    (max ones (- (length bits) ones))))

(defun find-worst (lines)
  "How often the line with the largest share of one value has it, and its length."
  (loop with worst = 0
        with worst-line = (first lines)
        for line in lines
        for share = (/ (count-most-common line) (length line))
        when (> share worst)
          do (setf worst share)
             (setf worst-line line)
        finally (return (values (count-most-common worst-line) (length worst-line)))))

(defun judge-restarts (sample entropy)
  "Section 3.1.4.3 of SP 800-90B: no row and no column repeats one value too often."
  (let* ((starts (read-number "starts" sample))
         (rows (list-rows (sample-words sample) starts))
         (limit (/ +allowed-mistakes+ (+ starts +start-bits+))))
    (multiple-value-bind (count size) (find-worst (append rows (list-columns rows)))
      (let ((is-good (>= (find-chance-of size (expt 2d0 (- entropy)) count) limit)))
        (format t "~D starts of the unit: the worst line has ~D equal bits of ~D, ~
                   ~:[LOOK: too many~;as it should~]~%"
                starts count size is-good)

        (and is-good (is-whole sample))))))

;;; Reads with the checks of the unit switched on

(defun judge-checked (sample)
  (let* ((spans (sort (copy-seq (sample-words sample)) #'<))
         (count (length spans)))
    (format t "checks on: a read takes ~D cycles at least, ~D in the middle, ~D at most, ~
               and ~D of ~D took over 400,000~%"
            (aref spans 0) (aref spans (floor count 2)) (aref spans (1- count))
            (count-if (lambda (span) (> span +long-read+)) spans) count)
    (format t "  a check failed: resembles itself ~D, blocks repeat ~D, bits repeat ~D, ~
               nothing came ~D~%"
            (read-number "similar" sample) (read-number "blocks" sample)
            (read-number "bits" sample) (read-number "late" sample))

    (zerop (read-number "late" sample))))

(defun find-entropy (setting settings entropies)
  "One bit for a setting that was not measured."
  (loop for known in settings
        for entropy in entropies
        when (equal known setting)
          return entropy
        finally (return 1d0)))

(defun judge-noise (log)
  (format t "~%raw noise, every check of the unit off~%")

  (let* ((streams (list-samples "stream" log))
         (entropies (mapcar #'judge-stream streams))
         (best (reduce #'max entropies :initial-value 0d0))
         (restarted (find-entropy *restarted-setting* (mapcar #'read-setting streams) entropies))
         (verdicts (append (mapcar #'is-whole streams)
                           (loop for sample in (list-samples "restarts" log)
                                 collect (judge-restarts sample restarted))
                           (mapcar #'judge-checked (list-samples "checked" log))))
         (is-good (and (every #'identity verdicts)
                       (>= best +least-entropy+))))
    (if is-good
        (format t "good: the best setting gives ~,3F bits of entropy a bit~%" best)
        (format t "LOOK: the noise is not what the library needs, see the lines above~%"))

    is-good))

(provide :raw-noise)
