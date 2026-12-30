;;;; Finds in the lines of the board the facts about it, the times of functions and the raw noise.

(require :base (merge-pathnames "base.lisp" *load-truename*))

(defpackage :board-log
  (:use :cl)
  (:import-from :ves-base #:starts-with #:split-words)
  (:import-from :ves-base/patterns #:find-matches #:match-whole)
  (:export #:board-log #:board-log-facts #:board-log-timings #:board-log-samples
           #:board-log-has-agreed #:board-log-has-ended #:read-board-log
           #:timing #:timing-name #:timing-same #:timing-fresh
           #:sample #:sample-kind #:sample-facts #:sample-words #:find-number))

(in-package :board-log)

(defstruct (timing (:constructor make-timing (name)))
  "same and fresh hold the named numbers of the runs with one key and with new keys."
  name (same '()) (fresh '()))

(defstruct (sample (:constructor make-sample (kind facts)))
  "Noise from the unit. The words of a sample of the kind checked are cycles of reads."
  kind facts (words '()) has-ended)

(defstruct board-log
  "has-agreed says whether the hash unit gave the digest of the software. runs says to which runs
of the last function the next numbers belong."
  (facts '()) has-agreed has-ended (timings '()) runs (samples '()))

(defun read-numbers (line)
  "Pairs of a word and the number behind it. The board writes true as 1."
  (loop for (nil name digits) in (find-matches "(\\w+) (-?\\d+)\\b" line)
        collect (cons name (parse-integer digits))))

(defun find-number (name numbers)
  "nil if the board has not told it."
  (cdr (assoc name numbers :test #'string=)))

(defun read-second-word (line)
  (second (split-words line)))

(defun begin-log (log line)
  "A board that starts anew tells its facts again."
  (setf (board-log-facts log) (read-numbers line))
  (setf (board-log-has-agreed log) nil)
  (setf (board-log-has-ended log) nil))

(defun begin-timing (log name)
  (let ((known (find name (board-log-timings log) :key #'timing-name :test #'string=)))
    (setf (board-log-runs log) nil)
    (setf (board-log-timings log)
          (cons (or known (make-timing name))
                (remove known (board-log-timings log))))))

(defun add-times (log line)
  (let ((timing (first (board-log-timings log)))
        (numbers (read-numbers line)))
    (case (board-log-runs log)
      (:same (setf (timing-same timing) (append numbers (timing-same timing))))
      (:fresh (setf (timing-fresh timing) (append numbers (timing-fresh timing)))))))

(defun begin-sample (log line)
  (push (make-sample (read-second-word line) (read-numbers line)) (board-log-samples log)))

(defun end-sample (log line)
  (let ((sample (first (board-log-samples log))))
    (when sample
      (setf (sample-facts sample) (append (read-numbers line) (sample-facts sample)))
      (setf (sample-has-ended sample) t))))

(defun add-words (log line)
  (let ((sample (first (board-log-samples log))))
    (when (and sample (match-whole "(?:[0-9a-f]{8})+" line))
      (loop for place below (length line) by 8
            do (push (parse-integer line :start place :end (+ place 8) :radix 16)
                     (sample-words sample))))))

(defun read-line-of-board (log line)
  (cond ((starts-with "crypto on the Pico 2" line) (begin-log log line))
        ((starts-with "hash unit agrees" line)
         (setf (board-log-has-agreed log)
               (eql (find-number "agrees" (read-numbers line)) 1)))
        ((string= line "the end") (setf (board-log-has-ended log) t))
        ((starts-with "function " line) (begin-timing log (read-second-word line)))
        ((string= line " the same key") (setf (board-log-runs log) :same))
        ((string= line " a fresh key each time") (setf (board-log-runs log) :fresh))
        ((starts-with "  " line) (add-times log line))
        ((starts-with "noise end" line) (end-sample log line))
        ((starts-with "noise " line) (begin-sample log line))
        (t (add-words log line))))

(defun finish-sample (sample)
  (setf (sample-words sample)
        (coerce (reverse (sample-words sample)) '(simple-array (unsigned-byte 32) (*))))

  sample)

(defun read-board-log (lines)
  "A sample that the board did not finish is left out."
  (let ((log (make-board-log)))
    (dolist (line lines)
      (read-line-of-board log (remove #\Return line)))

    (setf (board-log-timings log) (reverse (board-log-timings log)))
    (setf (board-log-samples log)
          (mapcar #'finish-sample
                  (remove-if-not #'sample-has-ended (reverse (board-log-samples log)))))

    log))

(provide :board-log)
