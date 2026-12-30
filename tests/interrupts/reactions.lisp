;;;; Reactions of one reactor at several levels, which may not overlap and may not lose a turn.

(defpackage :interrupts-reactions
  (:use :cl :ves-base :ves-base/seeded-random :interrupts-boards :interrupts-budget
        :interrupts-running :interrupts-trials :interrupts-reactors :interrupts-reactor-programs)
  (:export #:*reactions-suite*))

(in-package :interrupts-reactions)

(defparameter *periods-of-a-run* 8000)

(defparameter *least-share-of-turns* 1/2
  "Fewer turns than this part of all mean that a level no longer runs.")

(defstruct drawn
  "The reactors of a program and the microseconds from one raising of the line to the next."
  reactors
  raise-period)

(defun read-counts (lines)
  "The turns, overlaps and lost turns of each reactor."
  (loop for line in lines
        for words = (split-words line)
        when (equal (first words) "shared")
          collect (mapcar #'parse-integer (rest words))))

(defun judge-reactor (reactor counts microseconds)
  (destructuring-bind (turns overlaps lost) counts
    (cond
      ((plusp overlaps) (format nil "~d of ~d turns overlap" overlaps turns))
      ((plusp lost) (format nil "~d of ~d turns start from an old state" lost turns))
      ((< turns (* *least-share-of-turns* (count-turns reactor microseconds)))
       (format nil "~d of ~d turns came" turns (count-turns reactor microseconds))))))

(defun judge-reactors (reactors all-counts microseconds)
  "What is wrong, or NIL."
  (if (= (length reactors) (length all-counts))
      (loop for reactor in reactors
            for counts in all-counts
            for complaint = (judge-reactor reactor counts microseconds)
            when complaint
              return complaint)
      "it does not come to its end"))

(defun judge-run (reactors lines microseconds)
  (let ((all-counts (read-counts lines)))
    (make-result :complaint (judge-reactors reactors all-counts microseconds)
                 :count (reduce #'+ all-counts :key #'first))))

(defun judge-reactions (trial compiler folder)
  (let* ((clock (trial-clock trial))
         (reactors (drawn-reactors (trial-drawn trial)))
         (microseconds (* *periods-of-a-run* (clock-period clock)))
         (text (print-reactor-program (clock-board clock)
                                      reactors
                                      (drawn-raise-period (trial-drawn trial))
                                      microseconds))
         (refusal (build-on-board compiler folder (clock-board clock) text)))
    (if refusal
        (make-result :complaint refusal :count 0)
        (judge-run reactors (run-on-board folder clock) microseconds))))

(defun draw-program (source boards)
  "A list of a clock and what is drawn for it."
  (let* ((clock (draw-clock source boards))
         (reactors (draw-reactors source clock))
         (raise-period (draw-raise-period source clock)))
    (list clock (make-drawn :reactors reactors :raise-period raise-period))))

(defun draw-reaction-trial (seed boards)
  (let ((source (make-chance (format nil "shared state ~d" seed))))
    (destructuring-bind (clock drawn)
        (draw-within-budget (lambda () (draw-program source boards))
                            (lambda (program)
                              (destructuring-bind (clock drawn) program
                                (find-load clock (list-timers (drawn-reactors drawn))))))
      (make-trial :name (format nil "~d" seed)
                  :place (describe-clock clock)
                  :clock clock
                  :drawn drawn))))

(defun list-reaction-trials (first count boards)
  (loop for seed from first
        repeat count
        collect (draw-reaction-trial seed boards)))

(defparameter *reactions-suite*
  (make-suite :name "reactions"
              :default-count 30
              :list-trials #'list-reaction-trials
              :judge #'judge-reactions
              :summary "~d of ~d programs keep their reactions apart, in ~d turns"))
