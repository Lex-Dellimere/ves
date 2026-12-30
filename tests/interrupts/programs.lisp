;;;; Random programs of the kinds inside a slow interrupt, which have to log what their models say.

(defpackage :interrupts-programs
  (:use :cl :ves-base :ves-base/seeded-random :random-kinds :interrupts-boards
        :interrupts-running :interrupts-trials :interrupts-urgent)
  (:import-from :routines #:program-text #:program-wanted #:program-judge #:program-proof)
  (:export #:*programs-suite*))

(in-package :interrupts-programs)

(defparameter *kind-names*
  '("turns" "pressure" "walks" "choices" "both" "tables" "copies" "counters" "joined_bytes"
    "slices" "local_copies" "checks" "secret_loops" "early_ends" "waits")
  "Their programs run in the reaction on start of a reactor without a state.")

(defstruct tail
  "What the last two lines say. The urgent reaction may come between the reads, and then the two
counts of its beats differ."
  beats
  beats-after
  broken
  slow-broken
  shared)

(defun read-tail (lines)
  "NIL when the program did not come to its end."
  (destructuring-bind (&optional (beats-line "") (shared-line "")) (last lines 2)
    (let ((beats-words (split-words beats-line))
          (shared-words (split-words shared-line)))
      (when (and (equal (first beats-words) "beats") (= (length beats-words) 6)
                 (equal (first shared-words) "shared") (= (length shared-words) 5))
        (make-tail :beats (parse-integer (second beats-words))
                   :beats-after (parse-integer (third beats-words))
                   :broken (parse-integer (fifth beats-words))
                   :slow-broken (parse-integer (sixth beats-words))
                   :shared (mapcar #'parse-integer (rest shared-words)))))))

(defun list-wanted-shared (board beats)
  "The word, the half and the two bytes after so many beats."
  (let ((half (+ (* 5 *shared-rounds*) (* 9 beats)))
        (has-parts (board-changes-parts board)))
    (list (+ (* 3 *shared-rounds*) (* 7 beats))
          (if has-parts (mod half 65536) half)
          *shared-rounds*
          (if has-parts (mod beats 256) beats))))

(defun judge-tail (board tail)
  "What the interruptions broke outside of the program, or NIL."
  (let ((wanted (list-wanted-shared board (tail-beats tail))))
    (cond
      ((plusp (tail-broken tail))
       (format nil "the urgent reaction was wrong ~d times" (tail-broken tail)))
      ((plusp (tail-slow-broken tail))
       (format nil "the slow reaction was wrong ~d times" (tail-slow-broken tail)))
      ((and (= (tail-beats tail) (tail-beats-after tail))
            (not (equal wanted (tail-shared tail))))
       (format nil "shared values are ~a and not ~a" (tail-shared tail) wanted)))))

(defun judge-own-lines (program lines)
  (let ((judge (program-judge program)))
    (if judge
        (funcall judge lines)
        (describe-difference (format nil "~{~a~%~}" (program-wanted program))
                             (format nil "~{~a~%~}" lines)))))

(defun judge-lines (board program lines)
  "The count of the result says how often the program was interrupted."
  (let ((tail (read-tail lines)))
    (if tail
        (make-result :complaint (or (judge-tail board tail)
                                    (judge-own-lines program (butlast lines 2)))
                     :count (tail-beats tail))
        (make-result :complaint (format nil "it does not come to its end: ~a"
                                        (cut-text (or (first (last lines)) "no line") 120))
                     :count 0))))

(defun judge-program (trial compiler folder)
  (destructuring-bind (name . seed) (trial-drawn trial)
    (let* ((clock (trial-clock trial))
           (board (clock-board clock))
           (program (call-kind (find-kind name) "WRITE-PROGRAM" seed))
           (text (reshape-text (program-text program) board (clock-period clock)))
           (refusal (build-on-board compiler folder board text :proof (program-proof program))))
      (if refusal
          (make-result :complaint refusal :count 0)
          (judge-lines board program (run-on-board folder clock))))))

(defun draw-program-clock (name seed boards)
  (draw-clock (make-chance (format nil "interrupted ~a ~d" name seed)) boards))

(defun list-program-trials (first count boards)
  "A trial of each kind for each seed."
  (loop for seed from first
        repeat count
        append (loop for name in *kind-names*
                     for clock = (draw-program-clock name seed boards)
                     collect (make-trial :name (format nil "~a ~d" name seed)
                                         :place (describe-clock clock)
                                         :clock clock
                                         :drawn (cons name seed)))))

(defparameter *programs-suite*
  (make-suite :name "programs"
              :default-count 2
              :list-trials #'list-program-trials
              :judge #'judge-program
              :summary "~d of ~d programs stay right through ~d interruptions"))
