;;;; Builds and runs a program with interrupts and holds what it logs to the model.

(defpackage :levels-judging
  (:use :cl :ves-base :boards :levels-program :levels-text :levels-model)
  (:import-from :levels-writer #:draw-plan)
  (:export #:judge-plan #:find-own-board #:draw-board-plan))

(in-package :levels-judging)

(defparameter *ring-sizes* '(16 32 64 128 256 512)
  "The places that the compiler may give a ring.")

(defun find-own-board ()
  (find-board "FeatherF405"))

(defun draw-board-plan (seed board plain)
  (draw-plan seed (board-lines board) :plain plain :most-levels (board-most-levels board)))

(defun has-name (bytes name)
  "Whether the program holds the name of a function, between two zero bytes."
  (let ((wanted (concatenate '(vector (unsigned-byte 8)) #(0) (encode-text name) #(0))))
    (and (search wanted bytes) t)))

(defun find-clock (folder)
  "The clock in the program, by the names of the functions its interrupt runs."
  (let* ((bytes (read-bytes (program-path folder)))
         (has-plain (has-name bytes "count"))
         (has-full (or (has-name bytes "count_tick") (has-name bytes "count_and_look"))))
    (cond ((and has-plain (not has-full)) "plain tick")
          ((and has-full (not has-plain)) "full clock")
          (t (format nil "plain ~:[False~;True~] and full ~:[False~;True~]"
                     has-plain has-full)))))

(defun list-choices (count)
  "Every way to give each of so many rings one of the sizes."
  (if (zerop count)
      (list '())
      (loop for size in *ring-sizes*
            append (mapcar (lambda (others) (cons size others)) (list-choices (1- count))))))

(defun fits-other-rings (plan board-lines printed code)
  "Whether the model prints the same with larger rings where the compiler may choose them."
  (let ((ports (list-ports-of-any-size plan)))
    (some (lambda (sizes)
            (multiple-value-bind (lines model-code)
                (run-core (make-core plan board-lines (mapcar #'cons ports sizes)))
              (and model-code (equal lines printed) (eql model-code code))))
          (list-choices (length ports)))))

(defun cut-lines (lines start end)
  (subseq lines (min start (length lines)) (min end (length lines))))

(defun print-list (lines)
  (format nil "[~{'~a'~^, ~}]" lines))

(defun describe-run (wanted wanted-code printed code)
  (let ((place (or (loop for one in printed
                         for two in wanted
                         for index from 0
                         unless (string= one two)
                           return index)
                   (min (length printed) (length wanted)))))
    (format nil "line ~d: wants ~a exit ~a, got ~a exit ~a, after ~a"
            place
            (print-list (cut-lines wanted place (+ place 3)))
            wanted-code
            (print-list (cut-lines printed place (+ place 3)))
            code
            (print-list (cut-lines wanted (max (- place 4) 0) place)))))

(defun judge-run (plan board folder wanted wanted-code)
  (multiple-value-bind (printed code) (run-on-board board folder)
    (if (or (and (equal printed wanted) (eql code wanted-code))
            (fits-other-rings plan (board-lines board) printed code))
        (values :right "" (find-clock folder))
        (values :wrong (describe-run wanted wanted-code printed code) nil))))

(defun judge-refusal (message)
  (let ((found (find-error message)))
    (if found
        (values :refused
                (message-code found)
                (format nil "~a ~a" (message-code found) (cut-text (message-words found) 120)))
        (values :broken
                (format nil "the compiler: ~a"
                        (subseq message (max 0 (- (length message) 200))))
                nil))))

(defun judge-plan (compiler folder board plan &key full)
  "The verdict on a program, its detail, and the clock of a right one or the words of a refusal.
With full, a program whose rings never fill is left out."
  (let ((core (make-core plan (board-lines board))))
    (multiple-value-bind (wanted code) (run-core core)
      (if (or (null code) (and full (zerop (core-full core))))
          (values :skipped "" nil)
          (let ((message (build-on-board compiler folder board
                                         (print-plan plan (board-lines board)))))
            (if message
                (judge-refusal message)
                (judge-run plan board folder wanted code)))))))
