;;;; Builds a program of changes once and runs it with each of its numbers.

(defpackage :changes-judging
  (:use :cl :random-projects :random-judging)
  (:import-from :routines #:program-arguments)
  (:import-from :changes #:write-run-programs)
  (:import-from :changes-writer #:make-seed-draft)
  (:export #:judge-in-folder #:judge-draft))

(in-package :changes-judging)

(defun name-run (program verdict)
  "A wrong verdict names the number that the program was run with."
  (when (eq (verdict-kind verdict) :wrong)
    (setf (verdict-detail verdict)
          (format nil "number ~{~d~}, ~a" (program-arguments program) (verdict-detail verdict))))

  verdict)

(defun judge-later-run (folder platform program)
  (name-run program (judge-run program (run-project folder program platform))))

(defun find-failing-run (folder platform programs)
  "The verdict on the first of these runs that is not right, or NIL."
  (loop for program in programs
        for verdict = (judge-later-run folder platform program)
        unless (eq (verdict-kind verdict) :right)
          return verdict))

(defun judge-draft (draft folder compiler platform)
  (destructuring-bind (program &rest other-programs) (write-run-programs draft)
    (let ((verdict (name-run program (judge-program compiler folder program platform))))
      (or (and (eq (verdict-kind verdict) :right)
               (find-failing-run folder platform other-programs))
          verdict))))

(defun judge-in-folder (seed folder compiler platform)
  (judge-draft (make-seed-draft seed) folder compiler platform))
