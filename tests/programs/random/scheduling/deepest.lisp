;;;; The programs of levels on a bare board, with the depth of their stacks against ves report.
;;;; BOARD is QemuVirt, the default, QemuVirt64 or QemuMicrobit.

(defpackage :deepest
  (:use :cl :boards :levels-writer :levels-text :levels-model :deepest-judging)
  (:import-from :routines #:make-program)
  (:export #:write-program #:judge-in-folder #:summarize))

(in-package :deepest)

(defun find-own-board ()
  (find-board "QemuVirt"))

(defun draw-own-plan (seed board)
  (draw-plan seed (board-lines board) :most-levels (board-most-levels board)))

(defun write-program (seed)
  (let* ((board (find-own-board))
         (lines (board-lines board))
         (plan (draw-own-plan seed board)))
    (make-program :text (print-plan plan lines)
                  :wanted (values (run-core (make-core plan lines)))
                  :proof "Flow"
                  :most-faults *most-faults*)))

(defun judge-in-folder (compiler folder seed &key &allow-other-keys)
  (let ((board (find-own-board)))
    (judge-depth compiler folder board (draw-own-plan seed board))))

(defun print-percent (share)
  (format nil "~d%" (round (rational (* 100 (coerce share 'double-float))))))

(defun summarize (notes)
  "The notes are conses of a verdict's kind and, for a right one, its share of the figure."
  (let ((shares (loop for (kind . share) in notes
                      when (eq kind :right)
                        collect share)))
    (when shares
      (list (format nil "of the figure they use ~a to ~a"
                    (print-percent (reduce #'min shares))
                    (print-percent (reduce #'max shares)))))))
