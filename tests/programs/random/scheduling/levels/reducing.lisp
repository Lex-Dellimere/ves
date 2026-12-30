;;;; Cuts a failing program with interrupts down, one item of its lists at a time.

(defpackage :levels-reducing
  (:use :cl :ves-base :boards :levels-program :levels-text :levels-model :levels-judging)
  (:export #:cut-down))

(in-package :levels-reducing)

(defstruct holder
  "A list of a program that items may leave: how to read it and how to replace it."
  read
  write)

(defun hold-lines (reaction)
  (make-holder :read (lambda () (reaction-lines reaction))
               :write (lambda (items) (setf (reaction-lines reaction) items))))

(defun hold-rows (line)
  "The two rows of a when."
  (list (make-holder :read (lambda () (when-line-yes line))
                     :write (lambda (items) (setf (when-line-yes line) items)))
        (make-holder :read (lambda () (when-line-no line))
                     :write (lambda (items) (setf (when-line-no line) items)))))

(defun hold-reactions (reactor)
  (make-holder :read (lambda () (reactor-reactions reactor))
               :write (lambda (items) (setf (reactor-reactions reactor) items))))

(defun list-holders (plan)
  "All lists as they stand before a round of cuts."
  (append (list (make-holder :read (lambda () (plan-raws plan))
                             :write (lambda (items) (setf (plan-raws plan) items))))
          (mapcar #'hold-reactions (plan-reactors plan))
          (loop for reaction in (append (plan-raws plan) (list-reactions plan))
                collect (hold-lines reaction)
                append (loop for line in (reaction-lines reaction)
                             when (when-line-p line)
                               append (hold-rows line)))))

(defun remove-at (items index)
  (append (subseq items 0 index) (nthcdr (1+ index) items)))

(defun cut-holder (holder is-still-bad)
  "Takes out each item whose loss keeps the failure, from the last on. Says whether one went."
  (let ((has-changed nil))
    (loop for index from (1- (length (funcall (holder-read holder)))) downto 0
          do (let ((items (funcall (holder-read holder))))
               (funcall (holder-write holder) (remove-at items index))

               (if (funcall is-still-bad)
                   (setf has-changed t)
                   (funcall (holder-write holder) items))))

    has-changed))

(defun cut-round (plan is-still-bad)
  (let ((has-changed nil))
    (dolist (holder (list-holders plan) has-changed)
      (when (cut-holder holder is-still-bad)
        (setf has-changed t)))))

(defun judge-cut (compiler folder board plan)
  "The verdict on what is left, or NIL when the model misses a part."
  (handler-case (judge-plan compiler folder board plan)
    (model-gap () nil)))

(defun print-judged (compiler folder board plan)
  "Judges the program, prints the verdict with its detail or clock, and gives the verdict."
  (multiple-value-bind (verdict detail note) (judge-plan compiler folder board plan)
    (print-line "~(~a~) ~a" verdict (if (eq verdict :right) note detail))

    verdict))

(defun cut-plan (compiler folder board plan)
  "Prints the verdict, the smallest program that keeps it, and the verdict on that."
  (let ((first-verdict (print-judged compiler folder board plan)))
    (when (member first-verdict '(:wrong :broken))
      (loop while (cut-round plan
                             (lambda ()
                               (eq (judge-cut compiler folder board plan) first-verdict))))))

  (print-line "~a" (print-plan plan (board-lines board)))

  (print-judged compiler folder board plan))

(defun cut-down (seed &key compiler keep plain &allow-other-keys)
  "Cuts the program of the seed down on its own board, in keep/cut_SEED if a folder to keep is
named. Gives 0."
  (flet ((cut-in (folder)
           (let ((board (find-own-board)))
             (cut-plan compiler folder board (draw-board-plan seed board plain)))))
    (if keep
        (cut-in (join-path keep (format nil "cut_~d" seed)))
        (with-work-folder (folder)
          (cut-in folder))))

  0)
