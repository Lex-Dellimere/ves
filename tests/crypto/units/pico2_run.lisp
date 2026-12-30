;;;; Runs of a test program on the simulated Pico 2, over the model of one unit.

(require :pico2-chip (merge-pathnames "pico2_chip.lisp" *load-truename*))
(require :octets (merge-pathnames "../models/octets.lisp" *load-truename*))
(require :traces (merge-pathnames "../runs/traces.lisp" *load-truename*))
(require :served-units (merge-pathnames "served_units.lisp" *load-truename*))
(require :mailbox (merge-pathnames "mailbox.lisp" *load-truename*))
(require :pieces (merge-pathnames "pieces.lisp" *load-truename*))
(require :unit-questions (merge-pathnames "unit_questions.lisp" *load-truename*))

(defpackage :pico2-run
  (:use :cl :pico2-chip :octets :served-units :mailbox :pieces :unit-questions)
  (:import-from :traces #:make-mixture #:mix-in #:mixture-number)
  (:export #:run-questions #:run-unit #:run-answers #:run-steps #:read-track #:list-bad-ends
           #:find-left))

(in-package :pico2-run)

(defstruct run
  "path is a number for the addresses between the last question and the first answer, and steps
counts them."
  board unit answers (steps 0) path)

(defun attach-mailbox (board key mailbox)
  "The mailbox takes the place of a unit that the program does not use."
  (let ((unit (mailbox-unit mailbox)))
    (attach-model board
                  key
                  (lambda (offset)
                    (load-word unit offset 4))
                  (lambda (offset size value kind)
                    (declare (ignore kind))

                    (store-word unit offset size value)

                    (when (is-over unit)
                      (end-test))))))

(defun follow-run (run mailbox)
  "Runs to the end and keeps the path."
  (let ((mixture (make-mixture))
        (board (run-board run)))
    (run-to-end board
                (lambda ()
                  (when (is-program-working mailbox)
                    (incf (run-steps run))
                    (mix-in mixture (read-program-place board)))))

    (setf (run-path run) (mixture-number mixture))))

(defun run-questions (program questions mailbox-key attach &key keeps-path)
  "attach puts the model of the unit into a board and gives it."
  (let* ((board (load-board program))
         (mailbox (make-mailbox (join-list (mapcar #'pack-in-words questions))))
         (run (make-run :board board :unit (funcall attach board))))
    (attach-mailbox board mailbox-key mailbox)

    (if keeps-path
        (follow-run run mailbox)
        (run-to-end board))

    (setf (run-answers run) (read-word-answers (read-given mailbox)))

    run))

(defun read-track (run)
  "What two runs with different secrets have to share: the steps, the path and the cycles."
  (list (run-steps run) (run-path run) (read-cycles (run-board run))))

(defun list-bad-ends (run)
  "Why the run stopped, unless the test ended it."
  (let ((board (run-board run)))
    (unless (is-ended-by-test board)
      (list (board-end board)))))

(defun find-left (run pieces)
  "Where pieces of four bytes lie at the end, on the stack and in the registers."
  (let* ((board (run-board run))
         (registers (join-list (loop for word in (read-general-registers board)
                                     collect (write-little word 4)))))
    (loop for (name memory) in (list (list "registers" registers)
                                     (list "stack" (read-used-stack board)))
          for count = (count-pieces memory pieces)
          when (plusp count)
            collect (format nil "~D words in the ~A" count name))))

(provide :pico2-run)
