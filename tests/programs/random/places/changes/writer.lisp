;;;; Draws the functions of a program from its seed, and runs them on the model.

(defpackage :changes-writer
  (:use :cl :ves-base/seeded-random :changes-model :changes-output :changes-statements
        :changes-places :changes-calls :changes-slots :changes-queues :changes-holding
        :changes-loops)
  (:export #:draft #:make-seed-draft #:draft-functions #:draft-rounds #:draft-known
           #:run-draft))

(in-package :changes-writer)

;; Each maker with its weight. Those that nest stand only where the depth is left for them.
(defparameter *flat-makers*
  '((14 . write-window-call) (6 . write-window-copy) (10 . write-holding)
    (6 . write-buffer-call) (7 . write-slot-set) (7 . write-turn) (8 . write-match)
    (4 . write-guarded) (7 . write-queue-change) (3 . write-group-copy)
    (5 . write-field-change) (5 . write-group-call)))

(defparameter *nesting-makers*
  '((10 . write-loop) (6 . write-item-loop) (4 . write-total-loop) (5 . write-rows)))

(defstruct draft
  "The functions are a shelf of conses of a number and the shelf of its statements. Without a
known number the program builds no World at build time."
  functions
  rounds
  known)

(defun find-maker (makers roll)
  (loop for (weight . maker) in makers
        do (decf roll weight)
        when (minusp roll)
          return maker))

(defun write-statement (writer depth)
  (let* ((makers (if (plusp depth)
                     (append *flat-makers* *nesting-makers*)
                     *flat-makers*))
         (roll (draw-below (writer-source writer) (reduce #'+ makers :key #'car))))
    (funcall (find-maker makers roll) writer depth)))

(defun write-statements (writer count depth)
  (make-shelf :items (loop repeat count
                           collect (write-statement writer depth))))

(defun write-function (writer number)
  (cons number
        (write-statements writer (draw-inclusive (writer-source writer) 3 8) 2)))

(defun make-seed-draft (seed)
  (let* ((source (make-chance seed))
         (writer (make-writer :source source :shelf-writer #'write-statements))
         (functions (loop for number below (draw-inclusive source 1 3)
                          collect (write-function writer number)))
         (rounds (draw-inclusive source 1 3))
         (known (choose source '(nil 0 5 77 4000000))))
    (make-draft :functions (make-shelf :items functions)
                :rounds rounds
                :known known)))

(defun run-round (draft state)
  (let ((world (state-world state)))
    (loop for (nil . shelf) in (shelf-items (draft-functions draft))
          do (run-shelf shelf state)
             (setf (world-pick world) (mod (1+ (world-pick world)) *word*)))))

(defun run-draft (draft number)
  "What the program prints for the number. Signals too-long."
  (let ((state (make-state :world (new-world number))))
    (loop repeat (draft-rounds draft)
          do (run-round draft state))

    (print-world (state-world state))))
