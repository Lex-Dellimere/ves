;;;; What the arrays and records of a program in roads.lisp hold, and what its functions do to them.

(defpackage :roads-world
  (:use :cl)
  (:export #:make-world #:world-step #:world-log #:*row-names*
           #:find-row #:find-pack #:pack-amount #:add-to-log #:log-row
           #:cut-word #:bump #:change-items #:is-even-after #:double-item
           #:stop-at-answer #:add-up-items #:turn-row #:copy-row #:add-row #:trade-rows
           #:lift-packs))

(in-package :roads-world)

(defparameter *row-names* '("one" "two" "packs[0].row" "packs[1].row"))

(defstruct pack
  amount
  row)

(defstruct world
  (one (vector 1 2 3))
  (two (vector 4 5 6))
  (packs (vector (make-pack :amount 7 :row (vector 1 2 3))
                 (make-pack :amount 8 :row (vector 4 5 6))))
  (step 0)
  (log '()))

(defun cut-word (number)
  (ldb (byte 32 0) number))

(defun find-pack (world index)
  (aref (world-packs world) index))

(defun find-row (world name)
  (cond
    ((string= name "one") (world-one world))
    ((string= name "two") (world-two world))
    ((string= name "packs[0].row") (pack-row (find-pack world 0)))
    ((string= name "packs[1].row") (pack-row (find-pack world 1)))
    (t (error "no row ~a" name))))

(defun add-to-log (world line)
  (push line (world-log world)))

(defun print-items (items)
  (format nil "~{~a~^ ~}" (coerce items 'list)))

(defun log-row (world row)
  (add-to-log world (print-items row)))

(defun bump (number)
  (cut-word (+ number 10)))

(defun is-even-after (number)
  "The item that is_even leaves behind, and its answer."
  (let ((next (cut-word (1+ number))))
    (values next (evenp next))))

(defun double-item (number)
  "The item that raised leaves behind, and its answer."
  (let ((doubled (* number 2)))
    (values (cut-word doubled) (cut-word (1+ doubled)))))

(defun change-items (row change)
  "Runs a function on each item, which gives the new item and an answer. Gives the answers."
  (loop for index below (length row)
        collect (multiple-value-bind (item answer) (funcall change (aref row index))
                  (setf (aref row index) item)

                  answer)))

(defun stop-at-answer (row wanted)
  "Runs is_even on the items up to the first with the wanted answer. True when there was one."
  (loop for index below (length row)
        thereis (multiple-value-bind (item answer) (is-even-after (aref row index))
                  (setf (aref row index) item)

                  (eq answer wanted))))

(defun add-up-items (row)
  "What add_up leaves in the row and gives at the end, from 5 on."
  (let ((total 5))
    (loop for index below (length row)
          do (setf (aref row index) (cut-word (+ (aref row index) total)))
             (incf total 3))

    total))

(defun turn-row (row)
  (replace row (vector (aref row 2) (aref row 0) (aref row 1))))

(defun copy-row (row other)
  (replace row (copy-seq other)))

(defun add-row (row other)
  (replace row (map 'vector (lambda (one two) (cut-word (+ one two))) row other)))

(defun trade-rows (row other)
  (let ((kept (copy-seq row)))
    (replace row other)
    (replace other kept)))

(defun lift-packs (world)
  (loop for pack across (world-packs world)
        for row = (pack-row pack)
        do (setf (pack-amount pack) (cut-word (+ (pack-amount pack) 7)))
           (setf (aref row 1) (bump (aref row 1)))))
