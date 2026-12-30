;;;; C functions with random sums, shifts, casts, loops and changes of variables.

(defpackage :random-c
  (:use :cl :ves-base)
  (:export #:write-file))

(in-package :random-c)

(defparameter *types*
  '("int8_t" "uint8_t" "int16_t" "uint16_t" "int32_t" "uint32_t" "int64_t" "uint64_t" "int"
    "unsigned" "char" "bool"))
(defparameter *sums* '("+" "-" "*" "+" "-" "&" "|" "^"))
(defparameter *comparisons* '("<" "<=" ">" ">=" "==" "!="))
(defparameter *changes* '("=" "+=" "-=" "*=" "^=" "|=" "&="))
(defparameter *numbers*
  '("0" "1" "2" "3" "7" "10" "100" "127" "128" "255" "256" "1000" "65535" "0x7FFFFFFF"
    "0x80000000" "0xFFu" "1u" "4000000000u" "'0'" "1LL" "0xFFFFFFFFFFull"))
(defparameter *loop-heads*
  '("for (int ~A = 0; ~:*~A < ~D; ~2:*~A++) {"
    "for (unsigned ~A = 1; ~:*~A <= ~D; ~2:*~A++) {"
    "for (uint8_t ~A = 0; ~:*~A < ~D; ~2:*~A += 2) {")
  "Each takes the name of the round and its limit.")

(defstruct writer
  "Names holds the variables in view, the oldest first. Count numbers all names."
  chance
  (names (make-array 16 :adjustable t :fill-pointer 0))
  (count 0))

(defun is-drawn (writer likelihood)
  (< (draw-fraction (writer-chance writer)) likelihood))

(defun pick (writer items)
  (choose (writer-chance writer) items))

(defun draw-count (writer first last)
  (draw-inclusive (writer-chance writer) first last))

(defun make-name (writer word)
  (prog1 (format nil "~A_~D" word (writer-count writer))
    (incf (writer-count writer))))

(defun show-name (writer name)
  "Later lines may use the name."
  (vector-push-extend name (writer-names writer)))

(defun indent-lines (lines)
  (loop for line in lines
        collect (join-texts (list "    " line))))

;;; Values

(defun write-leaf (writer)
  (if (and (plusp (length (writer-names writer))) (is-drawn writer 0.72d0))
      (pick writer (writer-names writer))
      (pick writer *numbers*)))

(defun write-pair (writer kind one depth)
  "One value and another, joined in a way that the kind chooses."
  (let ((other (write-value writer (1- depth))))
    (cond ((< kind 0.35d0)
           (let ((sign (pick writer '("<<" ">>"))))
             (format nil "((~A) ~A ((~A) & ~D))" one sign other (pick writer '(7 15 31)))))
          ((< kind 0.42d0)
           (format nil "((~A) ~A ((~A) | 1))" one (pick writer '("/" "%")) other))
          ((< kind 0.5d0) (format nil "(~A ~A ~A)" one (pick writer *comparisons*) other))
          ((< kind 0.56d0) (format nil "(~A ~A ~A)" one (pick writer '("&&" "||")) other))
          ((< kind 0.63d0)
           (format nil "(~A ? ~A : ~A)" one other (write-value writer (1- depth))))
          (t (format nil "(~A ~A ~A)" one (pick writer *sums*) other)))))

(defun write-value (writer depth)
  (let ((kind (draw-fraction (writer-chance writer))))
    (if (or (zerop depth) (< kind 0.12d0))
        (write-leaf writer)
        (let ((inner (write-value writer (1- depth))))
          (cond ((< kind 0.2d0) (format nil "(~A)(~A)" (pick writer *types*) inner))
                ((< kind 0.27d0) (format nil "~A(~A)" (pick writer '("-" "~" "!" "+")) inner))
                (t (write-pair writer kind inner depth)))))))

;;; Lines

(defun declare-variable (writer)
  (let* ((name (make-name writer "value"))
         (type (pick writer *types*))
         (line (format nil "~A ~A = ~A;" type name (write-value writer 2))))
    (show-name writer name)
    line))

(defun change-variable (writer)
  (let ((name (pick writer (writer-names writer))))
    (if (is-drawn writer 0.2d0)
        (format nil (pick writer '("~A++;" "~A--;" "++~A;")) name)
        (let ((sign (pick writer *changes*)))
          (format nil "~A ~A ~A;" name sign (write-value writer 2))))))

(defun write-inner-lines (writer depth)
  "What the lines declare goes out of view after them."
  (let ((known (length (writer-names writer))))
    (prog1 (indent-lines (loop repeat (draw-count writer 1 2)
                               append (write-statement writer depth)))
      (setf (fill-pointer (writer-names writer)) known))))

(defun write-choice (writer depth)
  (let ((head (format nil "if (~A) {" (write-value writer 2)))
        (lines (write-inner-lines writer depth)))
    (append (list head)
            lines
            (when (is-drawn writer 0.5d0)
              (cons "} else {" (write-inner-lines writer depth)))
            '("}"))))

(defun write-early-end (writer)
  "A line that leaves the round, and lines behind it."
  (let ((word (pick writer (list "break" "continue"
                                 (format nil "return ~A" (write-leaf writer))))))
    (append (list (format nil "    if (~A) {" (write-value writer 1))
                  (format nil "        ~A;" word)
                  "    }")
            (write-inner-lines writer 0))))

(defun write-loop (writer)
  (let* ((name (make-name writer "round"))
         (form (pick writer *loop-heads*))
         (head (format nil form name (draw-count writer 1 6)))
         (change (change-variable writer))
         (mixed (format nil "~A ^= ~A;" (pick writer (writer-names writer)) name)))
    (append (list head)
            (indent-lines (list change mixed))
            (when (is-drawn writer 0.5d0)
              (write-early-end writer))
            '("}"))))

(defun write-case (writer value depth)
  (append (list (format nil "case ~D:" value))
          (write-inner-lines writer depth)
          (when (is-drawn writer 0.7d0)
            '("    break;"))))

(defun write-switch (writer depth)
  (let* ((head (format nil "switch (~A) {" (write-value writer 1)))
         (count (draw-count writer 2 4))
         (values (choose-some (writer-chance writer) '(0 1 2 3 4 5 6 7 8) count)))
    (append (list head)
            (loop for value in values
                  append (write-case writer value depth))
            (when (is-drawn writer 0.6d0)
              (cons "default:" (write-inner-lines writer depth)))
            '("}"))))

(defun write-statement (writer depth)
  (let ((kind (draw-fraction (writer-chance writer))))
    (cond ((or (zerop depth) (< kind 0.45d0)) (list (change-variable writer)))
          ((< kind 0.65d0) (write-choice writer (1- depth)))
          ((< kind 0.85d0) (write-loop writer))
          (t (write-switch writer (1- depth))))))

;;; Functions

(defun write-parameter (writer)
  (let ((name (make-name writer "value")))
    (prog1 (format nil "~A ~A" (pick writer *types*) name)
      (show-name writer name))))

(defun write-function (chance name)
  (let* ((writer (make-writer :chance chance))
         (parameters (loop repeat (draw-count writer 1 3)
                           collect (write-parameter writer)))
         (variables (loop repeat 2
                          collect (declare-variable writer)))
         (lines (loop repeat (draw-count writer 1 4)
                      append (write-statement writer 2)))
         (result (format nil "return ~A;" (write-value writer 3))))
    (format nil "~A ~A(~{~A~^, ~})~%{~%~{~A~%~}}"
            (pick writer *types*) name parameters
            (indent-lines (append variables lines (list result))))))

(defun write-file (seed count)
  "The text of a C file with this many functions, the same for the same seed."
  (let ((chance (make-chance seed)))
    (format nil "#include <stdbool.h>~%#include <stdint.h>~%~{~%~A~%~}"
            (loop for number below count
                  collect (write-function chance (format nil "draw_~D" number))))))
