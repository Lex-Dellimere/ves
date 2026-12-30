;;;; Changes of the operators that join several like ones: and, or, ^, | and &.

(require :tokens (merge-pathnames "tokens.lisp" *load-truename*))
(require :modules (merge-pathnames "modules.lisp" *load-truename*))
(require :finder (merge-pathnames "finder.lisp" *load-truename*))

(defpackage :chains
  (:use :cl :tokens :modules :finder)
  (:export #:is-chained #:is-edge #:change-chain))

(in-package :chains)

(defparameter *chained* '(("and" . "or") ("or" . "and") ("^" . "|") ("|" . "^") ("&" . "|")))

(defparameter *edges*
  '("=" "->" "," "when" "if" "?" "!" "ret" "(" "[" "{" ")" "]" "}" "in" "..")
  "Where an expression begins or ends.")

(defun find-other (word)
  (cdr (assoc word *chained* :test #'string=)))

(defun is-chained (word)
  (and (find-other word) t))

(defun is-edge (word)
  (member word *edges* :test #'string=))

(defun is-inside (module place)
  "Whether the nearest open bracket is round or square, where a line goes on."
  (loop while (plusp place)
        do (decf place)
           (let ((word (read-word module place)))
             (cond ((is-closing word) (setf place (find-partner module place)))
                   ((is-opening word) (return (string/= word "{")))))))

(defun ends-expression (word is-inside)
  (or (is-edge word)
      (and (string= word *line-end*) (not is-inside))))

(defun find-first (module place is-inside)
  "The first token of the expression around a place."
  (loop with first = place
        for word = (read-word module (1- first))
        do (cond ((and (is-closing word) (string/= word "}"))
                  (setf first (find-partner module (1- first))))
                 ((ends-expression word is-inside) (return first))
                 (t (decf first)))))

(defun find-last (module place is-inside)
  (loop with last = place
        for word = (read-word module (1+ last))
        do (cond ((and (is-opening word) (string/= word "{"))
                  (setf last (find-partner module (1+ last))))
                 ((ends-expression word is-inside) (return last))
                 (t (incf last)))))

(defun find-reach (module place)
  "The first and last token of the expression around an operator, without the line ends."
  (let* ((is-inside (is-inside module place))
         (first (find-first module place is-inside))
         (last (find-last module place is-inside)))
    (loop while (string= (read-word module first) *line-end*)
          do (incf first))

    (loop while (string= (read-word module last) *line-end*)
          do (decf last))

    (values first last)))

(defun find-sides (signs place first last)
  "The first token of what stands left of an operator, and the last of what stands right of it."
  (let* ((order (position place signs))
         (before (and (plusp order) (elt signs (1- order))))
         (after (nth (1+ order) signs)))
    (values (if before (1+ before) first)
            (if after (1- after) last))))

(defun trim-end (text)
  (string-right-trim '(#\Space #\Newline) text))

(defun trim-start (text)
  (string-left-trim '(#\Space #\Newline) text))

(defun change-one-of-chain (finder place left right is-alone)
  "Changes the operator, or leaves out what stands on one side of it."
  (let* ((module (finder-module finder))
         (word (read-word module place))
         (one (trim-end (read-words module left (1- place))))
         (two (trim-start (read-words module (1+ place) right)))
         (joined (format nil "~A ~A ~A" one (find-other word) two)))
    (add-change finder
                (if (member word '("and" "or") :test #'string=) "condition" "operator")
                left right
                (if is-alone joined (format nil "(~A)" joined)))
    (add-change finder "left out" left right one)
    (add-change finder "left out" left right two)))

(defun change-chain (finder place)
  "A chain of different operators is left alone."
  (let* ((module (finder-module finder))
         (word (read-word module place)))
    (unless (is-in-pattern finder place)
      (multiple-value-bind (first last) (find-reach module place)
        (let ((signs (loop for at in (list-level module first last)
                           when (is-chained (read-word module at))
                             collect at)))
          (when (every (lambda (at) (string= (read-word module at) word)) signs)
            (multiple-value-bind (left right) (find-sides signs place first last)
              (change-one-of-chain finder place left right (= (length signs) 1)))))))))

(provide :chains)
