;;;; What an editor should fold and how far each line is indented, from the compiler's words.

(defpackage :ves-editors/folding
  (:use :cl :ves-base :ves-editors/listings :ves-editors/code-views)
  (:export #:make-rows #:find-row #:rows-count #:row-start #:find-indent #:is-blank
           #:list-brace-folds #:list-documentation-folds #:choose-line))

(in-package :ves-editors/folding)

(defun make-rows (text)
  "Where each line of the bytes starts."
  (let ((starts (list 0)))
    (loop for place = (position 10 text) then (position 10 text :start (1+ place))
          while place
          do (push (1+ place) starts))

    (coerce (nreverse starts) 'simple-vector)))

(defun rows-count (rows)
  (length rows))

(defun row-start (rows number)
  (svref rows number))

(defun find-row (rows place)
  "The number of the line that holds the letter at a place, counted from 0."
  (let ((low 0)
        (high (length rows)))
    (loop while (> (- high low) 1)
          do (let ((middle (floor (+ low high) 2)))
               (if (<= (svref rows middle) place)
                   (setf low middle)
                   (setf high middle))))

    low))

(defun find-indent (line)
  (or (position #\Space line :test-not #'char=) (length line)))

(defun is-blank (line)
  (every (lambda (letter) (member letter '(#\Space #\Tab #\Return))) line))

(defun list-brace-folds (view rows)
  "The first and last line of each pair of braces that covers several lines."
  (let ((open-places '())
        (folds '()))
    (loop for token across (view-tokens view)
          for start = (token-start token)
          when (string= (token-kind token) "Mark")
            do (case (code-char (aref (view-text view) start))
                 ((#\( #\[ #\{)
                  (push start open-places))
                 ((#\) #\] #\})
                  (let* ((opening (pop open-places))
                         (first (find-row rows opening))
                         (last (find-row rows start)))
                    (when (and (= (aref (view-text view) opening) (char-code #\{))
                               (< first last))
                      (push (cons first last) folds))))))

    (reverse folds)))

(defun list-documentation-folds (view rows)
  (loop for token across (view-tokens view)
        for first = (find-row rows (token-start token))
        for last = (find-row rows (token-end token))
        when (and (string= (token-kind token) "Doc") (< first last))
          collect (cons first last)))

(defun is-balanced (line)
  (and (= (count #\( line) (count #\) line))
       (= (count #\[ line) (count #\] line))
       (= (count #\{ line) (count #\} line))))

(defun stands-alone (line)
  "Whether a line opens and closes nothing for the lines around it."
  (let ((words (string-left-trim " " line)))
    (and (not (is-blank line))
         (not (find (char words 0) ")]}"))
         (is-balanced line)
         (notany (lambda (start) (starts-with start words))
                 '("@" "\"" "->" "and " "or ")))))

(defun choose-line (lines chance inside)
  "The number of a line to take away, or NIL. inside: the first and last lines of each doc."
  (let ((numbers (loop for line across lines
                       for number from 0
                       when (and (stands-alone line)
                                 (notany (lambda (fold) (<= (car fold) number (cdr fold))) inside))
                         collect number)))
    (when numbers
      (choose chance numbers))))
