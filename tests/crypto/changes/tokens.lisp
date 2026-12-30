;;;; The tokens of a Ves module, without its docs.

(defpackage :tokens
  (:use :cl)
  (:export #:token-text #:token-start #:token-end #:list-tokens #:is-number #:find-value
           #:write-like #:*line-end* #:is-name-letter))

(in-package :tokens)

(defstruct (token (:constructor make-token (text start end)))
  text start end)

(defparameter *line-end* (string #\Newline))

(defparameter *double-marks*
  '(".." "::" "->" "<<" ">>" "<=" ">=" "==" "!=" "+%" "-%" "*%" "+|" "-|" "*|"))

(defun is-name-letter (letter)
  (or (alphanumericp letter) (char= letter #\_)))

(defun is-number-letter (letter)
  (or (digit-char-p letter) (char= letter #\_)))

(defun is-hex-letter (letter)
  (or (digit-char-p letter 16) (char= letter #\_)))

(defun starts-at (part text place)
  (let ((end (+ place (length part))))
    (and (<= end (length text))
         (string= part text :start2 place :end2 end))))

(defun pass-letters (text place is-wanted)
  "The first place from here on whose letter is of another kind."
  (or (position-if-not is-wanted text :start place)
      (length text)))

(defun pass-doc (text place)
  (+ 3 (or (search "\"\"\"" text :start2 (+ place 3))
           (error "a doc has no end"))))

(defun pass-text (text place)
  "A quote that has no partner in its line stands alone."
  (let ((end (position-if (lambda (letter) (find letter '(#\" #\Newline))) text
                          :start (1+ place))))
    (if (and end (char= (char text end) #\"))
        (1+ end)
        (1+ place))))

(defun pass-number (text place)
  "A number may have a part behind a point, and letters at its end such as ms."
  (if (starts-at "0x" text place)
      (pass-letters text (+ place 2) #'is-hex-letter)
      (let ((end (pass-letters text place #'is-number-letter)))
        (when (and (< (1+ end) (length text))
                   (char= (char text end) #\.)
                   (digit-char-p (char text (1+ end))))
          (setf end (pass-letters text (1+ end) #'digit-char-p)))

        (pass-letters text end #'is-name-letter))))

(defun pass-mark (text place)
  (if (some (lambda (mark) (starts-at mark text place)) *double-marks*)
      (+ place 2)
      (1+ place)))

(defun pass-token (text place)
  (let ((letter (char text place)))
    (cond ((char= letter #\") (pass-text text place))
          ((digit-char-p letter) (pass-number text place))
          ((is-name-letter letter) (pass-letters text place #'is-name-letter))
          (t (pass-mark text place)))))

(defun list-tokens (text)
  "A vector. The end of a line is a token too."
  (loop with place = 0
        while (< place (length text))
        if (starts-at "\"\"\"" text place)
          do (setf place (pass-doc text place))
        else if (find (char text place) '(#\Space #\Tab))
          do (incf place)
        else
          collect (let ((start place))
                    (setf place (pass-token text place))
                    (make-token (subseq text start place) start place))
            into found
        finally (return (coerce found 'vector))))

(defun is-number (word)
  "Whether a word is a whole number without a unit."
  (and (digit-char-p (char word 0))
       (if (starts-at "0x" word 0)
           (and (> (length word) 2)
                (every #'is-hex-letter (subseq word 2)))
           (every #'is-number-letter word))))

(defun find-value (word)
  (let ((digits (remove #\_ word)))
    (if (starts-at "0x" digits 0)
        (parse-integer digits :start 2 :radix 16)
        (parse-integer digits))))

(defun write-like (word value)
  "A number in the base of another one."
  (if (starts-at "0x" word 0)
      (format nil "0x~X" value)
      (format nil "~D" value)))

(provide :tokens)
