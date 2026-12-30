;;;; Splits the text of a program into tokens and lines. Joined again they give the same text.

(defpackage :tokens
  (:use :cl)
  (:export #:split-tokens #:split-lines #:join-parts #:is-blank #:is-word #:is-number #:is-name
           #:is-blank-letter))

(in-package :tokens)

(defun is-blank-letter (letter)
  (find letter '(#\Space #\Tab #\Newline #\Return #\Page #.(code-char 11))))

(defun is-digit (letter)
  (char<= #\0 letter #\9))

(defun is-plain-letter (letter)
  (or (char<= #\a letter #\z) (char<= #\A letter #\Z)))

(defun is-word-letter (letter)
  (or (is-plain-letter letter) (is-digit letter) (char= letter #\_)))

(defun is-number-letter (letter)
  (or (is-word-letter letter) (char= letter #\.)))

(defun is-hex-letter (letter)
  (or (is-digit letter) (find letter "abcdefABCDEF_")))

(defun is-blank (part)
  (every #'is-blank-letter part))

(defun is-word (part)
  (and (plusp (length part)) (every #'is-word-letter part)))

(defun is-number (part)
  (and (plusp (length part)) (is-digit (char part 0)) (every #'is-number-letter part)))

(defun is-name (part)
  (and (is-word part) (is-plain-letter (char part 0))))

(defun find-end (text start is-inside)
  (or (position-if-not is-inside text :start start) (length text)))

(defun starts-at (mark text start)
  (let ((end (+ start (length mark))))
    (and (<= end (length text)) (string= mark text :start2 start :end2 end))))

(defun find-quoted-end (text start)
  "The end of a text on one line that opens at start, or nothing when it does not close."
  (let ((end (position-if (lambda (letter) (find letter '(#\" #\Newline))) text :start (1+ start))))
    (when (and end (char= (char text end) #\"))
      (1+ end))))

(defun find-hex-end (text start)
  (let ((end (find-end text (min (length text) (+ start 2)) #'is-hex-letter)))
    (when (and (starts-at "0x" text start) (> end (+ start 2)))
      end)))

(defparameter *long-marks*
  '("::" "->" ".." "-%" "-|" "+%" "+|" "*%" "*|" "<<" ">>" "==" "!=" "<=" ">="))

(defun find-mark-end (text start)
  (if (some (lambda (mark) (starts-at mark text start)) *long-marks*)
      (+ start 2)
      (1+ start)))

(defun find-token-end (text start)
  (let ((letter (char text start)))
    (cond
      ((starts-at "\"\"\"" text start) (+ start 3))
      ((char= letter #\") (or (find-quoted-end text start) (1+ start)))
      ((is-digit letter) (or (find-hex-end text start) (find-end text start #'is-number-letter)))
      ((is-word-letter letter) (find-end text start #'is-word-letter))
      ((is-blank-letter letter) (find-end text start #'is-blank-letter))
      (t (find-mark-end text start)))))

(defun split-by-ends (text find-part-end)
  "A growing vector of the parts, each of which ends where the function says."
  (let ((parts (make-array 64 :adjustable t :fill-pointer 0)))
    (loop with start = 0
          while (< start (length text))
          do (let ((end (funcall find-part-end text start)))
               (vector-push-extend (subseq text start end) parts)
               (setf start end)))

    parts))

(defun split-tokens (text)
  (split-by-ends text #'find-token-end))

(defun find-line-end (text start)
  "Behind the next line end, which is a newline, a return or both."
  (let ((end (position-if (lambda (letter) (find letter '(#\Newline #\Return))) text
                          :start start)))
    (cond
      ((null end) (length text))
      ((starts-at (coerce '(#\Return #\Newline) 'string) text end) (+ end 2))
      (t (1+ end)))))

(defun split-lines (text)
  (split-by-ends text #'find-line-end))

(defun join-parts (parts)
  (let ((text (make-string (reduce #'+ parts :key #'length)))
        (place 0))
    (loop for part across parts
          do (replace text part :start1 place)
             (incf place (length part)))

    text))
