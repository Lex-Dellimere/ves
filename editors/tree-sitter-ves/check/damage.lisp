;;;; Changes sources the way typing and mistakes do.

(defpackage :ves-editors/damage
  (:use :cl :ves-base)
  (:export #:list-parts #:mutate
           #:*damage-kinds* #:damage-source
           #:damage-text #:damage-place #:damage-gone #:damage-came))

(in-package :ves-editors/damage)

(defparameter *part*
  (cl-ppcre:create-scanner
   (concatenate 'string
                "\"\"\"|\"[^\"\\n]*\"|\\n|[ \\t]+|[A-Za-z_]\\w*|0x[0-9A-Fa-f_]+"
                "|\\d[\\d_]*(?:\\.\\d+)?[A-Za-z]*"
                "|::|->|\\.\\.|[+*-][%|]|<<|>>|[=!<>]=|.")))

(defparameter *typed*
  '("x: " "x: u32 = " "foo(" "foo(a, " "when x {" "when x" "x = " "type " "type Foo: "
    "\"abc" "foo(\"abc" "f(a: u32" "f(a: u32) = " "on " "on every" "}" ")" "x: Maybe<"
    "x = Foo { a = 1" "for x in " "for x in list {" "ret" "@doc \"\"\"" "a +" "a and"
    "x = [1, 2" "reactor A {" "$ {" "if" "x."))

(defstruct damage
  "A source after a change at a place, and how many letters went and came there."
  text place gone came)

(defun list-parts (source)
  "The words, marks and blanks of a source."
  (cl-ppcre:all-matches-as-strings *part* source))

(defun is-visible (part)
  (string/= "" (string-trim '(#\Space #\Tab) part)))

(defun list-visible-places (parts)
  (loop for part across parts
        for place from 0
        when (is-visible part)
          collect place))

(defun mutate-part (parts places place chance words)
  "Deletes, doubles, swaps, replaces or adds a word."
  (let ((part (aref parts place)))
    (ecase (draw-below chance 5)
      (0 (setf (aref parts place) ""))
      (1 (setf (aref parts place) (format nil "~A ~A" part part)))
      (2 (rotatef (aref parts place) (aref parts (choose chance places))))
      (3 (setf (aref parts place) (choose chance words)))
      (4 (setf (aref parts place) (format nil "~A ~A" (choose chance words) part))))))

(defun mutate-parts (source chance words)
  (let ((parts (coerce (list-parts source) 'vector)))
    (loop repeat (choose chance '(1 1 1 2))
          do (let ((places (list-visible-places parts)))
               (mutate-part parts places (choose chance places) chance words)))

    (join-texts (coerce parts 'list))))

(defun insert-at (items place item)
  (append (subseq items 0 place) (list item) (nthcdr place items)))

(defun remove-at (items place)
  (append (subseq items 0 place) (nthcdr (1+ place) items)))

(defun swap-lines (lines place other)
  (let ((swapped (copy-list lines)))
    (rotatef (nth place swapped) (nth other swapped))
    swapped))

(defun join-with-next (lines place)
  (append (subseq lines 0 place)
          (list (concatenate 'string (nth place lines) (nth (1+ place) lines)))
          (nthcdr (+ place 2) lines)))

(defun mutate-lines (source chance)
  "Deletes, doubles, swaps or joins whole lines."
  (let* ((lines (split-text source (string #\Newline)))
         (place (draw-below chance (1- (length lines)))))
    (join-texts (ecase (draw-below chance 4)
                  (0 (remove-at lines place))
                  (1 (insert-at lines place (nth place lines)))
                  (2 (swap-lines lines place (draw-below chance (length lines))))
                  (3 (join-with-next lines place)))
                (string #\Newline))))

(defun mutate (source chance words)
  "Changes one or two words, or whole lines. words: what may come in."
  (if (< (draw-fraction chance) 0.25d0)
      (mutate-lines source chance)
      (mutate-parts source chance words)))

(defun cut-end (source chance)
  "Ends the file early."
  (let ((place (draw-range chance 1 (length source))))
    (make-damage :text (subseq source 0 place)
                 :place place
                 :gone (- (length source) place)
                 :came 0)))

(defun list-long-lines (source)
  "The start and end of each line with more than three letters."
  (loop for (start end) on (cl-ppcre:all-matches "[^\\n]+" source) by #'cddr
        when (> (length (string-trim '(#\Space #\Tab) (subseq source start end))) 3)
          collect (cons start end)))

(defun halve-line (source chance)
  (destructuring-bind (start . end) (choose chance (list-long-lines source))
    (let* ((first (position #\Space source :start start :test-not #'char=))
           (place (draw-range chance (1+ first) end)))
      (make-damage :text (concatenate 'string (subseq source 0 place) (subseq source end))
                   :place place
                   :gone (- end place)
                   :came 0))))

(defun drop-bracket (source chance)
  (let ((place (choose chance (loop for letter across source
                                    for place from 0
                                    when (find letter "()[]{}")
                                      collect place))))
    (make-damage :text (concatenate 'string (subseq source 0 place) (subseq source (1+ place)))
                 :place place
                 :gone 1
                 :came 0)))

(defun find-indent-beside (lines number)
  "The indent that a line typed before line number gets."
  (let* ((beside (nth number lines))
         (words (string-trim " " beside)))
    (if (or (string= words "") (find (char words 0) "})]"))
        (let ((above (nth (1- number) lines)))
          (+ (count-blanks above)
             (if (ends-with "{" (string-right-trim " " above)) 4 0)))
        (count-blanks beside))))

(defun count-blanks (line)
  (or (position #\Space line :test-not #'char=) (length line)))

(defun type-line (source chance)
  "Puts the start of a line between two others."
  (let* ((lines (split-text source (string #\Newline)))
         (number (draw-range chance 1 (length lines)))
         (blanks (find-indent-beside lines number))
         (typed (format nil "~VA~A~%" blanks "" (choose chance *typed*)))
         (place (loop for line in lines
                      repeat number
                      sum (1+ (length line)))))
    (make-damage :text (concatenate 'string (subseq source 0 place) typed (subseq source place))
                 :place place
                 :gone 0
                 :came (length typed))))

(defparameter *damage-kinds*
  '(("cut anywhere" . cut-end)
    ("half a line" . halve-line)
    ("a bracket gone" . drop-bracket)
    ("a line begun" . type-line)))

(defun damage-source (kind source chance)
  "Changes the source in the way with this name."
  (funcall (cdr (assoc kind *damage-kinds* :test #'string=)) source chance))
