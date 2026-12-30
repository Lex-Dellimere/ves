;;;; Places in a text as editors name them: a line, and a column in units of UTF-16.

(defpackage :text-places
  (:use :cl :ves-base :ves-base/json :checks)
  (:export #:make-position #:make-range #:make-line-range #:make-whole-range
           #:find-position #:find-offset #:find-mark #:find-mark-offset #:remove-mark
           #:position-line #:position-column #:cut-range #:apply-edits #:count-lines
           #:split-rows #:join-rows #:is-inside-word))

(in-package :text-places)

(defun make-position (line column)
  (make-json-object "line" line "character" column))

(defun make-range (start end)
  (make-json-object "start" start "end" end))

(defun make-line-range (first end)
  "From the start of one line to the start of another."
  (make-range (make-position first 0) (make-position end 0)))

(defun position-line (position)
  (read-field position "line"))

(defun position-column (position)
  (read-field position "character"))

(defun count-lines (text &optional (end (length text)))
  "The number of line ends before a place, which is the number of its line."
  (count #\Newline text :end end))

(defun split-rows (text)
  "The lines, with an empty one behind the last line end."
  (split-text text (string #\Newline)))

(defun join-rows (rows)
  (join-texts rows (string #\Newline)))

(defun is-inside-word (text offset)
  "Whether letters or digits stand on both sides of a place."
  (and (alphanumericp (char text (1- offset)))
       (alphanumericp (char text offset))))

(defun make-whole-range (text)
  (make-range (make-position 0 0) (make-position (count-lines text) 0)))

;;; From a place in the text to a position and back

(defun count-letter-units (letter)
  (if (> (char-code letter) #xFFFF)
      2
      1))

(defun find-line-start (text offset)
  (1+ (or (position #\Newline text :end offset :from-end t) -1)))

(defun find-position (text offset)
  (make-position (count-lines text offset)
                 (loop for index from (find-line-start text offset) below offset
                       sum (count-letter-units (char text index)))))

(defun skip-lines (text count)
  "Where the line with this number starts. A line behind the last one starts at the end."
  (loop with start = 0
        repeat count
        do (let ((end (position #\Newline text :start start)))
             (unless end
               (return (length text)))

             (setf start (1+ end)))
        finally (return start)))

(defun find-offset (text position)
  "A column behind the end of the line is the end of the line."
  (loop with units = (position-column position)
        for index from (skip-lines text (position-line position))
        while (and (plusp units)
                   (< index (length text))
                   (char/= (char text index) #\Newline))
        do (decf units (count-letter-units (char text index)))
        finally (return index)))

;;; Marks, which are words of the text with ^ at the place that is meant

(defun split-mark (mark)
  (let ((place (or (position #\^ mark)
                   (error "~S has no ^" mark))))
    (values (subseq mark 0 place) (subseq mark (1+ place)))))

(defun remove-mark (marked)
  "The text without its ^, and the place where that stood."
  (multiple-value-bind (before after) (split-mark marked)
    (values (join-texts (list before after)) (length before))))

(defun find-mark-offset (text mark)
  "The first place of the words is taken."
  (multiple-value-bind (words place) (remove-mark mark)
    (+ place
       (or (search words text)
           (error "~S does not stand in the text" words)))))

(defun find-mark (text mark)
  (find-position text (find-mark-offset text mark)))

;;; Ranges and edits

(defun cut-range (text range)
  "What stands in the range."
  (subseq text
          (find-offset text (read-field range "start"))
          (find-offset text (read-field range "end"))))

(defun list-spans (text edits)
  "Each edit as its start, its end and the new text, the last one first."
  (sort (map 'list
             (lambda (edit)
               (list (find-offset text (read-field edit "range" "start"))
                     (find-offset text (read-field edit "range" "end"))
                     (read-field edit "newText")))
             edits)
        (lambda (one other)
          (or (> (first one) (first other))
              (and (= (first one) (first other))
                   (> (second one) (second other)))))))

(defun apply-edits (text edits)
  "The text after the edits of a service, which all name places in the text before them."
  (loop with changed = text
        for (start end new) in (list-spans text edits)
        do (setf changed (join-texts (list (subseq changed 0 start)
                                           new
                                           (subseq changed end))))
        finally (return changed)))
