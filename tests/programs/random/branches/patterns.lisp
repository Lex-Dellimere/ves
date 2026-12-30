;;;; Random when with nested patterns over small types, against a model that tries every value.

(defpackage :patterns
  (:use :cl :ves-base/seeded-random :more-random :routines :steps :patterns-model)
  (:export #:*targets* #:write-program #:write-accepted-program))

(in-package :patterns)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxRISCV32" "LinuxRISCV64"))

(defparameter *case-count* 14)

(defparameter *deepest-type* 3)

(defparameter *most-values* 300)

(defparameter *most-rows* 40)

(defparameter *most-told* 60)

(defstruct writer
  source
  (choices (make-array 16 :adjustable t :fill-pointer 0))
  (cases (make-array 16 :adjustable t :fill-pointer 0)))

;; A when with its type, the texts of its rows and what the model says of them.
(defstruct when-case
  type
  rows
  verdict
  taken)

(defun draw-maybe-type (writer depth)
  (let ((inner (draw-type writer (1- depth))))
    (make-choice-type :name (format nil "Maybe<~a>" (print-type-name inner))
                      :cases (list (cons "Nothing" nil) (cons "Some" inner)))))

(defun draw-tuple-type (writer depth)
  (make-several-type :parts (loop repeat (choose-one-of (writer-source writer) 2 2 3)
                                  collect (draw-type writer (1- depth)))))

(defun draw-list-type (writer)
  (make-several-type :parts (loop repeat (choose-one-of (writer-source writer) 1 2 3)
                                  collect (make-small-type))
                     :is-list t))

(defun draw-case (writer name depth)
  (cons name
        (when (< (draw-fraction (writer-source writer)) 0.6d0)
          (draw-type writer (1- depth)))))

(defun draw-choice-type (writer depth)
  "A choice with names of its own, which takes its place before the types that its cases hold."
  (let* ((place (vector-push-extend nil (writer-choices writer)))
         (name (format nil "Kind~d" place))
         (cases (loop for index below (draw-range (writer-source writer) 2 5)
                      collect (draw-case writer (format nil "~aCase~d" name index) depth)))
         (made (make-choice-type :name name :cases cases)))
    (setf (aref (writer-choices writer) place) made)

    made))

(defun draw-type (writer depth)
  (case (draw-below (writer-source writer) (if (plusp depth) 6 2))
    (0 (make-flag-type))
    (1 (make-small-type))
    (2 (draw-maybe-type writer depth))
    (3 (draw-tuple-type writer depth))
    (4 (draw-list-type writer))
    (t (draw-choice-type writer depth))))

(defun change-rows (source rows type)
  "Takes a row away, puts another one in, or makes one wider."
  (let* ((place (draw-below source (length rows)))
         (way (draw-below source 4))
         (before (subseq rows 0 place))
         (after (nthcdr (1+ place) rows)))
    (cond
      ((and (= way 0) (rest rows))
       (append before after))
      ((= way 1)
       (append before (list (choose source (split-type type source))) (nthcdr place rows)))
      ((and (= way 2) (rest rows))
       (append before (list (make-any-pattern)) after))
      (t
       (append before (list (choose source (split-or-keep type source 0.1d0))) after)))))

(defun add-rows (writer type rows)
  (let* ((source (writer-source writer))
         (shuffled (shuffle source rows))
         (texts (loop for row in shuffled
                      collect (print-pattern row source))))
    (multiple-value-bind (verdict taken) (judge-rows shuffled type)
      (vector-push-extend (make-when-case :type type :rows texts :verdict verdict :taken taken)
                          (writer-cases writer)))))

(defun add-case (writer)
  (let ((type (draw-type writer *deepest-type*))
        (source (writer-source writer)))
    (when (<= 2 (count-values type) *most-values*)
      (let ((rows (split-type type source)))
        (loop repeat (choose-one-of source 0 0 1 2)
              do (setf rows (change-rows source rows type)))

        (when (<= (length rows) *most-rows*)
          (add-rows writer type rows))))))

(defun start-writer (seed)
  (let ((writer (make-writer :source (make-chance (format nil "patterns ~d" seed)))))
    (loop while (< (length (writer-cases writer)) *case-count*)
          do (add-case writer))

    writer))

(defun print-choice (choice)
  (let ((lines (loop for (name . inner) in (choice-type-cases choice)
                     collect (if inner
                                 (format nil "~a: ~a" name (print-type-name inner))
                                 name))))
    (format nil "type ~a: choice -> u8 {~%~a~%}~%~%"
            (choice-type-name choice) (indent-lines lines 1))))

(defun print-types (writer)
  (format nil "type Small: u8 ? 0..~d~%~%~{~a~}"
          (1- *small-count*)
          (map 'list #'print-choice (writer-choices writer))))

(defun take-told (items)
  (subseq items 0 (min *most-told* (length items))))

(defun print-when-function (number when-case)
  (let ((rows (loop for row in (when-case-rows when-case)
                    for index from 0
                    collect (format nil "~a -> ~d" row index))))
    (format nil "pick~d(value: ~a) = u8 {~%    when value {~%~a~%    }~%}~%~%"
            number (print-type-name (when-case-type when-case)) (indent-lines rows 2))))

(defun print-calls (number when-case)
  (let ((type (when-case-type when-case)))
    (loop for value in (take-told (list-values type))
          for place from 0
          append (list (format nil "made~d_~d = pick~d(~a)"
                               number place number (print-value type value))
                       (format nil "Log::info(\"~d ~d {made~d_~d}\")"
                               number place number place)))))

(defun print-cases (writer numbers)
  "The program with the when of these numbers, and a cons of the first line and number of each."
  (let ((text (print-types writer))
        (starts '())
        (calls '()))
    (dolist (number numbers)
      (let ((when-case (aref (writer-cases writer) number)))
        (push (cons (1+ (count #\Newline text)) number) starts)
        (setf text (concatenate 'string text (print-when-function number when-case)))
        (setf calls (append calls (print-calls number when-case)))))

    (values (concatenate 'string text (print-reactor calls))
            (reverse starts))))

(defun list-wanted (writer numbers)
  (loop for number in numbers
        append (loop for row in (take-told (when-case-taken (aref (writer-cases writer) number)))
                     for place from 0
                     collect (format nil "~d ~d ~d" number place row))))

(defun find-case-number (line starts)
  "The number of the when whose function holds the line, or nil before the first one."
  (rest (find line starts :key #'car :test #'>= :from-end t)))

(defun list-codes (number refusals starts)
  (loop for (line . code) in refusals
        when (eql (find-case-number line starts) number)
          collect code))

(defun is-agreed (verdict codes)
  (if (string= verdict "right")
      (null codes)
      (equal (first codes) verdict)))

(defun print-case-difference (when-case codes)
  (let ((rows (format nil "~{~a~^ / ~}" (when-case-rows when-case))))
    (format nil "~a is ~a and gets ~:[[]~;~:*['~a']~]: ~a"
            (print-type-name (when-case-type when-case))
            (when-case-verdict when-case)
            (first codes)
            (subseq rows 0 (min 200 (length rows))))))

(defun find-case-difference (when-case codes)
  "What the build says of a when that the model doesn't."
  (let ((verdict (when-case-verdict when-case)))
    (unless (or (string= verdict "idle") (is-agreed verdict codes))
      (print-case-difference when-case codes))))

(defun find-first-difference (writer refusals starts)
  (loop for when-case across (writer-cases writer)
        for number from 0
        thereis (find-case-difference when-case (list-codes number refusals starts))))

(defun judge-refusals (writer starts refusals)
  "What the check says that the model does not. Each refusal is a line and a code."
  (let ((stray (find-if (lambda (line) (not (find-case-number line starts)))
                        refusals
                        :key #'car)))
    (if stray
        (format nil "line ~d is refused, before the first when" (car stray))
        (find-first-difference writer refusals starts))))

(defun list-all-numbers (writer)
  (loop for number below (length (writer-cases writer))
        collect number))

(defun write-program (seed)
  "The program with every when, which the compiler only checks. Its judge takes the refusals."
  (let ((writer (start-writer seed)))
    (multiple-value-bind (text starts) (print-cases writer (list-all-numbers writer))
      (make-program :text text
                    :judge (lambda (refusals)
                             (judge-refusals writer starts refusals))))))

(defun list-taken-numbers (writer refusals)
  "The numbers of the when that have rows for their values and that the check doesn't refuse."
  (let* ((starts (nth-value 1 (print-cases writer (list-all-numbers writer))))
         (refused (loop for (line . nil) in refusals
                        collect (find-case-number line starts))))
    (loop for when-case across (writer-cases writer)
          for number from 0
          when (and (when-case-taken when-case) (not (member number refused)))
            collect number)))

(defun write-accepted-program (seed refusals)
  "The program to run, with every when that the check has not refused."
  (let* ((writer (start-writer seed))
         (numbers (list-taken-numbers writer refusals)))
    (make-program :text (print-cases writer numbers)
                  :wanted (list-wanted writer numbers))))

