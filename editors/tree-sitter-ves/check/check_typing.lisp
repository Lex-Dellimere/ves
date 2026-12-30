;;;; Checks how the parser does on half typed code, after edits, and how fast it is.

(defpackage :ves-editors/check-typing
  (:use :cl :ves-base :ves-editors/trees :ves-editors/damage :ves-editors/recovery
        :ves-editors/bench)
  (:export #:check-recovery #:check-edits #:check-time))

(in-package :ves-editors/check-typing)

(defparameter *damage-count* 2000
  "How often a file is damaged in each way. Fewer let one unlucky file decide the share.")
(defparameter *edit-count* 500)

(defparameter *most-pace* 20
  "How long the parser may take for the compiler, counted in walks of parses.c through memory.")

(defun find-share (part whole)
  "The part in percent of the whole."
  (if (zerop whole)
      0
      (/ (* 100 part) whole)))

(defun format-share (share)
  (multiple-value-bind (whole part) (floor (round (* share 100)) 100)
    (format nil "~D.~2,'0D%" whole part)))

(defun find-item-limit (kind)
  "The percent of items that may be lost. An end that comes early costs almost none before it."
  (if (string= kind "cut anywhere") 1/10 1))

(defun add-losses (losses)
  "The sums of the kept and the lost items, and of the kept and the lost entries."
  (reduce (lambda (sums loss) (mapcar #'+ sums loss))
          (mapcar (lambda (loss) (append (first loss) (second loss))) losses)
          :initial-value '(0 0 0 0)))

(defun check-damage (parser kind texts chance)
  (destructuring-bind (items lost-items entries lost-entries)
      (add-losses (loop repeat *damage-count*
                        collect (let ((text (choose chance texts)))
                                  (measure-loss parser text (damage-source kind text chance)))))
    (let ((item-share (find-share lost-items items))
          (entry-share (find-share lost-entries entries))
          (limit (find-item-limit kind)))
      (make-finding :name kind
                    :is-failing (or (> item-share limit)
                                    (> entry-share (* 3 limit))
                                    (zerop entries))
                    :facts (format nil "items lost ~D of ~D (~A), all entries lost ~D of ~D (~A)"
                                   lost-items items (format-share item-share)
                                   lost-entries entries (format-share entry-share))))))

(defun check-recovery (bench)
  (with-parser (parser (bench-parser-program bench))
    (let ((chance (make-chance (bench-seed bench)))
          (texts (coerce (list-small-texts bench parser) 'vector)))
      (loop for (kind) in *damage-kinds*
            collect (check-damage parser kind texts chance)))))

(defun ask-edit (parser text place gone came)
  "What differs between the tree after an edit and a new one."
  (ask-parser-lines parser "edit" (encode-text text) place gone came))

(defun try-edit (parser text kind chance)
  "Makes a change and takes it back, and gives a line for each tree that differs from a new one."
  (let ((damage (damage-source kind text chance)))
    (ask-parser parser "first" (encode-text text))

    (let ((answers (append (ask-edit parser (damage-text damage) (damage-place damage)
                                     (damage-gone damage) (damage-came damage))
                           (ask-edit parser text (damage-place damage)
                                     (damage-came damage) (damage-gone damage)))))
      (loop for answer in answers
            collect (format nil "~A: ~A" kind answer)))))

(defun check-edits (bench)
  (with-parser (parser (bench-parser-program bench))
    (let* ((chance (make-chance (bench-seed bench)))
           (texts (coerce (list-small-texts bench parser) 'vector))
           (kinds (sort (mapcar #'first *damage-kinds*) #'string<))
           (wrong (loop repeat *edit-count*
                        append (let ((text (choose chance texts)))
                                 (try-edit parser text (choose chance kinds) chance)))))
      (make-finding :name "parses after edits"
                    :is-failing wrong
                    :facts (format nil "~D edits, ~D differ from a new parse"
                                   (* 2 *edit-count*) (length wrong))
                    :examples wrong))))

(defun read-milliseconds (parser order source)
  "The answer as an exact fraction."
  (let ((parts (split-text (first (ask-parser-lines parser order source)) ".")))
    (/ (parse-integer (join-texts parts)) (expt 10 (length (second parts))))))

(defun measure-parses (parser texts)
  (loop for text in texts sum (read-milliseconds parser "time" text)))

(defun check-time (bench)
  "Compares the time for the sources of the compiler with that of a fixed walk through memory,
since machines differ in speed. The least of three runs counts."
  (with-parser (parser (bench-parser-program bench))
    (let* ((texts (loop for source in (bench-sources bench)
                        when (or (starts-with "ves/" (source-name source))
                                 (starts-with "tools/" (source-name source)))
                          collect (source-text source)))
           (walk (loop repeat 3 minimize (read-milliseconds parser "walk" #())))
           (passed (loop repeat 3 minimize (measure-parses parser texts)))
           (pace (/ passed walk)))
      (make-finding :name "time"
                    :is-failing (> pace *most-pace*)
                    :facts (format nil "~D files of the compiler, ~D letters, ~D ms, ~,1F walks ~
                                        through memory"
                                   (length texts)
                                   (reduce #'+ texts :key #'length)
                                   (round passed)
                                   (float pace))))))
