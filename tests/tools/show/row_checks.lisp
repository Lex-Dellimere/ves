;;;; ves show rows: which values each row of a when takes, and with how many tests.

(defpackage :row-checks
  (:use :cl :ves-base :ves-base/patterns :checks :shown)
  (:export #:*row-checks*))

(in-package :row-checks)

(defparameter *row-checks*
  '(gives-each-row-and-what-the-rest-takes sends-each-value-to-its-row
    counts-the-jumps-of-the-machine-code names-the-cases-of-the-rest puts-a-when-inside-its-row
    leaves-the-rest-of-a-guard-unnamed names-a-subject-without-a-type
    says-that-there-is-no-when takes-a-reaction names-rows-in-the-help))

(defun gives-each-row-and-what-the-rest-takes ()
  (check-expected "gaps" (show "rows" "rows" "--function" "gaps")))

;;; The rows against the built program

(defun read-span (text)
  "The numbers of 5..9, or of 7."
  (destructuring-bind (first &optional (last first)) (split-text text "..")
    (loop for number from (parse-integer first) to (parse-integer last)
          collect number)))

(defun read-result (source line)
  "The number that the row on this line of the source gives."
  (parse-integer (second (find-match "-> (\\d+)" (nth (1- (parse-integer line)) source)))))

(defun list-row-results (text source)
  "Pairs of a value and its result by the rows, with the values that the rest takes."
  (let ((rest nil)
        (results '()))
    (dolist (line (split-lines text))
      (destructuring-bind (&optional whole pattern number)
          (find-match "^\\s+(\\d+(?:\\.\\.\\d+)?|_)\\s+.*?src/main\\.ves:(\\d+)$" line)
        (cond ((and whole (string= pattern "_"))
               (setf rest (read-result source number)))
              (whole
               (dolist (value (read-span pattern))
                 (push (list value (read-result source number)) results)))
              ((find-match "^\\s*takes " line)
               (loop for (span) in (find-matches "\\d+(?:\\.\\.\\d+)?" line)
                     do (dolist (value (read-span span))
                          (push (list value rest) results)))))))

    (sort results #'< :key #'first)))

(defun list-printed-results (output)
  "The program prints a value, its result and that of the next one in each line."
  (loop for line in (split-lines output)
        for words = (last (split-words line) 3)
        when (and (= (length words) 3) (match-whole "\\d+" (first words)))
          collect (mapcar #'parse-integer (subseq words 0 2))))

(defun sends-each-value-to-its-row ()
  "No value is taken by two rows, and the program gives what the rows say for all 256."
  (with-copied-project (folder "rows")
    (let ((results (list-row-results (show "rows" "rows" "--function" "gaps")
                                     (split-lines (read-main "rows")))))
      (check-same "the count of values" (length results) 256)
      (check-same "the results" (list-printed-results (run-copy folder)) results))))

(defun counts-the-jumps-of-the-machine-code ()
  (with-copied-project (folder "rows")
    (let ((jumps (count-if (lambda (line) (find-match "\\bj[a-ln-z][a-z]*\\b" line))
                           (read-machine-code (build-copy folder) "gaps")))
          (tests (find-numbers " (\\d+) tests? +src/" (show "rows" "rows" "--function" "gaps"))))
      (check-that "there are tests" tests)
      (check-same "the sum of the tests" (reduce #'+ tests) jumps))))

;;; Other functions

(defun names-the-cases-of-the-rest ()
  (check-line "^            takes Slow, Fast and Burst$" (show "rows" "rows" "--function" "left")))

(defun puts-a-when-inside-its-row ()
  (check-same "the first two words of each row"
              (loop for line in (split-lines (show "rows" "rows" "--function" "nested"))
                    when (find-match "^ +(?:when|[0-9_]|Burst)" line)
                      collect (subseq (split-words line) 0 2))
              '(("when" "index:") ("0" "1") ("when" "mode:") ("Burst" "1") ("_" "no")
                ("_" "no"))))

(defun leaves-the-rest-of-a-guard-unnamed ()
  (let ((text (show "rows" "rows" "--function" "guarded")))
    (check-line "^        other if other > 200 " text)
    (check-no-line "^ *takes " text)))

(defun names-a-subject-without-a-type ()
  (check-line "^    when list  *src/main\\.ves:\\d+$" (show "rows" "rows" "--function" "copies")))

(defun says-that-there-is-no-when ()
  (let ((text (show "rows" "basics" "--function" "share")))
    (check-line "^    It has no when\\.$" text)
    (check-no-line "^Rows" text)))

(defun takes-a-reaction ()
  (check-line "^Basics on start " (show "rows" "basics" "--reaction" "Basics")))

(defun names-rows-in-the-help ()
  (check-help "rows"))
