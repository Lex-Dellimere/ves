;;;; What the report says about the flash of a journal.

(in-package :journal-checks)

(defun list-shown-places (lines)
  "Each line that starts the facts of a flash, and the four behind it."
  (let ((places (loop for line in lines
                      for place from 0
                      when (starts-with "Flash of" line)
                        nconc (loop for behind to 4
                                    collect (+ place behind)))))
    (remove-if-not (lambda (place) (< place (length lines)))
                   (remove-duplicates places))))

(defun cut-flash-lines (text)
  "Those lines as grep -A4 shows them, with a mark between parts that are apart."
  (let* ((lines (split-lines text))
         (before nil))
    (write-lines
     (loop for place in (list-shown-places lines)
           when (and before (> place (1+ before)))
             collect "--"
           collect (nth place lines)
           do (setf before place)))))

(defun check-report (work)
  (let ((project (join-path work "report")))
    (copy-folder (join-path *home* "report") project)

    (let ((made (run-deep (list "timeout" "20" (find-compiler) "report" project))))
      (report-check "report"
                    (string= (cut-flash-lines (outcome-output made))
                             (read-text (join-path *home* "report/expected.txt")))))))
