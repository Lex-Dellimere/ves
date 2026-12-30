;;;; Runs Emacs with ves-mode on files and reads the faces, folds and indents it reports.

(defpackage :ves-editors/emacs-reports
  (:use :cl :ves-base :ves-editors/parser-program)
  (:export #:has-emacs #:list-begun-indents #:read-reports
           #:report-faces #:report-folds #:report-moved))

(in-package :ves-editors/emacs-reports)

(defparameter *most-files* 100)
(defparameter *most-lines* 200)

(defstruct report
  "What Emacs says of a file. faces: by the place of each letter. folds: first and last lines.
moved: the numbers of the lines that got another indent, with their text."
  (faces (make-hash-table)) folds moved)

(defun has-emacs ()
  (has-succeeded (run-program '("sh" "-c" "command -v emacs"))))

(defun run-emacs (folder words)
  "Gives the lines that emacs.el prints for the words. folder: holds the built parser."
  (let ((outcome (run-program (list* "emacs" "-Q" "--batch" "-l"
                                     (find-grammar-file "check/emacs.el")
                                     words)
                              :environment (list (cons "GRAMMAR_FOLDER" folder)
                                                 (cons "MODE_FOLDER"
                                                       (project-path "editors/emacs"))))))
    (unless (has-succeeded outcome)
      (error "Emacs stopped: ~A" (join-texts (last (split-lines (outcome-errors outcome)) 5)
                                             (string #\Newline))))

    (split-lines (outcome-output outcome))))

(defun split-batches (items size)
  (loop while items
        collect (loop repeat size
                      while items
                      collect (pop items))))

(defun read-column (line)
  (parse-integer (second (split-at-last-space line))))

(defun split-at-last-space (line)
  (let ((place (position #\Space line :from-end t)))
    (list (subseq line 0 place) (subseq line (1+ place)))))

(defun list-begun-indents (folder places)
  "The indent that an empty line gets. places: pairs of a path and the number of the line."
  (loop for batch in (split-batches places *most-lines*)
        append (mapcar #'read-column
                       (run-emacs folder
                                  (loop for (path . number) in batch
                                        append (list "begun" path (princ-to-string number)))))))

(defun note-face (report rest)
  (destructuring-bind (start end . face) (split-words rest)
    (loop for place from (parse-integer start) below (parse-integer end)
          do (setf (gethash place (report-faces report)) (join-texts face " ")))))

(defun note-fold (report rest)
  (destructuring-bind (first last) (split-words rest)
    (push (cons (parse-integer first)
                (if (string= last "none") nil (parse-integer last)))
          (report-folds report))))

(defun note-line (reports report line)
  "Notes what one line says, and gives the report of the file that the next line is about."
  (let ((rest (subseq line 2)))
    (ecase (char line 0)
      (#\F (setf (gethash rest reports) (make-report)))
      (#\P (note-face report rest)
           report)
      (#\B (note-fold report rest)
           report)
      (#\I (push rest (report-moved report))
           report))))

(defun read-reports (folder paths)
  "A table with the report of each file by its path."
  (let ((reports (make-hash-table :test 'equal)))
    (dolist (batch (split-batches paths *most-files*) reports)
      (let ((report nil))
        (dolist (line (run-emacs folder batch))
          (setf report (note-line reports report line)))))))
