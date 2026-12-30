;;;; Runs ves show on the projects of this folder, and looks for lines in what it prints.

(defpackage :shown
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:show #:show-refused #:check-expected #:read-main #:find-line-number #:has-line
           #:check-line #:check-no-line #:check-help #:with-copied-project #:build-copy
           #:run-copy #:report-on #:read-machine-code #:find-numbers))

(in-package :shown)

(defparameter *folder* (this-folder))

(defun run-ves (&rest words)
  (run-program (cons (find-compiler) words) :folder *folder* :join-errors t :seconds 60))

(defun show (&rest words)
  "What ves show prints for a question that it answers."
  (let ((outcome (apply #'run-ves "show" words)))
    (unless (has-succeeded outcome)
      (error "ves show~{ ~A~} fails: ~A" words (outcome-output outcome)))

    (outcome-output outcome)))

(defun show-refused (&rest words)
  "What it prints for a question that it refuses."
  (let ((outcome (apply #'run-ves "show" words)))
    (unless (eql (outcome-code outcome) 1)
      (error "ves show~{ ~A~} ends with ~A" words (outcome-code outcome)))

    (outcome-output outcome)))

(defun check-expected (name text)
  "Compares the text with the file in expected/, but for empty lines at the end."
  (let ((wanted (read-text (join-path *folder* "expected" (format nil "~A.txt" name)))))
    (flet ((cut (text)
             (string-right-trim '(#\Newline) text)))
      (let ((difference (describe-difference (cut wanted) (cut text))))
        (when difference
          (error "~A" difference))))))

;;; Lines

(defun has-line (pattern text)
  (and (find-match (format nil "(?m)~A" pattern) text)
       t))

(defun check-line (pattern text)
  (unless (has-line pattern text)
    (error "no line fits ~A in:~%~A" pattern (cut-text text 1500))))

(defun check-no-line (pattern text)
  (when (has-line pattern text)
    (error "a line fits ~A in:~%~A" pattern (cut-text text 1500))))

(defun check-help (question)
  "The compiler names the question when it runs without words."
  (check-line (format nil "^ves show ~A FOLDER --function NAME " question)
              (outcome-output (run-ves))))

(defun find-numbers (pattern text)
  "The group of each match as a number."
  (loop for (nil number) in (find-matches (format nil "(?m)~A" pattern) text)
        collect (parse-integer number)))

(defun read-main (project)
  (read-text (join-path *folder* project "src/main.ves")))

(defun find-line-number (part text)
  "The first line that holds the part, counted from 1."
  (1+ (position-if (lambda (line) (contains part line)) (split-lines text))))

;;; Copies that may be built

(defun call-with-copied-project (function project)
  (with-work-folder (folder)
    (copy-file (join-path *folder* project "build.ves") (join-path folder "build.ves"))
    (copy-folder (join-path *folder* project "src") (join-path folder "src"))
    (funcall function folder)))

(defmacro with-copied-project ((folder project) &body body)
  `(call-with-copied-project (lambda (,folder) ,@body) ,project))

(defun build-copy (folder)
  "Gives the path of the program."
  (let ((outcome (run-ves folder)))
    (unless (has-succeeded outcome)
      (error "the copy does not build: ~A" (outcome-output outcome)))

    (join-path folder "build/program")))

(defun run-copy (folder)
  "What the program of the copy prints."
  (outcome-output (run-program (list (build-copy folder)) :join-errors t :seconds 20)))

(defun report-on (folder)
  (outcome-output (run-ves "report" folder)))

(defun read-machine-code (program function)
  "The lines of objdump for a function."
  (let* ((outcome (run-program (list "objdump" "-d" "--no-show-raw-insn" program)))
         (lines (split-lines (outcome-output outcome)))
         (start (position-if (lambda (line) (ends-with (format nil "<~A>:" function) line))
                             lines)))
    (unless start
      (error "objdump shows no ~A" function))

    (subseq lines start (position "" lines :test #'string= :start start))))
