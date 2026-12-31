;;;; Functions of random programs, each as its text in Ves and as work on a model of its names.

(defpackage :routines
  (:use :cl :word-model)
  (:import-from :ves-base/texts #:join-texts #:split-text)
  (:export #:value #:make-value #:value-name #:value-type
           #:expression #:make-expression #:expression-text #:expression-work #:work-out
           #:routine #:make-routine #:routine-name #:routine-parameters #:routine-ending
           #:routine-finish
           #:add-line #:add-step #:count-steps #:read-value #:read-name
           #:call #:make-call
           #:program #:make-program #:program-text #:program-wanted #:program-proof
           #:program-most-faults #:program-target #:program-head #:program-judge
           #:program-arguments #:program-answers-on-output #:program-shared-files
           #:program-window #:program-exit-code #:program-wrong-codes #:program-untried
           #:join-lines #:indent-lines
           #:print-routine #:print-main #:list-results))

(in-package :routines)

(defstruct value
  name
  type)

(defstruct expression
  text
  work)

(defstruct step-of-work
  name
  work)

(defstruct routine
  name
  parameters
  (lines '())
  (steps '())
  ending
  finish)

(defstruct call
  routine
  numbers)

(defstruct program
  "Without a judge, the lines that the program answers have to be the wanted ones. It answers
in its log, or on its output. The shared files are names of files in tests/programs/shared."
  text
  wanted
  (proof "Errors")
  (most-faults 0)
  target
  (head "")
  judge
  (arguments '())
  answers-on-output
  (shared-files '())
  ;; The time within which faults are counted, when the build file is not to have its own.
  window
  ;; The exit code that the program has to end with, where the faults alone do not say it.
  exit-code
  ;; Codes of the compiler with which a refusal is a wrong result.
  (wrong-codes '())
  ;; The kind and the detail of the verdict on a program that is not built.
  untried)

(defun work-out (expression state)
  (funcall (expression-work expression) state))

(defun read-name (state name)
  (gethash name state))

(defun read-value (value)
  "The expression that reads a value."
  (let ((name (value-name value)))
    (make-expression :text name
                     :work (lambda (state) (read-name state name)))))

(defun count-steps (routine)
  (length (routine-steps routine)))

(defun add-line (routine line)
  (push line (routine-lines routine)))

(defun add-step (routine value expression)
  "Declares a value of the routine that holds what the expression gives."
  (add-line routine (format nil "~a: ~a = ~a"
                            (value-name value)
                            (value-type value)
                            (expression-text expression)))
  (push (make-step-of-work :name (value-name value) :work (expression-work expression))
        (routine-steps routine))

  value)

(defparameter *line-end* (string #\Newline))

(defun join-lines (lines)
  (join-texts lines *line-end*))

(defun indent-lines (lines depth)
  "One text of all lines, moved in by four blanks for each step of the depth."
  (let ((blanks (make-string (* 4 depth) :initial-element #\Space)))
    (join-lines (loop for line in lines
                      append (loop for part in (split-text line *line-end*)
                                   collect (concatenate 'string blanks part))))))

(defun print-parameters (routine)
  (format nil "~{~a~^, ~}"
          (loop for value in (routine-parameters routine)
                collect (format nil "~a: ~a" (value-name value) (value-type value)))))

(defun print-routine (routine)
  (let ((lines (append (reverse (routine-lines routine)) (routine-ending routine))))
    (format nil "~a(~a) = u64 {~%~a~%}~%~%"
            (routine-name routine)
            (print-parameters routine)
            (indent-lines lines 1))))

(defun print-call (call index)
  "The two lines that call a routine and log what it gives."
  (let* ((routine (call-routine call))
         (given (loop for value in (routine-parameters routine)
                      for number in (call-numbers call)
                      collect (format nil "wrap(z +% ~d, ~a)" number (value-type value)))))
    (list (format nil "made~d = ~a(~{~a~^, ~})" index (routine-name routine) given)
          (format nil "Log::info(\"~d {made~d}\")" index index))))

(defun print-main (calls)
  (let ((lines (append (list "z: u64 = Atomic::read(zero)")
                       (loop for call in calls
                             for index from 0
                             append (print-call call index))
                       (list "Linux::exit(0)"))))
    (format nil "reactor Main {~%    on start {~%~a~%    }~%}~%" (indent-lines lines 2))))

(defun make-state (call)
  (let ((state (make-hash-table :test #'equal)))
    (loop for value in (routine-parameters (call-routine call))
          for number in (call-numbers call)
          do (setf (gethash (value-name value) state)
                   (cut-number number (value-type value))))

    state))

(defun run-call (call)
  (let ((routine (call-routine call))
        (state (make-state call)))
    (dolist (step (reverse (routine-steps routine)))
      (setf (gethash (step-of-work-name step) state)
            (funcall (step-of-work-work step) state)))

    (funcall (routine-finish routine) state)))

(defun list-results (calls)
  "The lines that the program has to log."
  (loop for call in calls
        for index from 0
        collect (format nil "~d ~d" index (run-call call))))
