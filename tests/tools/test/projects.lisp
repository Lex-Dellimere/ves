;;;; Projects of the tests of ves test, and what the command prints for them.

(defpackage :test-projects
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:read-source #:write-tests #:write-base-project #:write-files #:run-ves #:run-test
           #:answer-text #:check-answer #:check-time #:cut-to))

(in-package :test-projects)

(defparameter *sources* (join-path (this-folder) "sources"))

(defparameter *time* "(?m)(\\d+)(\\.\\d)? s(, seed \\d+)?$")

(defstruct answer
  "The exit code, all that was printed with 0 for each time and N for each count of tries, and the
whole seconds of the times."
  code
  text
  seconds)

(defun read-source (name)
  (read-text (join-path *sources* name)))

(defun write-tests (name uses &rest functions)
  "The text of a module with tests. Uses is NIL or the module that it uses."
  (format nil "module ~A {~%~@[    use ~A~%~%~]~{~A~}}~%" name uses functions))

(defun write-files (folder &rest names-and-texts)
  (loop for (name text) on names-and-texts by #'cddr
        do (write-text (join-path folder name) text)))

(defun write-base-project (folder &key (target "LinuxX86_64") (level "Errors")
                                    (store "store.ves"))
  "A program that prints 7, and the module Store beside it."
  (write-files folder
               "build.ves" (replace-once (replace-once (read-source "build.ves") "TARGET" target)
                                         "LEVEL"
                                         level)
               "src/main.ves" (read-source "main.ves")
               "src/store.ves" (read-source store)))

;;; Answers

(defun hide-times (printed)
  (replace-matches *time*
                   (replace-matches "in \\d+ tr(?:y|ies)\\b" printed "in N tries")
                   (lambda (match)
                     (destructuring-bind (whole seconds tenths seed) match
                       (declare (ignore whole seconds))
                       (format nil "~:[0~;0.0~] s~@[~A~]" tenths seed)))))

(defun list-seconds (printed)
  (loop for (nil seconds) in (find-matches *time* printed)
        collect (parse-integer seconds)))

(defun run-ves (&rest words)
  "The errors stand behind the output."
  (let* ((outcome (run-program (cons (find-compiler) words) :seconds 60))
         (printed (join-texts (list (outcome-output outcome) (outcome-errors outcome)))))
    (make-answer :code (outcome-code outcome)
                 :text (hide-times printed)
                 :seconds (list-seconds printed))))

(defun run-test (folder &rest words)
  (apply #'run-ves "test" folder words))

(defun cut-to (part answer &key from-end)
  "The answer from the first place of the part on, or from the last."
  (let ((place (search part (answer-text answer) :from-end from-end)))
    (unless place
      (error "~S does not stand in ~A" part (answer-text answer)))

    (make-answer :code (answer-code answer)
                 :text (subseq (answer-text answer) place)
                 :seconds (answer-seconds answer))))

(defun check-time (answer seconds)
  "The first time that was printed, without its tenths."
  (unless (eql (first (answer-seconds answer)) seconds)
    (error "it says ~A s, wanted ~A" (first (answer-seconds answer)) seconds)))

(defun check-answer (answer wanted-code wanted)
  "The answer has to start with the wanted text."
  (unless (and (eql (answer-code answer) wanted-code)
               (starts-with wanted (answer-text answer)))
    (error "exit code ~A, wanted ~A~%~A" (answer-code answer) wanted-code
           (cut-text (answer-text answer) 900))))
