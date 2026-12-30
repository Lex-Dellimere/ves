;;;; Says of one program whether it does what its model says, when it runs or when it is refused.

(defpackage :random-judging
  (:use :cl :ves-base :random-projects)
  (:import-from :routines #:program-wanted #:program-judge #:program-answers-on-output
                #:program-exit-code #:program-wrong-codes #:program-untried)
  (:import-from :random-platforms #:platform-name)
  (:export #:judge-program #:judge-run #:judge-refusals #:judge-taken-out
           #:make-verdict #:verdict-seed #:verdict-kind #:verdict-detail #:verdict-platform
           #:verdict-note))

(in-package :random-judging)

(defstruct verdict
  "The kind is :right, :wrong, :broken, :refused or :skipped, :false for a claim that was
proved and does not hold, or :known for a refusal that has to be. The detail of a refused one is
the code. The note is what a kind counts over its programs. A kind that judges itself has no
platform."
  seed
  kind
  detail
  platform
  note)

(defun find-first-difference (wanted lines)
  "NIL when all lines are the wanted ones."
  (loop for number from 1
        for wanted-line in wanted
        for (line . rest) on (append lines '(nil))
        unless (equal wanted-line line)
          return (format nil "line ~d wants ~a and has ~a" number wanted-line line)
        finally (unless (= (length wanted) (length lines))
                  (return (format nil "~d lines wanted and ~d there"
                                  (length wanted) (length lines))))))

(defun judge-lines (program lines)
  (let ((judge (program-judge program)))
    (if judge
        (funcall judge lines)
        (find-first-difference (program-wanted program) lines))))

(defun judge-complaint (complaint)
  "A judge says NIL when all is well."
  (if complaint
      (make-verdict :kind :wrong :detail complaint)
      (make-verdict :kind :right)))

(defun judge-build (program build)
  (cond
    ((null (build-code build))
     (make-verdict :kind :broken :detail (format nil "the compiler: ~a" (build-words build))))
    ((member (build-code build) (program-wrong-codes program) :test #'string=)
     (make-verdict :kind :wrong
                   :detail (format nil "refused with ~a: ~a"
                                   (build-code build)
                                   (build-words build))))
    (t (make-verdict :kind :refused :detail (build-code build)))))

(defun judge-ending (program run)
  "NIL unless the program names an exit code and the run ends with another one."
  (let* ((code (program-exit-code program))
         (wanted (when (and code (/= code 0))
                   (format nil "exit ~d" code))))
    (when (and code (not (equal wanted (project-run-ending run))))
      (format nil "wants exit ~d and ends with ~a"
              code
              (or (project-run-ending run) "exit 0")))))

(defun judge-run (program run)
  (let ((difference (or (judge-lines program (project-run-lines run))
                        (judge-ending program run))))
    (cond
      ((not (has-ended-well run))
       ;; How a program that answers on its output ends is a part of its answer.
       (make-verdict :kind (if (program-answers-on-output program) :wrong :broken)
                     :detail (format nil "~a~@[, ~a~]" (project-run-ending run) difference)))
      (t (judge-complaint difference)))))

(defun judge-on-platform (program folder platform judge)
  "Writes the program as a project for the platform, and names the platform in the verdict that
the function gives."
  (write-project folder program platform)

  (multiple-value-bind (verdict refusals) (funcall judge)
    (setf (verdict-platform verdict) (platform-name platform))

    (values verdict refusals)))

(defun judge-taken-out (complaint summary is-built refusals failure platform)
  "The verdict on a program whose refused lines were taken out, with what was found of it."
  (let ((verdict (cond
                   (complaint
                    (make-verdict :kind :wrong
                                  :detail (format nil "~a. ~a" complaint summary)))
                   (failure (make-verdict :kind :broken
                                          :detail (format nil "the compiler: ~a"
                                                          (build-words failure))))
                   ((not is-built)
                    (make-verdict :kind :refused
                                  :detail (or (cdr (first refusals)) "with no code")))
                   (t (make-verdict :kind :right :detail summary)))))
    (setf (verdict-platform verdict) (platform-name platform))

    verdict))

(defun judge-untried (program)
  (destructuring-bind (verdict-kind detail) (program-untried program)
    (make-verdict :kind verdict-kind :detail detail)))

(defun judge-build-and-run (compiler folder program platform)
  (judge-on-platform
   program folder platform
   (lambda ()
     (let ((build (build-project compiler folder)))
       (if build
           (judge-build program build)
           (judge-run program (run-project folder program platform)))))))

(defun judge-program (compiler folder program platform)
  "Builds the program and runs it. An untried program has its verdict without a build."
  (if (program-untried program)
      (judge-untried program)
      (judge-build-and-run compiler folder program platform)))

(defun judge-refusals (words folder program platform)
  "Has the compiler refuse what it will of the program, as these words ask it, and gives what the
judge of the program says of that. The second value is what the compiler refused."
  (judge-on-platform
   program folder platform
   (lambda ()
     (multiple-value-bind (refusals failure) (read-refusals words)
       (values (if failure
                   (judge-build program failure)
                   (judge-complaint (funcall (program-judge program) refusals)))
               refusals)))))
