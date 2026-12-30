;;;; Builds each program before and after ves fmt: same_programs.lisp [part of a name].

;; It takes every project of tests/programs, tests/boards and examples that has to build, and every
;; case of tests/reference that has to. The formatted files must build to a program of the same
;; size, and a second ves fmt must leave them as they are. VES names the compiler, and JOBS how
;; many builds run at once.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :run-same-programs
  (:use :cl :ves-base :ves-base/patterns :ves-tests))

(in-package :run-same-programs)

(ves-loader:load-parts "samples")

(defparameter *seconds* 30)

(defun run-compiler (compiler words &key input)
  (run-program (cons compiler words) :input input :seconds *seconds*))

(defun format-text (compiler text)
  "The formatted text and NIL, or NIL and what ves fmt says."
  (let ((outcome (run-compiler compiler '("fmt" "-") :input text)))
    (if (has-succeeded outcome)
        (values (outcome-output outcome) nil)
        (values nil (format nil "ends with ~D: ~A"
                            (find-shell-code outcome)
                            (cut-text (outcome-errors outcome) 200))))))

(defun format-file (compiler path text)
  "The formatted text and NIL, or NIL and what is wrong."
  (multiple-value-bind (once said) (format-text compiler text)
    (if (not once)
        (values nil (format nil "ves fmt fails on ~A: ~A" path said))
        (multiple-value-bind (twice said-then) (format-text compiler once)
          (cond ((not twice)
                 (values nil (format nil "a second ves fmt fails on ~A: ~A" path said-then)))
                ((string/= twice once)
                 (values nil (format nil "a second ves fmt changes ~A" path)))
                (t
                 (values once nil)))))))

(defun format-files (compiler files)
  "The formatted files and NIL, or NIL and what is wrong with the first that has a fault."
  (loop for (path . text) in files
        for (formatted wrong) = (if (ends-with ".ves" path)
                                    (multiple-value-list (format-file compiler path text))
                                    (list text nil))
        when wrong
          return (values nil wrong)
        collect (cons path formatted) into done
        finally (return (values done nil))))

(defun describe-errors (outcome)
  "What the compiler says on one line, cut short."
  (let ((joined (replace-matches "\\s*\\n\\s*" (outcome-errors outcome) " / ")))
    (format nil "exit ~D: ~A" (find-shell-code outcome) (cut-text joined 200))))

(defun build-files (compiler folder files)
  "The size of the program and NIL, or NIL and what the compiler says."
  (let ((program (join-path folder "build/program")))
    (loop for (path . text) in files
          do (write-text (join-path folder path) text))

    (when (is-file program)
      (delete-path program))

    (make-folder (join-path folder "build"))

    (let ((outcome (run-compiler compiler (list folder))))
      (if (and (has-succeeded outcome) (is-file program))
          (values (length (read-bytes program)) nil)
          (values nil (describe-errors outcome))))))

(defun compare-builds (compiler folder files formatted)
  (multiple-value-bind (before said) (build-files compiler folder files)
    (if (not before)
        (format nil "does not build: ~A" said)
        (multiple-value-bind (after said-then) (build-files compiler folder formatted)
          (cond ((not after)
                 (format nil "no longer builds: ~A" said-then))
                ((/= before after)
                 (format nil "~D bytes became ~D" before after)))))))

(defun judge-sample (compiler folder sample)
  "NIL, or what is wrong with the sample."
  (let ((files (sample-files sample)))
    (multiple-value-bind (formatted wrong) (format-files compiler files)
      (or wrong
          (compare-builds compiler folder files formatted)))))

(defun main (&key words)
  (let* ((root (environment-text "ROOT" (project-path "")))
         (compiler (real-path (environment-text "VES" (join-path root "build/ves"))))
         (part (or (first words) "")))
    (with-work-folder (work :parent (join-path root "build"))
      (let ((chosen (loop for sample in (list-samples root)
                          for number from 0
                          when (contains part (sample-name sample))
                            collect (cons sample (join-path work (format nil "~D" number))))))
        (report-tally (check-all (lambda (pair)
                                   (judge-sample compiler (cdr pair) (car pair)))
                                 chosen
                                 :name (lambda (pair)
                                         (sample-name (car pair))))
                      "programs are the same after ves fmt")))))

(run-driver #'main
            :about "Builds each program before and after ves fmt."
            :words "[part of a name]")
