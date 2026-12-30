;;;; Judges the functions of functions.txt with MPFR: run.lisp [NAME...] [--target NAME].

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "library_copy" "functions" "kernels" "oracles")

(defpackage :math-tests
  (:use :cl :ves-base :library-copy :math-functions :math-kernels :math-oracles))

(in-package :math-tests)

(defstruct place
  "Where the compiler with its library, the oracles and the programs of a run stand."
  folder
  compiler
  question)

(defstruct job
  function
  target)

(defun name-job (job)
  (let ((function (job-function job)))
    (format nil "~13A f~A ~26A"
            (job-target job) (function-width function) (function-part function))))

(defun list-jobs (functions targets)
  (loop for function in functions
        append (loop for target in targets
                     collect (make-job :function function :target target))))

(defparameter *module* (join-path (this-folder) "harness" "testing.ves"))

(defun make-job-folder (place job)
  "Several functions of the library may have the same name in the oracle."
  (let ((function (job-function job)))
    (join-path (place-folder place)
               (format nil "~A.~A.~A.~A"
                       (function-name function)
                       (function-part function)
                       (function-bits function)
                       (job-target job)))))

(defun trim-lines (text)
  (string-right-trim '(#\Newline) text))

(defun check-job (place job)
  "NIL when every result is right, else what the compiler or the oracle said."
  (let* ((function (job-function job))
         (target (job-target job))
         (folder (make-job-folder place job)))
    (multiple-value-bind (program messages)
        (build-kernel (place-compiler place) folder function target)
      (if program
          (multiple-value-bind (is-right said)
              (judge-program (place-folder place) folder function (find-runner target) program
                             (place-question place))
            (if is-right
                (print-line "~A ~A" (name-job job) (trim-lines said))
                (trim-lines said)))
          messages))))

(defun main (&key words target width random thin seed full library jobs)
  (let ((functions (select-functions words width)))
    (with-work-folder (folder)
      (build-oracles folder)

      (let ((place (make-place :folder folder
                               :compiler (copy-library (join-path folder "compiler")
                                                       *module*
                                                       library)
                               :question (make-question :random-count random
                                                        :thin thin
                                                        :seed seed
                                                        :is-full full))))
        (report-tally (check-all (lambda (job)
                                   (check-job place job))
                                 (list-jobs functions (or target (list-targets)))
                                 :jobs jobs
                                 :name #'name-job)
                      "programs give the right results")))))

(run-driver #'main
            :about "Judges the functions of Math::Float32 and Math::Float64 with MPFR."
            :words "names of functions, all when left out"
            :options `(("--target NAME" :texts nil "a target, all five when left out")
                       ("--width N" :text nil "32 or 64, both when left out")
                       ("--random N" :whole 200000 "random inputs for each function")
                       ("--thin N" :whole 41 "of the chosen pairs of two numbers, one in so many")
                       ("--seed N" :whole nil "the seed of a run to repeat")
                       ("--full" :flag nil "every f32 input on x86-64, 70 s of a core for each")
                       ("--library FOLDER" :text ,(project-path) "what holds core and stdlib")
                       ("--jobs N" :whole nil "how many run at a time")))
