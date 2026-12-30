;;;; Judges the functions of functions_fixed.txt with GMP and MPFR: run_fixed.lisp [NAME...].

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "../math/library_copy" "fixed_functions" "fixed_oracles")

(defpackage :fixed-tests
  (:use :cl :ves-base :library-copy :fixed-functions :fixed-oracles))

(in-package :fixed-tests)

(defparameter *programs* (join-path (this-folder) "programs"))
(defparameter *exact-programs* '("exact" "exact_tables" "tables"))

(defparameter *settings*
  "build: Project = Project {
    entry = \"src/main.ves\",
    target = ~A,
    image = Image { format = ELF },
    proof = Errors,
    faults = Restart { limit = 0, within = 1s, then = Exit },
}
")

(defstruct place
  "Where the compiler and the oracles stand, and the commands of the programs that are built."
  folder
  compiler
  (commands (make-hash-table :test #'equal)))

(defstruct question
  "A function on a target with one kind of input, given by the words for the oracle."
  name
  program
  target
  options)

(defun name-question (question)
  (format nil "~13A ~A ~{~A~^ ~}"
          (question-target question) (question-name question) (question-options question)))

(defun trim-lines (text)
  (string-right-trim '(#\Newline) text))

(defun build-program (place job)
  "The command that runs a program on a target, or a text that says why it was not built."
  (destructuring-bind (name target) job
    (let ((folder (join-path (place-folder place) (format nil "~A.~A" name target))))
      (make-folder (join-path folder "build"))
      (write-text (join-path folder "build.ves") (format nil *settings* target))
      (make-folder (join-path folder "src"))
      (copy-file (join-path *programs* (format nil "~A.ves" name))
                 (join-path folder "src" "main.ves"))

      (multiple-value-bind (program messages) (build-project (place-compiler place) folder)
        (if program
            (append (find-runner target) (list program))
            (format nil "~A does not build: ~A" name messages))))))

(defun build-programs (place names targets jobs)
  (let* ((wanted (loop for name in names
                       append (loop for target in targets
                                    collect (list name target))))
         (commands (run-jobs (lambda (job)
                               (build-program place job))
                             wanted
                             :jobs jobs)))
    (loop for job in wanted
          for command in commands
          do (setf (gethash job (place-commands place)) command))))

(defun find-command (place name target)
  (gethash (list name target) (place-commands place)))

(defun choose-inputs (row oracles count is-full)
  "A list of words for the oracle for each question about the function."
  (if (row-takes-all row)
      '(("threads=2"))
      (append (loop for list in (row-lists row)
                    collect (list (format nil "list=~A" (find-list oracles list)) "threads=2"))
              (list (list (format nil "random=~D" count) "threads=2")
                    (list (format nil "sizes=~D" count) "threads=2"))
              (when is-full
                '(("threads=4"))))))

(defun list-questions (rows targets oracles count full-functions)
  "FULL-FUNCTIONS are those whose every input is asked on x86-64."
  (loop for row in rows
        append (loop for target in targets
                     for is-full = (and (string= target "LinuxX86_64")
                                        (member (row-name row) full-functions :test #'string=))
                     append (loop for options in (choose-inputs row oracles count is-full)
                                  collect (make-question :name (row-name row)
                                                         :program (row-program row)
                                                         :target target
                                                         :options options)))))

(defun check-question (place question shared-options)
  "NIL when every result is right, else what the compiler or the oracle said."
  (let ((command (find-command place (question-program question) (question-target question))))
    (if (stringp command)
        command
        (multiple-value-bind (is-right said)
            (ask-oracle (place-folder place)
                        (question-name question)
                        command
                        (append shared-options (question-options question)))
          (if is-right
              (print-line "~13A ~A" (question-target question) (trim-lines said))
              (trim-lines said))))))

(defun check-exact (place job count)
  "The programs of exact numbers and of the tables that the compiler works out."
  (destructuring-bind (name target) job
    (let ((command (find-command place name target)))
      (cond ((stringp command) command)
            ((string= name "exact")
             (multiple-value-bind (is-right said)
                 (ask-exact-judge (place-folder place) command count)
               (unless is-right
                 (trim-lines said))))
            (t
             (let ((outcome (run-program command :join-errors t :seconds 600)))
               (unless (has-succeeded outcome)
                 (format nil "ended with ~A: ~A"
                         (outcome-code outcome) (outcome-output outcome)))))))))

(defun join-tallies (one two)
  (make-tally :good (+ (tally-good one) (tally-good two))
              :bad (+ (tally-bad one) (tally-bad two))))

(defun ask-about-functions (place questions shared-options jobs)
  (check-all (lambda (question)
               (check-question place question shared-options))
             questions
             :jobs jobs
             :name #'name-question))

(defun ask-about-exact (place targets count jobs)
  (check-all (lambda (job)
               (check-exact place job count))
             (loop for target in targets
                   append (loop for name in *exact-programs*
                                collect (list name target)))
             :jobs jobs
             :name (lambda (job)
                     (format nil "~{~A~^ ~}" job))))

(defun main (&key words target random seed pure full exact library jobs)
  (let* ((targets (or target (list-targets)))
         (rows (select-rows words))
         (has-exact (or (null words) (member "exact" words :test #'string=)))
         (shared-options (append (when pure (list "pure"))
                                 (when seed (list (format nil "seed=~A" seed))))))
    (with-work-folder (folder)
      (build-oracles folder)

      (let ((place (make-place :folder folder
                               :compiler (copy-library (join-path folder "compiler")
                                                       (join-path *programs* "harness.ves")
                                                       library)))
            (questions (list-questions rows targets folder random
                                       (when full (list-full-functions folder)))))
        (build-programs place
                        (append (remove-duplicates (mapcar #'row-program rows) :test #'string=)
                                (when has-exact *exact-programs*))
                        targets
                        jobs)
        (report-tally (join-tallies (ask-about-functions place questions shared-options jobs)
                                    (if has-exact
                                        (ask-about-exact place targets exact jobs)
                                        (make-tally)))
                      "runs give the right results")))))

(run-driver #'main
            :about "Judges the whole number and fixed point functions with GMP and MPFR."
            :words "names of functions, or exact for the exact numbers. All when left out"
            :options `(("--target NAME" :texts nil "a target, all five when left out")
                       ("--random N" :whole 100000 "random inputs, and as many of every length")
                       ("--seed HEX" :text nil "the seed of a run to repeat")
                       ("--pure" :flag nil "GMP or MPFR decides every input, with no shortcut")
                       ("--full" :flag nil "every input of functions with 32 bits, on x86-64")
                       ("--exact N" :whole 500 "random cases for the exact numbers")
                       ("--library FOLDER" :text ,(project-path) "what holds core and stdlib")
                       ("--jobs N" :whole nil "how many run at a time")))
