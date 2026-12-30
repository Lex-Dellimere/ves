;;;; The checks that only the suites run: keys, the seed and the library pages.

;; own_checks.lisp keys|itself|pages

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :own-checks
  (:use :cl :ves-base))

(in-package :own-checks)

(defparameter *key-pattern*
  (concatenate 'string
               "gh[pousr]_[A-Za-z0-9]{36}|github_pat_|AKIA[0-9A-Z]{16}"
               "|\\bsk-[A-Za-z0-9_-]{32}|BEGIN [A-Z ]*PRIVATE KEY"))

(defun run-shown (words)
  "Runs the program in the project, prints what it prints and returns its outcome."
  (let ((outcome (run-program words :folder (project-path) :join-errors t)))
    (write-string (outcome-output outcome))
    (finish-output)

    outcome))

(defun check-keys ()
  "No file may hold a key. grep ends with 1 when it finds none."
  (let ((outcome (run-shown (list "grep" "-rnIE" "--exclude-dir=.git" "--exclude-dir=.github"
                                  "--exclude-dir=build" *key-pattern* "."))))
    (cond ((eql (outcome-code outcome) 1)
           (print-line "no key found")

           0)
          (t 1))))

(defun check-itself ()
  (cond ((not (has-succeeded (run-shown '("./build.sh")))) 1)
        ((has-same-bytes (project-path "build/ves") (project-path "seed/ves"))
         (print-line "the seed builds itself")

         0)
        (t
         (print-line "build/ves and seed/ves differ")

         1)))

(defun check-pages ()
  (if (and (has-succeeded (run-shown '("sbcl" "--script" "tests/library/reference.lisp" "--check")))
           (has-succeeded (run-shown '("sbcl" "--script" "tests/crypto/reference.lisp" "--check"))))
      0
      1))

(defun main (&key words)
  (let ((name (first words)))
    (cond ((equal name "keys") (check-keys))
          ((equal name "itself") (check-itself))
          ((equal name "pages") (check-pages))
          (t (error "there is no check ~A" name)))))

(run-driver #'main :about "Runs one of the checks of the suites." :words "keys|itself|pages")
