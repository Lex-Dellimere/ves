;;;; Checks the tables and the error bounds of the exponentials with MPFR, Sollya and Gappa:
;;;; check.lisp [--count N] [--library FOLDER].

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "constants")

(defpackage :bounds-check
  (:use :cl :ves-base :ves-base/patterns :library-constants))

(in-package :bounds-check)

(defparameter *here* (this-folder))
(defparameter *kernel* "kernel/power_of_two_64.ves")

(defparameter *headers*
  '(("tables64.h" nil "kernel/power_of_two_64.ves" "float64/exponential.ves")
    ("tables32.h" nil "kernel/power_of_two.ves" "float32/exponential.ves")
    ("less_one.h" nil "kernel/power_of_two.ves" "kernel/power_less_one.ves"
     "float32/exponential_less_one.ves")
    ("hyperbolic.h" "inverse_logarithm" "float32/hyperbolic.ves"))
  "The name of each header, a constant that it leaves out, and its files of the library.")

(defparameter *table-files* '("tables.c" "table_error.c"))

(defparameter *less-one-files*
  '("less_one_and_hyperbolic.c" "less_one_kernel.c" "sine_cosine_kernel.c" "tangent_kernel.c"
    "true_functions.c" "measure_path.c"))

(defun write-headers (folder library)
  (loop for (name except . sources) in *headers*
        do (write-header (join-path folder name)
                         (loop for source in sources
                               collect (join-path library source))
                         :except except)))

(defun describe-failure (outcome)
  "NIL, or what a program said that did not end well."
  (unless (has-succeeded outcome)
    (format nil "~A~A" (outcome-output outcome) (outcome-errors outcome))))

(defun check-in-c (folder name files &rest words)
  "Compiles a program and runs it. The headers stand in FOLDER."
  (let* ((program (join-path folder name))
         (compiled (run-program (append (list "gcc" "-O2" "-w" "-I" folder "-o" program)
                                        files
                                        (list "-lmpfr" "-lgmp" "-lm"))
                                :folder *here*
                                :join-errors t)))
    (or (describe-failure compiled)
        (let ((outcome (run-program (cons program words) :folder folder)))
          (print-line "~A" (string-right-trim '(#\Newline) (outcome-output outcome)))
          (describe-failure outcome)))))

(defun check-polynomial (path)
  "Sollya names its display settings in the first line."
  (let ((outcome (run-program (list "sollya" path))))
    (dolist (line (rest (split-lines (outcome-output outcome))))
      (print-line "~A" line))

    (describe-failure outcome)))

(defun list-proof-numbers (path)
  "The numbers of the Gappa script that are constants of the library: those of 8 digits or more."
  (loop for (nil number) in (find-matches "([0-9]+)b-64" (read-text path))
        when (>= (length number) 8)
          collect number))

(defun check-numbers (path library)
  "The proof has to be about the numbers that the library holds."
  (let ((kernel (remove #\_ (read-text (join-path library *kernel*)))))
    (loop for number in (list-proof-numbers path)
          unless (contains number kernel)
            return (format nil "the proof uses ~A, which the library does not hold" number))))

(defun check-proof (path)
  (let ((outcome (run-program (list "gappa" path))))
    (when (has-succeeded outcome)
      (print-line "Gappa: the first phase for f64 is wrong by less than 3.5 units of 2^-62"))

    (describe-failure outcome)))

(defun list-checks (folder library count)
  "Pairs of a name and a function that gives NIL or what is wrong."
  (let ((sollya (join-path *here* "power_of_two_64.sollya"))
        (gappa (join-path *here* "power_of_two_64.gappa")))
    (list (cons "tables of f64"
                (lambda () (check-in-c folder "tables64" (cons "tables64.c" *table-files*))))
          (cons "tables of f32"
                (lambda () (check-in-c folder "tables32" (cons "tables32.c" *table-files*))))
          (cons "polynomial of f64" (lambda () (check-polynomial sollya)))
          (cons "numbers of the proof" (lambda () (check-numbers gappa library)))
          (cons "proof of f64" (lambda () (check-proof gappa)))
          (cons "less one and hyperbolic"
                (lambda ()
                  (check-in-c folder "less_one_and_hyperbolic" *less-one-files*
                              (format nil "~D" count)))))))

(defun main (&key count library)
  (with-work-folder (folder)
    (let ((modules (join-path library "stdlib" "math")))
      (write-headers folder modules)
      (report-tally (check-all (lambda (check)
                                 (funcall (cdr check)))
                               (list-checks folder modules count)
                               :jobs 1
                               :name #'car)
                    "checks of the bounds hold"))))

(run-driver #'main
            :about "Checks the tables and the error bounds of the exponentials."
            :options `(("--count N" :whole 20000 "how many inputs for less one and hyperbolic")
                       ("--library FOLDER" :text ,(project-path) "what holds stdlib")))
