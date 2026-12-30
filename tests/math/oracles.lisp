;;;; Builds the oracles, which ask MPFR for the right results, and asks them about a program.
(defpackage :math-oracles
  (:use :cl :ves-base :math-functions)
  (:export #:build-oracles #:judge-program #:make-question))

(in-package :math-oracles)

(defparameter *here* (this-folder))
(defparameter *judge-seconds* 7200)
(defparameter *libraries* '("-lmpfr" "-lgmp" "-lm" "-lpthread"))

(defparameter *oracles*
  '(("32" "single" "main" "settings" "functions" "judge" "report" "blocks" "threads" "list")
    ("64" "double" "main" "settings" "functions" "inputs" "program" "judge" "report")
    ("pair" "pair" "main" "settings" "functions" "judge" "report" "child" "random" "cases"
     "angle_cases")
    ("power" "power" "main" "settings" "formats" "pairs" "program" "judge" "report" "random"
     "cases"))
  "The bits of the functions, the folder and the files of each oracle.")

(defstruct question
  "What an oracle is to ask. A SEED of NIL makes it draw one, IS-FULL takes every input of 32 bits."
  random-count
  thin
  seed
  is-full)

(defun run-compiler (folder &rest words)
  (let ((outcome (run-program (cons "gcc" words) :folder folder :join-errors t)))
    (unless (has-succeeded outcome)
      (error "an oracle does not compile~%~A" (outcome-output outcome)))))

(defun build-oracle (target bits part files extra)
  "EXTRA are the words for the linker that only this oracle needs."
  (apply #'run-compiler
         (join-path *here* "oracle")
         (append (list "-O2" "-I" "shared" "-o" (join-path target (format nil "oracle~A" bits)))
                 (loop for file in files
                       collect (format nil "~A/~A.c" part file))
                 extra
                 *libraries*)))

(defun build-oracles (target)
  "The quick part takes the vector functions of the C library and leaves what is close to MPFR."
  (let ((quick (join-path target "quick.o")))
    (run-compiler (join-path *here* "oracle")
                  "-O3" "-ffast-math" "-mavx2" "-mfma" "-I" "shared"
                  "-c" "single/quick.c" "-o" quick)

    (loop for (bits part . files) in *oracles*
          do (build-oracle target bits part files (when (string= bits "32")
                                                    (list quick "-lmvec"))))))

(defun list-hard-inputs (function)
  "The text of the inputs whose results lie closest to a tie, and of the edges."
  (let* ((folder (if (string= (function-width function) "64") "hard64" "hard"))
         (path (join-path *here* folder (format nil "~A.txt" (function-name function)))))
    (concatenate 'string
                 (if (is-file path) (read-text path) "")
                 (if (member (function-bits function) '("32" "64") :test #'string=)
                     (read-text (join-path *here* folder "edges.txt"))
                     ""))))

(defun list-options (function question list is-native)
  "The words for the oracle behind the program."
  (let ((bits (function-bits function))
        (random (format nil "random=~D" (question-random-count question)))
        (seed (when (question-seed question)
                (list (format nil "seed=~D" (question-seed question))))))
    (cond ((and (question-is-full question) is-native (string= bits "32"))
           (list "threads=4" "shown=3"))
          ((string= bits "pair")
           (append (list (format nil "list=~A" list)
                         "cases"
                         (format nil "thin=~D" (question-thin question))
                         random
                         "threads=1")
                   seed
                   (list "shown=3")))
          ((is-power function)
           (append (list (format nil "width=~A" (function-width function))
                         (format nil "list=~A" list)
                         (format nil "thin=~D" (question-thin question))
                         random)
                   seed
                   (list "shown=3")))
          (t (append (list (format nil "list=~A" list) random)
                     (when (string= bits "64")
                       (list (format nil "spread=~D" (question-random-count question))))
                     seed
                     (list "shown=3"))))))

(defun name-oracle (function)
  (format nil "oracle~A" (if (is-power function) "power" (function-bits function))))

(defun judge-program (oracles folder function runner program question)
  "Whether every result is right, and what the oracle said."
  (let ((list (join-path folder "inputs.txt"))
        (oracle (join-path oracles (name-oracle function))))
    (write-text list (list-hard-inputs function))

    (let ((outcome (run-program (list* oracle
                                       (function-name function)
                                       (format nil "~{~A ~}~A" runner program)
                                       (list-options function question list (null runner)))
                                :environment `(("TMPDIR" . ,folder))
                                :stack :unlimited
                                :seconds *judge-seconds*
                                :join-errors t)))
      (values (has-succeeded outcome) (outcome-output outcome)))))
