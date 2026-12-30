;;;; Checks of the command line and the environment.

(in-package :ves-base-tests)

(defparameter *rows*
  '(("--first SEED" :whole 1 "the first seed")
    ("--minutes N" :number 0 "start nothing after this time")
    ("--keep FOLDER" :text nil "a folder for what differs")
    ("--stats" :flag nil "say what the programs reach")
    ("--board NAME" :texts nil "a board, may come again")
    ("--trouble KIND" ("pull" "pause") "pull" "what goes wrong")))

(define-check "options have defaults, values and plain words around them"
  (demand-equal '(:first 1 :minutes 0 :keep nil :stats nil :board nil :trouble "pull")
                (ves-base/options:read-options *rows* nil))

  (multiple-value-bind (values words)
      (ves-base/options:read-options
       *rows*
       '("a" "--first" "-7" "--minutes=0.4" "b" "--stats" "--keep" "x y" "--board" "one"
         "--board=two=2" "--trouble" "pause" "--" "--c" "d"))
    (demand-equal '(:first -7 :minutes 2/5 :keep "x y" :stats t :board ("one" "two=2")
                    :trouble "pause")
                  values)
    (demand-equal '("a" "b" "--c" "d") words)))

(define-check "wrong words are a fault that names them"
  (loop for (part . words) in '(("there is no option --frist" "--frist" "1")
                                ("--first needs a value" "--first")
                                ("--first takes a whole number, and got \"x\"" "--first" "x")
                                ("--first takes a whole number" "--first" "1.5")
                                ("--minutes takes a number" "--minutes" "1.2.3")
                                ("--trouble takes one of pull, pause" "--trouble" "push"))
        do (let ((words words))
             (demand-fault part (lambda () (ves-base/options:read-options *rows* words))))))

(define-check "a driver gets its options, and prints its help"
  (with-work-folder (work)
    (let ((driver (write-driver work "
(defun main (&key first words)
  (print-line \"~S ~S\" first words)
  0)

(run-driver #'main :about \"Tries it.\" :words \"[name]\"
                   :options '((\"--first SEED\" :whole 1 \"the first seed\")))")))
      (flet ((run (&rest words)
               (run-program (apply #'list-driver-words driver words))))
        (demand-equal (format nil "3 (\"a b\")~%") (outcome-output (run "--first" "3" "a b")))
        (demand-equal 2 (outcome-code (run "--last" "3")))
        (demand-equal (format nil "there is no option --last. --help lists the options.~%")
                      (outcome-errors (run "--last" "3")))

        (let ((help (outcome-output (run "--help"))))
          (dolist (part '("Tries it." "[name]" "--first SEED  the first seed (1)" "--help"))
            (demand (contains part help) (format nil "the help has ~S in it" part))))))))

(define-check "a driver without plain words takes none"
  (let ((outcome (with-work-folder (work)
                   (run-program (list-driver-words (write-driver work "(run-driver (lambda () 0))")
                                                   "stray")))))
    (demand-equal 2 (outcome-code outcome))
    (demand (contains "no use for the word stray" (outcome-errors outcome)) "the word is named")))

(define-check "letters beyond ASCII pass in any locale"
  (with-work-folder (work)
    (let ((driver (write-driver work "(run-driver (lambda (&key words)
                                                    (print-line (first words))
                                                    (length (first words)))
                                                  :words \"[any]\")")))
      (dolist (locale '("C" "en_US.UTF-8" "de_DE"))
        (let ((outcome (run-program (list-driver-words driver "ü€~a")
                                    :environment (list (cons "LC_ALL" locale)))))
          (demand-equal 4 (outcome-code outcome))
          (demand-equal (format nil "ü€~~a~%") (outcome-output outcome)))))))

(define-check "variables of the environment"
  (let ((output (outcome-output
                 (run-small-driver
                  "(format t \"~S\" (list (environment-text \"GIVEN\")
                                          (environment-text \"EMPTY\" 1)
                                          (environment-text \"MISSING\")
                                          (base-name (find-compiler))))"
                  :environment '(("GIVEN" . "x") ("EMPTY" . "") ("MISSING") ("VES" . "/bin/sh"))))))
    (demand (starts-with "(\"x\" 1 NIL " output) (format nil "~A is right" output))))
