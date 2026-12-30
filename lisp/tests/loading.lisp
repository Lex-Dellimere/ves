;;;; Checks of the loader: start time, many starts, and starts with nothing compiled.

(in-package :ves-base-tests)

(defparameter *lisp-folder* (project-path "lisp"))

(defun copy-base (work)
  "A copy of the base with nothing compiled. Returns its folder lisp."
  (copy-folder *lisp-folder* (join-path work "lisp") :except '("tests")))

(define-check "200 starts, four at a time"
  (with-work-folder (work)
    (let ((driver (write-driver work "(run-driver (lambda () (print-line \"here\") 0))")))
      (demand-equal (make-list 200 :initial-element (format nil "here~%"))
                    (run-jobs (lambda (number)
                                (declare (ignore number))

                                (let ((outcome (run-program (list-driver-words driver))))
                                  (concatenate 'string (outcome-output outcome)
                                               (outcome-errors outcome))))
                              (make-list 200)
                              :jobs 4)))))

(defun measure-processor-seconds (words)
  "The time of all processors for the program, which a busy machine changes little."
  (let* ((outcome (run-program (list* "sh" "-c" "\"$@\"; times" "sh" words)))
         (parts (split-words (replace-text (outcome-output outcome) "m" " "))))
    (flet ((read-part (index)
             (read-from-string (cut-ending "s" (nth index parts)))))
      (+ (read-part 5) (read-part 7)))))

(define-check "a compiled base loads in less than 0.2 s"
  (with-work-folder (work)
    (let* ((words (list-driver-words (write-driver work "")))
           (least (loop repeat 5 minimize (measure-processor-seconds words))))
      (demand (< least 0.2) (format nil "~,3F s is less than 0.2 s" least)))))

(define-check "three drivers start at the same moment with nothing compiled"
  (with-work-folder (work)
    (let* ((base (copy-base work))
           (driver (write-driver work
                                 "(run-driver (lambda () (print-line \"here\") 0))"
                                 :base base)))
      (demand-equal (make-list 3 :initial-element (format nil "here~%"))
                    (run-jobs (lambda (number)
                                (declare (ignore number))

                                (let ((outcome (run-program (list-driver-words driver))))
                                  (concatenate 'string (outcome-output outcome)
                                               (outcome-errors outcome))))
                              '(1 2 3)
                              :jobs 3))
      (demand-equal nil (list-files base :pattern "*.fasl" :is-deep t))
      (demand-equal nil (list-files (join-path work "build/lisp") :pattern "*.unfinished"))
      (demand (> (length (list-files (join-path work "build/lisp") :pattern "*.fasl")) 10)
              "the compiled files stand in build/lisp"))))

(define-check "a changed file, also one that others build on, is compiled again"
  (with-work-folder (work)
    (let ((driver (write-driver work "(ves-loader:load-parts \"first\" \"second\")
                                      (princ (cl-user::say-it))"))
          (first (join-path work "first.lisp")))
      (write-text first "(defmacro cl-user::it () \"one\")")
      (write-text (join-path work "second.lisp") "(defun cl-user::say-it () (cl-user::it))")
      (demand-equal "one" (outcome-output (run-program (list-driver-words driver))))
      (write-text first "(defmacro cl-user::it () \"two\")")
      (demand-equal "two" (outcome-output (run-program (list-driver-words driver)))))))

(define-check "a file that does not compile is a fault, and a missing function a warning"
  (with-work-folder (work)
    (let ((driver (write-driver work "(ves-loader:load-parts \"part\") (princ 1)"))
          (part (join-path work "part.lisp")))
      (write-text part "(defun cl-user::broken () (list 1)")
      (demand-equal 2 (outcome-code (run-program (list-driver-words driver))))
      (write-text part "(defun cl-user::broken () (cl-user::missing))")

      (let ((outcome (run-program (list-driver-words driver))))
        (demand-equal "1" (outcome-output outcome))
        (demand (contains "undefined function: COMMON-LISP-USER::MISSING" (outcome-errors outcome))
                "the missing function is named")))))

(define-check "the system loads with ASDF too"
  (let ((outcome (run-program
                  (list "sbcl" "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit"
                        "--eval" "(require :asdf)"
                        "--eval" (format nil "(asdf:initialize-output-translations
                                               '(:output-translations (t (~S \"asdf\" :**/ :*.*.*))
                                                 :ignore-inherited-configuration))"
                                         (project-path "build/lisp/"))
                        "--eval" (format nil "(asdf:load-asd ~S)"
                                         (join-path *lisp-folder* "ves-base.asd"))
                        "--eval" "(asdf:load-system \"ves-base\")"
                        "--eval" "(princ (find-symbol \"RUN-PROGRAM\" :ves-base))"))))
    (demand (not (contains "WARNING" (outcome-errors outcome))) "nothing warns")
    (demand (contains "RUN-PROGRAM" (outcome-output outcome)) "the package is there")))
