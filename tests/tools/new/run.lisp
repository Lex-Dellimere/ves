;;;; Holds ves new to the templates and the boards there are.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/json")
(ves-loader:load-parts "../../running/checks" "projects" "refusals")

(defpackage :run-new-tests
  (:use :cl :ves-base :new-projects :refusals))

(in-package :run-new-tests)

(defun name-check (check)
  (destructuring-bind (function &optional board) check
    (format nil "~(~A~)~@[ ~A~]" function board)))

(defun run-check (check)
  "NIL, since what is wrong is a fault."
  (with-work-folder (folder)
    (apply (first check) folder (rest check)))

  nil)

(defun list-checks ()
  (append (loop for board in (cons nil (list-boards))
                collect (list 'check-new-project board))
          '((check-board-in-small-letters) (check-light) (check-writes-over-nothing)
            (check-empty-folder) (check-wrong-names) (check-good-names)
            (check-names-like-modules) (check-usage) (check-wrong-boards))))

(defun main ()
  (report-tally (check-all #'run-check (list-checks) :name #'name-check)
                "checks of ves new hold"))

(run-driver #'main :about "Tests ves new for this computer and each board. VES names the compiler.")
