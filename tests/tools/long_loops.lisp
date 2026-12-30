;;;; ves report names a loop whose rounds have no useful bound.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(ves-loader:load-parts "small_projects")

(defpackage :long-loops
  (:use :cl :ves-base :small-projects))

(in-package :long-loops)

(defparameter *title* "Loops that run too many rounds")
(defparameter *loop* "src/main.ves:6: up to 4294967295 rounds")
(defparameter *plain-function* "rounds(size: u32) = u32 -> size")
(defparameter *bounded-function*
  (format nil "type Few: u32 ? 0..32~%~%rounds(size: u32) = Few -> clamp(size, Few)"))

(defun report-on (function)
  "What the report says of the project with that function."
  (with-work-folder (folder)
    (copy-folder (join-path (this-folder) "long_loops") folder :except '("build"))

    (let ((path (join-path folder "src/main.ves")))
      (write-text path (replace-once (read-text path) *plain-function* function)))

    (outcome-output (run-ves (list "report" folder) :seconds 30))))

(defun check-loop-without-bound ()
  (let ((report (report-on *plain-function*)))
    (unless (and (contains *title* report) (contains *loop* report))
      "the loop is not in the report")))

(defun check-loop-with-bound ()
  (let ((report (report-on *bounded-function*)))
    (cond ((not (contains "Functions" report)) "there is no report")
          ((contains *title* report) "a loop with a bound is in the report"))))

(defun main ()
  (report-tally (check-all #'funcall '(check-loop-without-bound check-loop-with-bound)
                           :name #'string-downcase)
                "reports on long loops are right"))

(run-driver #'main :about "Tests what ves report says of long loops. VES names the compiler.")
