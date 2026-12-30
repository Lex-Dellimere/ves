;;;; The options of check, build, report and fmt, with and without a folder in front.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(ves-loader:load-parts "small_projects")

(defpackage :options
  (:use :cl :ves-base :small-projects))

(in-package :options)

(defparameter *calls*
  '((0 "{" "report" "--json")
    (0 "{" "report" "." "--json")
    (0 "Memory" "report")
    (0 "" "check" "all")
    (0 "" "check" "." "all")
    (0 "" "check" "library")
    (0 "" "check" "." "library")
    (0 "" "check" "--all")
    (0 "" "check" "." "--all")
    (0 "" "build" "all")
    (0 "" "--all")
    (1 "There is no file and no folder at --nope." "check" "--nope")
    (1 "There is no file and no folder at nope." "report" "nope"))
  "The exit code, the start of what is printed, and the words.")

(defparameter *calls-with-a-folder-all*
  '((1 "error[V1609]" "check" "all")
    (1 "not laid out: " "fmt" "--check" "src" "all")
    (0 "laid out: " "fmt" "src" "all")
    (0 "" "fmt" "--check" "src" "all")
    (1 "ves fmt: there is no .ves file at nowhere" "fmt" "--check" "nowhere" "src")))

(defparameter *calls-of-a-board*
  '((0 "" "check" "." "--board" "FeatherF405")
    (0 "" "build" "." "--board" "FeatherF405")
    (1 "error[V" "check" "." "--board" "Nowhere")))

(defparameter *blink*
  "reactor Main {
    owns led: Pin = Board::led

    on every 500ms {
        GPIO::toggle(led)
    }
}
")

(defun write-board-project (folder)
  "It has the memories of the Feather, and names no board that there is."
  (write-project folder
                 (replace-once (read-text (project-path "tests/running/projects/board/build.ves"))
                               "FeatherF405"
                               "Elsewhere")
                 *blink*))

(defun check-call (folder call)
  "NIL, or what is wrong."
  (destructuring-bind (code start . words) call
    (let* ((outcome (run-ves words :folder folder :join-errors t :seconds 60))
           (printed (outcome-output outcome)))
      (unless (and (eql (outcome-code outcome) code) (starts-with start printed))
        (format nil "exit code ~A, ~A" (outcome-code outcome)
                (first (split-lines printed)))))))

(defun check-calls (folder calls tally)
  "One after the other, since each works on the files that the last one left."
  (loop for call in calls
        for words = (cddr call)
        for problem = (check-call folder call)
        do (if problem
               (count-bad tally (format nil "ves~{ ~A~}: ~A" words problem))
               (count-good tally))))

(defun write-function (name number)
  (format nil "~A() = u32 {~%    ~D~%}~%" name number))

(defun main ()
  (let ((tally (make-tally)))
    (with-work-folder (folder)
      (write-project folder (read-settings) *good-main*)
      (check-calls folder *calls* tally)

      (make-folder (join-path folder "all"))
      (check-calls folder (list (first *calls-with-a-folder-all*)) tally)

      (write-files folder
                   "src/long.ves" (write-function "one" 3)
                   "all/long.ves" (write-function "two" 4))
      (check-calls folder (rest *calls-with-a-folder-all*) tally))

    (with-work-folder (folder)
      (write-board-project folder)
      (check-calls folder *calls-of-a-board* tally))

    (report-tally tally "calls with options are right")))

(run-driver #'main :about "Tests the options of the commands. VES names the compiler.")
