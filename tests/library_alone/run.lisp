;;;; Uses each module of the library alone and checks it with the check lines that it holds.

;; A build parses a file of stdlib/ only when something names its module. So a module whose own use
;; lines miss something that it needs shows here. VES is the compiler.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :run-library-alone
  (:use :cl :ves-base :ves-base/patterns :ves-tests))

(in-package :run-library-alone)

(defparameter *parts* '("core" "stdlib" "targets/LinuxX86_64"))
(defparameter *linux* (project-path "tests/programs/shared/build.ves"))
(defparameter *board* (project-path "tests/boards/blinky/build.ves"))
(defparameter *kernel* (project-path "examples/kernel_disk/build.ves"))

(defun read-module-name (path)
  (or (second (find-match "(?m)^module ([\\w:]+) \\{" (read-text path)))
      (error "~A declares no module" path)))

(defun list-modules ()
  (loop for part in *parts*
        for folder = (project-path part)
        append (loop for path in (list-files folder :pattern "*.ves" :is-deep t)
                     collect (read-module-name (join-path folder path)))))

(defun write-user (place module settings last-line)
  "A program that only uses the module."
  (write-text (join-path place "build.ves")
              (replace-matches "proof = \\w+" (read-text settings) "proof = Errors"))
  (write-text (join-path place "src/main.ves")
              (format nil "use ~A

reactor Main {
    on start {
        ~A
    }
}
" module last-line)))

(defun check-user (compiler place module settings last-line)
  (write-user place module settings last-line)

  (run-program (list compiler "check" place "library") :seconds 120 :stack :unlimited))

(defun judge-module (compiler place module)
  "NIL, or the first message on the module. A module for a chip goes to a board, and one that
reaches the ports of a PC goes to a kernel."
  (let ((checked (check-user compiler place module *linux* "Linux::exit(0)")))
    (when (contains "which this target does not have" (outcome-errors checked))
      (setf checked (check-user compiler place module *board* "Log::info(\"ready\")")))

    (when (contains "is not allowed in a Linux process" (outcome-errors checked))
      (setf checked (check-user compiler place module *kernel* "Log::info(\"ready\")")))

    (unless (has-succeeded checked)
      (format nil "ends with ~D: ~A"
              (find-shell-code checked)
              (cut-text (string-trim '(#\Space #\Newline) (outcome-errors checked)) 300)))))

(defun main (&key words)
  (with-work-folder (work)
    (let* ((compiler (find-compiler))
           (chosen (remove-if-not (lambda (name) (contains (or (first words) "") name))
                                  (list-modules)))
           (places (loop for name in chosen
                         for number from 0
                         collect (list name (join-path work (format nil "~D" number))))))
      (report-tally (check-all (lambda (pair)
                                 (judge-module compiler (second pair) (first pair)))
                               places
                               :jobs 4
                               :name #'first)
                    "modules stand alone"))))

(run-driver #'main
            :about "Uses each module of the library alone."
            :words "[part of a module name]")
