;;;; Runs a program here with one on the simulated Pico 2, joined by the USB cable.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-cable
  (:use :cl :ves-base :ves-tests))

(in-package :run-cable)

(defun build-end (compiler work end)
  "What the compiler says on one end of the cable."
  (let ((folder (join-path work end)))
    (copy-folder (project-path "examples/alph/usb_light" end) folder)

    (outcome-output (run-program (list compiler folder) :join-errors t))))

(defun join-ends (work)
  (prepare-simulator)
  (run-program (call-simulator "join_pico2.lisp"
                               (join-path work "board/build/program")
                               (join-path work "desk/build/program")
                               "--switches" "10")
               :join-errors t
               :seconds 60))

(defun describe-failure (printed log)
  (let ((lines (split-lines printed))
        (first-error (find-if (lambda (line) (starts-with "error" line)) (split-lines log))))
    (format nil "~{~A ~}~@[~A~]" (last lines 3) first-error)))

(defun main ()
  (with-work-folder (work)
    (let* ((compiler (find-compiler))
           (log (format nil "~A~A"
                        (build-end compiler work "board")
                        (build-end compiler work "desk")))
           (joined (join-ends work)))
      (cond ((has-succeeded joined)
             (print-line "the light switches ten times over the cable")
             0)
            (t
             (print-line "FAIL ~A" (describe-failure (outcome-output joined) log))
             1)))))

(run-driver #'main :about "Runs two programs joined by the USB cable of a simulated Pico 2.")
