;;;; Tests ves put, listen, run and live with a Pico 2 or a Pico that the test plays:
;;;; sbcl --script tests/live/on_a_board.lisp [part of a name ...]
;;;;
;;;; Each part runs in a process with its own view of /dev, /sys and the mounts, so nothing on this
;;;; computer is touched, also no board on the desk.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(load (merge-pathnames "board/all_parts.lisp" *load-truename*))

(defpackage :on-a-board
  (:use :cl :ves-base :parts))

(in-package :on-a-board)

(defparameter *packages*
  '(:put-tests :refusal-tests :speaking-tests :caller-tests :live-tests :true-program-tests))

(defparameter *driver* (join-path (this-folder) "on_a_board.lisp"))

(defparameter *most-seconds* 150)

(defun describe-failure (outcome)
  (if (outcome-timed-out outcome)
      (format nil "it took longer than ~D seconds~%~A" *most-seconds* (outcome-output outcome))
      (outcome-output outcome)))

(defun run-in-private-view (name)
  "Runs one part in a process of its own. The folder stays until the view with its mounts is gone."
  (let ((outcome (run-program (list "unshare" "-Urm" "--kill-child" "--fork"
                                    "sbcl" "--script" *driver*
                                    "--folder" *work-folder* name)
                              :join-errors t
                              :seconds *most-seconds*)))
    (unless (has-succeeded outcome)
      (error "~A" (describe-failure outcome)))))

(defun main (&key words folder)
  (cond (folder
         (play-part *packages* (first words) folder)
         0)
        (t (run-parts *packages* words :jobs 8 :play #'run-in-private-view))))

(ves-base:run-driver #'main
                     :about "Tests ves with a played Pico 2 or Pico. VES names the compiler."
                     :words "parts of the names of the tests to run, or none for all"
                     :options '(("--folder PATH" :text nil
                                 "runs one part here, which has to be a view of its own")))
