;;;; Scenes with machines, and the claims that have to hold in them.

(defpackage :machine-claims
  (:use :cl :ves-base)
  (:export #:claim #:scene #:make-scene #:choose-scenes #:judge-scenes))

(in-package :machine-claims)

(defstruct scene
  "check gets what happened in the plan and gives a list of claims."
  name
  plan
  check)

(defstruct (claim (:constructor claim (words holds)))
  words
  holds)

(defun choose-scenes (names scenes)
  "All scenes when there are no names."
  (if names
      (loop for name in names
            collect (or (find name scenes :key #'scene-name :test #'string=)
                        (error "there is no scene ~A" name)))
      scenes))

(defun count-claims (tally scene result)
  (dolist (claim (funcall (scene-check scene) result))
    (let ((line (format nil "~A: ~A" (scene-name scene) (claim-words claim))))
      (if (claim-holds claim)
          (count-good tally line)
          (count-bad tally line)))))

(defun judge-scenes (scenes act words &key jobs show (read-moments #'identity))
  "act gets the plan of a scene and gives what happened. read-moments gives the moments of that, and
show the line of one moment. Gives the exit code."
  (let ((results (run-jobs (lambda (scene) (funcall act (scene-plan scene))) scenes :jobs jobs))
        (tally (make-tally)))

    (loop for scene in scenes
          for result in results
          do (when show
               (format t "~{~A~%~}" (mapcar show (funcall read-moments result))))

             (count-claims tally scene result))

    (report-tally tally words)))
