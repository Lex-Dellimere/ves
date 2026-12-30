;;;; Builds what no build may accept: run_refused.lisp [pattern]. SHOW=1 prints the messages.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-refused
  (:use :cl :ves-base :ves-tests))

(in-package :run-refused)

(defparameter *compiler* (find-compiler))
(defparameter *refused* (project-path "tests/refused"))
(defparameter *projects* (project-path "tests/refused_projects"))
(defparameter *shared* (project-path "tests/programs/shared"))
(defparameter *codes-that-warn* '("V0221" "V0222" "V0223" "V0903"))

(defparameter *places*
  (mapcar #'split-words (split-lines (read-text (join-path *refused* "places.txt")))))

(defun list-cases ()
  "A file of refused/ is a program for Linux, and a folder of refused_projects/ a whole project."
  (append (loop for path in (list-files *refused* :pattern "V*.ves" :is-deep t)
                collect (cut-ending ".ves" path))
          (loop for project in (list-folders *projects*)
                collect (join-path "projects" project))))

(defun prepare-project (name folder)
  (copy-file (join-path *shared* "build.ves") (join-path folder "build.ves"))
  (copy-folder (join-path *projects* (base-name name)) folder)

  (when (string= name "projects/V1609_no_build_ves")
    (delete-path (join-path folder "build.ves"))))

(defun prepare-file (name folder)
  "refused/proven/ is at the level Contracts, and refused/board/ for a FeatherF405 at Errors."
  (let* ((is-for-board (contains "board/" name))
         (build (read-text (join-path (if is-for-board (join-path *refused* "board") *shared*)
                                      "build.ves")))
         (level (if (contains "proven/" name) "proof = Contracts" "proof = Flow")))
    (write-text (join-path folder "build.ves") (replace-text build "proof = Flow" level))
    (copy-file (join-path *refused* (format nil "~A.ves" name)) (join-path folder "src/main.ves"))

    (unless is-for-board
      (copy-file (join-path *shared* "show.ves") (join-path folder "src/show.ves")))))

(defun judge-refusal (name folder outcome)
  "NIL if the first message has the code of the name and the place that places.txt gives. A file
without a place there is asked only for its code."
  (let* ((code (first (split-text (base-name name) "_")))
         (kind (if (member code *codes-that-warn* :test #'string=) "warning" "error"))
         (messages (remove kind (read-messages (outcome-errors outcome))
                           :key #'message-kind :test-not #'string=))
         (codes (mapcar #'message-code messages))
         (found-place (and messages (message-place (first messages)))))
    (destructuring-bind (&optional (place found-place) (count "1"))
        (rest (assoc name *places* :test #'string=))
      (cond ((not (and (equal (first codes) code) (equal found-place place)))
             (format nil "gave ~A ~A, wanted ~A ~A" (first codes) found-place code place))
            ((not (eql (outcome-code outcome) (if (string= kind "error") 1 0)))
             (format nil "ended with ~A" (outcome-code outcome)))
            ((and (assoc name *places* :test #'string=)
                  (/= (length messages) (parse-integer count)))
             (format nil "gave ~D messages: ~{~A~^ ~}" (length messages) codes))
            ((and (string= kind "error") (is-file (join-path folder "build/program")))
             "leaves a program behind")))))

(defun must-build (name)
  "refused/fixed/ holds the same names with the help of the message carried out."
  (or (starts-with "fixed/" name)
      (starts-with "projects/builds_" name)))

(defun check-case (name work)
  (let ((folder (join-path work name)))
    (if (starts-with "projects/" name)
        (prepare-project name folder)
        (prepare-file name folder))

    (write-text (join-path folder "build/program") "old")

    (let ((outcome (run-program (list *compiler* "build" folder)
                                :seconds 200
                                :processor-seconds 10)))
      (when (environment-text "SHOW")
        (print-line "== ~A, exit ~A~%~A" name (outcome-code outcome) (outcome-errors outcome)))

      (cond ((not (must-build name))
             (judge-refusal name folder outcome))
            ((not (has-succeeded outcome))
             (format nil "does not build: ~A" (join-first-lines (outcome-errors outcome) 2)))))))

(defun main (&key words)
  (with-work-folder (work)
    (let ((names (choose-names (list-cases) (first words))))
      (report-tally (check-all (lambda (name) (check-case name work)) names)
                    "are refused as they should be"))))

(run-driver #'main
            :about "Builds what no build may accept."
            :words "[pattern of a name]")
