;;;; Builds programs for Linux on each processor, runs them and compares the numbers they print.

(defpackage :program-runs
  (:use :cl :ves-base)
  (:export #:program #:make-program #:program-text #:program-numbers
           #:list-targets #:find-runner #:is-target-of-64-bits #:build-program #:run-program-on
           #:write-settings #:compare-programs))

(in-package :program-runs)

(defparameter *runners*
  '(("LinuxX86_64")
    ("LinuxArm64" "qemu-aarch64")
    ("LinuxThumb" "qemu-arm")
    ("LinuxRISCV64" "qemu-riscv64")
    ("LinuxRISCV32" "qemu-riscv32"))
  "Each target with the words before the program.")

(defstruct program
  "The numbers are those that it has to print."
  text
  numbers)

(defstruct job
  seed
  target)

(defun list-targets ()
  (mapcar #'first *runners*))

(defun find-runner (target)
  "The words before a program for the target."
  (rest (assoc target *runners* :test #'string=)))

(defun is-target-of-64-bits (target)
  (and (member target '("LinuxX86_64" "LinuxArm64" "LinuxRISCV64") :test #'string=)
       t))

(defun write-settings (target proof)
  (format nil "build: Project = Project {~%~
               ~4Tentry = \"src/main.ves\",~%~
               ~4Ttarget = ~A,~%~
               ~4Tproof = ~A,~%~
               ~4Tfaults = Restart { limit = 0, within = 1s, then = Exit },~%~
               }~%"
          target proof))

(defun write-project (folder settings program)
  (write-text (join-path folder "build.ves") settings)
  (write-text (join-path folder "src/main.ves") (program-text program))
  (copy-file (project-path "tests/programs/shared/show.ves") (join-path folder "src/show.ves")))

;;; One program

(defun describe-end (what outcome)
  (if (outcome-timed-out outcome)
      (format nil "~A takes too long" what)
      (format nil "~A fails: ~A"
              what
              (cut-text (join-texts (list (outcome-output outcome) (outcome-errors outcome)))
                        500))))

(defun run-compiler (seconds &rest words)
  "NIL, or what is wrong."
  (let ((outcome (run-program (cons (find-compiler) words) :seconds seconds)))
    (unless (has-succeeded outcome)
      (describe-end (format nil "ves ~A" (first words)) outcome))))

(defun compare-numbers (printed wanted)
  (let* ((numbers (mapcar #'parse-integer (split-words printed)))
         (place (mismatch numbers wanted)))
    (when place
      (format nil "number ~D is ~A, wanted ~A" place (nth place numbers) (nth place wanted)))))

(defun build-program (folder settings program)
  "NIL, or what the compiler says when it refuses."
  (write-project folder settings program)
  (run-compiler 60 folder))

(defun run-program-on (target folder wanted)
  "NIL, or how the numbers differ that the program of the folder prints."
  (let ((outcome (run-program (append (find-runner target)
                                      (list (join-path folder "build/program")))
                              :seconds 30)))
    (if (outcome-timed-out outcome)
        (describe-end "the program" outcome)
        (compare-numbers (outcome-output outcome) wanted))))

(defun check-job (job write-program proof is-laid-out)
  "NIL, or what is wrong."
  (let ((program (funcall write-program (job-seed job) (job-target job)))
        (target (job-target job)))
    (with-work-folder (folder)
      (write-project folder (write-settings target proof) program)

      (or (and is-laid-out
               (funcall is-laid-out (job-seed job))
               (run-compiler 30 "fmt" folder))
          (run-compiler 60 folder)
          (run-program-on target folder (program-numbers program))))))

;;; All programs

(defun compare-programs (write-program &key count targets (proof "Errors") is-laid-out)
  "Write-program gets a seed and a target and gives a program. Is-laid-out says for a seed whether
ves fmt lays the text out first. Gives the exit code."
  (report-tally (check-all (lambda (job)
                             (check-job job write-program proof is-laid-out))
                           (loop for target in (or targets (list-targets))
                                 append (loop for seed below count
                                              collect (make-job :seed seed :target target)))
                           :name (lambda (job)
                                   (format nil "seed ~D for ~A" (job-seed job) (job-target job))))
                "programs are right"))
