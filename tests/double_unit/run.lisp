;;;; Builds programs that use the f64 unit of the RP2350, and runs them in the simulated Pico 2.

;; run.lisp [CALLS], with the compiler in VES. Each run takes new numbers.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")

(defpackage :run-double-unit
  (:use :cl :ves-base :ves-base/patterns))

(in-package :run-double-unit)

(defparameter *library* '("core" "chips" "boards" "stdlib" "targets"))

(defparameter *switch* "uses_double_unit: bool = ")

(defun lay-out (folder is-on)
  "A copy of the library and the compiler with the switch of the unit on or off."
  (dolist (name *library*)
    (copy-folder (project-path name) (join-path folder name)))

  (make-folder (join-path folder "build"))
  (copy-file (find-compiler) (join-path folder "build/ves"))

  (let* ((path (join-path folder "chips/RP2350/rp2350.ves"))
         (wanted (concatenate 'string *switch* (if is-on "true" "false"))))
    (write-text path (replace-matches (concatenate 'string *switch* "\\w+")
                                      (read-text path)
                                      wanted)))

  folder)

(defun build-project (home name)
  "Builds a project of this test in a copy of the library. Returns the path of the ELF file."
  (let ((project (join-path home "projects" name)))
    (copy-folder (project-path "tests/double_unit" name) project :except '("build"))

    (when (string= name "restarts")
      (dolist (file '("comparison.ves" "draws.ves"))
        (copy-file (project-path "tests/double_unit/board/src" file)
                   (join-path project "src" file))))

    (let ((outcome (run-program (list (join-path home "build/ves") "build" project)
                                :stack :unlimited)))
      (unless (has-succeeded outcome)
        (error "~A does not build: ~A" name (outcome-errors outcome))))

    (join-path project "build/program")))

(defun run-simulator (program milliseconds &rest more)
  "What the simulated Pico 2 prints."
  (outcome-output
   (run-program (append (list "sbcl" "--script"
                              (project-path "tests/boards/simulator/run_pico2.lisp")
                              program
                              "--host"
                              "--milliseconds" (format nil "~D" milliseconds))
                        more))))

(defun check-steps (home calls)
  "Every operation against exact results, alone and interrupted."
  (has-succeeded
   (run-program (list "sbcl" "--script" (project-path "tests/double_unit/run_steps.lisp")
                      (build-project home "program")
                      calls)
                :take-line #'print-line)))

(defun find-mixed (home)
  (second (find-match "mixed (\\d+)" (run-simulator (build-project home "mixed") 700))))

(defun check-mixed (with without)
  "A calculation in f64 gives the same with the unit and without it."
  (let ((one (find-mixed with))
        (two (find-mixed without)))
    (print-line "with the unit ~A, without it ~A" one two)

    (and one (equal one two))))

(defun check-restart (program late)
  "Faults that come some instructions late hit an operation in the middle."
  (let* ((lines (find-matches "compared (\\d+) wrong (\\d+) stale (\\d+) restarts (\\d+)"
                              (run-simulator program 520 "--late-faults" (format nil "~D" late))))
         (last-line (first (last lines))))
    (print-line "fault ~D instructions late: ~A" late (first last-line))

    (and last-line
         (equal (subseq last-line 2 4) '("0" "0"))
         (> (parse-integer (fifth last-line)) 10))))

(defun check-restarts (home)
  (let ((program (build-project home "restarts")))
    (every (lambda (late) (check-restart program late)) '(60 90 130))))

(defun main (&key words)
  (with-work-folder (folder)
    (let ((with (lay-out (join-path folder "with") t))
          (without (lay-out (join-path folder "without") nil)))
      (build-project without "board")

      (cond ((and (check-steps without (or (first words) "4000"))
                  (check-mixed with without)
                  (check-restarts with))
             (print-line "the f64 unit of the RP2350 is right")
             0)
            (t (print-line "FAIL the f64 unit of the RP2350")
               1)))))

(run-driver #'main
            :about "Runs the f64 operations of the RP2350 in the simulated Pico 2."
            :words "[CALLS], else 4000 of each operation")
