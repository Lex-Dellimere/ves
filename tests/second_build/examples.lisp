;;;; Runs each example that both compilers have built, and compares the logs.

(in-package :second-build)

(defparameter *seconds-of-an-example* 4)

(defparameter *board-runners*
  '(("FeatherF405" "qemu-system-arm" "-icount" "shift=3,sleep=off" "-M" "netduinoplus2"
     "-display" "none" "-monitor" "none" "-serial" "null" "-semihosting-config"
     "enable=on,target=native" "-kernel")
    ("QemuVirt" "qemu-system-riscv32" "-icount" "shift=3,sleep=off" "-M" "virt" "-bios" "none"
     "-display" "none" "-monitor" "none" "-serial" "stdio" "-kernel")
    ("QemuVirt64" "qemu-system-riscv64" "-icount" "shift=3,sleep=off" "-M" "virt" "-bios" "none"
     "-display" "none" "-monitor" "none" "-serial" "stdio" "-kernel")))

(defun find-board (build)
  (second (find-match "board = ([A-Za-z0-9_]*)" build)))

(defun find-runner (build)
  "The words in front of the program, and whether it can run on this computer at all."
  (let ((target (find-target build))
        (row (assoc (find-board build) *board-runners* :test #'equal)))
    (cond
      (row (values (rest row) t))
      ((equal target "LinuxX86_64") (values '() t))
      ((find-emulator target) (values (find-emulator target) t))
      (t (values '() nil)))))

(defun talks-to-a-board (example)
  "The half for a desk sends again and again until a board answers, so the clock decides its log."
  (ends-with "/desk" example))

(defun list-examples ()
  (loop for path in (list-files (project-path "examples") :pattern "build.ves" :is-deep t)
        for example = (folder-of path)
        unless (or (contains "/build/" path) (talks-to-a-board example))
          collect example))

(defun build-example (compiler example folder)
  "The path of the program, or NIL when the compiler refuses it."
  (copy-folder (project-path "examples" example) folder)

  (when (is-folder (join-path folder "build"))
    (delete-folder (join-path folder "build")))

  (when (has-succeeded (build-project compiler folder :seconds 60))
    (join-path folder "build" "program")))

(defun find-log (runner program)
  "What the program says in a few seconds, and whether it came to its end."
  (let ((outcome (run-program (append runner (list program))
                              :join-errors t
                              :seconds *seconds-of-an-example*)))
    (values (split-lines (outcome-output outcome))
            (not (outcome-timed-out outcome)))))

(defun compare-lines (one other are-whole)
  "The first difference, or NIL. The last line of a log that was cut off may lack its end."
  (let ((length (if are-whole
                    (max (length one) (length other))
                    (1- (min (length one) (length other))))))
    (loop for place below length
          for one-line = (nth place one)
          for other-line = (nth place other)
          unless (equal one-line other-line)
            return (format nil "line ~d is ~s and in the second build ~s"
                           (1+ place) one-line other-line))))

(defun compare-logs (runner program second-program)
  (multiple-value-bind (one one-ends) (find-log runner program)
    (multiple-value-bind (other other-ends) (find-log runner second-program)
      (compare-lines one other (and one-ends other-ends)))))

(defun check-example (example compiler second-compiler work)
  "What differs between the logs of both builds, or NIL."
  (let* ((name (replace-text example "/" "_"))
         (program (build-example compiler example (join-path work "one" name)))
         (second-program (build-example second-compiler example (join-path work "two" name))))
    (cond
      ((and program second-program)
       (multiple-value-bind (runner can-run)
           (find-runner (read-text (project-path "examples" example "build.ves")))
         (when can-run
           (compare-logs runner program second-program))))
      ((or program second-program) "builds with one of the compilers alone"))))
