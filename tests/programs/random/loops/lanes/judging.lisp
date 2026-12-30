;;;; Builds a program of loops for each size of lanes, runs it and compares what it shows.

(defpackage :lanes-judging
  (:use :cl :ves-base :compiling :lanes-nodes :lanes-text :lanes-model)
  (:import-from :random-platforms #:find-linux-platform #:platform-runner)
  (:export #:bench #:make-bench #:bench-compiler #:bench-target #:is-board #:list-lane-sizes
           #:find-target #:choose-sizes #:check-program #:try-program #:describe-found
           #:found-lanes #:found-loops #:found-message))

(in-package :lanes-judging)

(defparameter *board* "FeatherF405")

(defparameter *board-build*
  "flash: Region = Region { start = 0x0800_0000, size = 1MiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }

build: Project = Project {
    entry = \"src/main.ves\",
    board = FeatherF405,
    regions = [flash, sram],
    proof = Flow,
    faults = Restart { limit = 0, within = 1s, then = ResetBoard },
}
")

(defparameter *board-runner*
  '("qemu-system-arm" "-M" "netduinoplus2" "-display" "none" "-monitor" "none" "-serial" "stdio"
    "-semihosting-config" "enable=on,target=native" "-kernel"))

(defparameter *seconds-of-a-run* 20)

(defstruct bench
  "The compiler and where its programs run."
  compiler
  target)

(defstruct found
  "What differs with one size of lanes: the loops, or only a message when nothing ran."
  lanes
  loops
  message)

(defun is-board (target)
  (string= target *board*))

(defun list-lane-sizes (target)
  "The sizes that this processor has on x86-64, and only the usual one elsewhere."
  (if (string/= target "LinuxX86_64")
      (list nil)
      (let ((flags (read-text "/proc/cpuinfo")))
        (append (list 128)
                (when (contains "avx2" flags)
                  (list 256))
                (when (every (lambda (part) (contains (format nil "avx512~a" part) flags))
                             '("f" "bw" "dq" "vl"))
                  (list 512))))))

(defun find-target (target)
  (or target "LinuxX86_64"))

(defun choose-sizes (target sizes)
  "The sizes that are asked for, or else all of the target."
  (if sizes
      (mapcar #'parse-integer sizes)
      (list-lane-sizes target)))

(defun print-linux-build (target)
  "The build file of the random programs, for a target of Linux."
  (let ((text (read-text (project-path "tests" "programs" "shared" "build.ves"))))
    (replace-text (replace-text text "LinuxX86_64" target)
                  "limit = 0, within = 1s"
                  "limit = 2, within = 1000s")))

(defun prepare-folder (folder target lanes)
  (let ((text (if (is-board target) *board-build* (print-linux-build target)))
        (proof (format nil "    proof = Flow,~%")))
    (unless (is-board target)
      (copy-file (project-path "tests" "programs" "shared" "show.ves")
                 (join-path folder "src" "show.ves")))

    (when lanes
      (setf text (replace-text text proof (format nil "~a    lanes = ~d,~%" proof lanes))))

    (write-text (join-path folder "build.ves") text)))

(defun read-results (bench folder)
  "The numbers that the program shows, and how it ends."
  (let* ((target (bench-target bench))
         (program (find-program folder))
         (words (if (is-board target)
                    (append *board-runner* (list program))
                    (append (platform-runner (find-linux-platform target)) (list program "0"))))
         (outcome (run-program words :seconds *seconds-of-a-run*)))
    (cond
      ((outcome-timed-out outcome) (values '() "timeout"))
      ((is-board target)
       (values (split-words (outcome-errors outcome))
               (format nil "exit ~d" (find-exit-code outcome))))
      (t (values (split-words (outcome-output outcome))
                 (format nil "exit ~d ~a"
                         (find-exit-code outcome)
                         (cut-text (outcome-errors outcome) 200)))))))

(defun compare-results (wanted shown end)
  "Gives the list of loop, wanted value and shown value of what differs, and a message."
  (if (/= (length shown) (length wanted))
      (destructuring-bind (index . value)
          (nth (min (length shown) (1- (length wanted))) wanted)
        (values (list (list index value end))
                (format nil "~d of ~d results, ~a" (length shown) (length wanted) end)))
      (values (loop for (index . value) in wanted
                    for given in shown
                    unless (string= (format nil "~d" value) given)
                      collect (list index value given))
              "")))

(defun check-program (bench program folder lanes)
  (prepare-folder folder (bench-target bench) lanes)

  (let ((message (build-program (bench-compiler bench)
                                folder
                                (print-lane-program program (is-board (bench-target bench))))))
    (if message
        (values '() message)
        (multiple-value-bind (shown end) (read-results bench folder)
          (compare-results (work-out-program program) shown end)))))

(defun try-size (bench program folder lanes)
  "What differs with this size of lanes, or NIL."
  (multiple-value-bind (wrong message) (check-program bench program folder lanes)
    (when (or wrong (string/= message ""))
      (make-found :lanes lanes
                  :loops (sort (remove-duplicates (mapcar #'first wrong)) #'<)
                  :message (cut-text message 300)))))

(defun try-program (bench program folder sizes)
  "Builds in a folder of its own for each size. Only the folders of what differs stay."
  (loop for lanes in sizes
        for own-folder = (join-path folder (format nil "lanes_~a" (or lanes "usual")))
        for found = (try-size bench program own-folder lanes)
        if found
          collect found
        else
          do (delete-folder own-folder)))

(defun describe-found (found)
  (format nil "~@[ with lanes = ~d~]: loops [~{~d~^, ~}] ~a"
          (found-lanes found)
          (found-loops found)
          (found-message found)))
