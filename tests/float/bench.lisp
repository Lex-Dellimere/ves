;;;; Builds and runs the programs of the float tests, and counts what they get wrong.
(defpackage :float-bench
  (:use :cl :ves-base)
  (:export #:ask-program #:bench-count #:bench-target #:check-with-unit #:copy-program
           #:count-small #:find-program #:list-targets #:make-bench #:make-unit-cases #:note-result
           #:note-wrong-lines #:read-words #:report-bench #:run-build #:start-chance #:word-at
           #:write-pairs #:write-words))

(in-package :float-bench)

(defparameter *here* (this-folder))
(defparameter *build-seconds* 60)
(defparameter *most-shown* 5)

(defparameter *runners*
  '(("LinuxArm64" "qemu-aarch64")
    ("LinuxRISCV32" "qemu-riscv32")
    ("LinuxRISCV64" "qemu-riscv64")
    ("LinuxThumb" "qemu-arm")
    ("LinuxCortexM0" "qemu-arm" "-cpu" "cortex-m0")
    ("LinuxX86_64")))

(defstruct bench
  count
  seed
  compiler
  source
  target
  folder
  (cases 0)
  (wrong 0)
  (programs (make-hash-table :test #'equal)))

(defun list-targets ()
  (mapcar #'first *runners*))

(defun count-small (bench)
  "The count for checks that work out each case with fractions."
  (max 100 (floor (bench-count bench) 50)))

(defun start-chance (bench number)
  "The random numbers of one part. Each part has its own, and the seed of the run moves all."
  (make-chance (+ number (* 1000 (bench-seed bench)))))

(defun note-result (bench name cases wrong &optional examples)
  (incf (bench-cases bench) cases)
  (incf (bench-wrong bench) wrong)
  (print-line "~A: ~D cases, ~D wrong" name cases wrong)

  (loop for example in examples
        repeat *most-shown*
        do (print-line "    ~A" example)))

(defun note-wrong-lines (bench name cases wrong-lines)
  (note-result bench name cases (length wrong-lines) wrong-lines))

(defun report-bench (bench)
  "Prints the sum and gives the exit code. A run without a case is no success."
  (print-line "~D cases, ~D wrong" (bench-cases bench) (bench-wrong bench))

  (if (and (plusp (bench-cases bench)) (zerop (bench-wrong bench)))
      0
      1))

(defun run-build (bench folder)
  (run-program (list (bench-compiler bench) folder)
               :seconds *build-seconds*
               :join-errors t))

(defun copy-float-sources (bench folder)
  "The program compiler tests the float code of the compiler itself."
  (let ((source (join-path (bench-source bench) "ves" "base"))
        (target (join-path folder "src" "base")))
    (dolist (name (append '("text.ves" "wide.ves")
                          (list-files source :pattern "float*.ves")))
      (copy-file (join-path source name) (join-path target name)))))

(defun set-target (bench folder)
  (let ((settings (join-path folder "build.ves")))
    (write-text settings
                (replace-text (read-text settings) "LinuxX86_64" (bench-target bench)))))

(defun copy-program (bench name &optional (target name))
  "Copies the project of a program into the work folder, and gives the path."
  (let ((folder (join-path (bench-folder bench) target)))
    (copy-folder (join-path *here* name) folder)
    (make-folder (join-path folder "build"))

    folder))

(defun build-program (bench name)
  (let ((folder (copy-program bench name)))
    (when (string= name "compiler")
      (make-folder (join-path folder "src" "base"))
      (copy-float-sources bench folder))

    (when (string= name "native")
      (set-target bench folder))

    (let ((outcome (run-build bench folder)))
      (unless (has-succeeded outcome)
        (error "~A does not compile~%~A" name (outcome-output outcome))))

    (join-path folder "build" "program")))

(defun find-program (bench name)
  "The path of a program, which is built when it is asked for the first time."
  (let ((programs (bench-programs bench)))
    (or (gethash name programs)
        (setf (gethash name programs) (build-program bench name)))))

(defun run-checked (words)
  (let ((outcome (run-program words :join-errors t)))
    (unless (has-succeeded outcome)
      (error "~{~A~^ ~} ended with ~A~%~A" words (outcome-code outcome) (outcome-output outcome)))

    outcome))

(defun ask-program (bench name job cases)
  "Runs a job of a program on a file of cases, and gives the path of its results."
  (let ((results (join-path (bench-folder bench) "results"))
        (runner (when (string= name "native")
                  (rest (assoc (bench-target bench) *runners* :test #'string=)))))
    (run-checked (append runner (list (find-program bench name) job cases results)))

    results))

(defun find-unit (bench name)
  "The path of a program in C from the folder unit."
  (let ((tool (join-path (bench-folder bench) (format nil "unit_~A" name))))
    (unless (is-file tool)
      (run-checked (list "gcc" "-O1" "-frounding-math" "-o" tool
                         (join-path *here* "unit" (format nil "~A.c" name))
                         "-lm")))

    tool))

(defun make-unit-cases (bench style size)
  "The path of a file with random pairs. STYLE is a letter of unit/random_cases.c."
  (let ((path (join-path (bench-folder bench) (format nil "~A~D" style size))))
    (unless (is-file path)
      (run-checked (list (find-unit bench "random_cases")
                         (string style)
                         (format nil "~D" (bench-count bench))
                         (format nil "~D" (+ 2026 size (* 1000 (bench-seed bench))))
                         (format nil "~D" size)
                         path)))

    path))

(defun read-counts (line)
  "The two numbers of a line such as a4n: 100 cases, 0 wrong. NIL if it is another line."
  (let ((words (split-words (or line ""))))
    (when (and (= (length words) 5) (string= (third words) "cases,"))
      (values (parse-integer (second words)) (parse-integer (fourth words))))))

(defun check-with-unit (bench tool name job cases &optional (title "the unit"))
  "Runs a job and lets a program in C judge its results."
  (let* ((results (ask-program bench name job cases))
         (outcome (run-program (list (find-unit bench tool) job cases results)))
         (lines (split-lines (outcome-output outcome))))
    (multiple-value-bind (count wrong) (read-counts (first (last lines)))
      (unless count
        (error "~A: ~A gave no answer~%~A~A"
               job title (outcome-output outcome) (outcome-errors outcome)))

      (note-result bench
                   (format nil "~A ~A against ~A" name job title)
                   count
                   wrong
                   (butlast lines)))))

(defun put-word (octets place word)
  (dotimes (i 8)
    (setf (aref octets (+ place i)) (ldb (byte 8 (* 8 i)) word))))

(defun write-words (bench words)
  "Writes words of 64 bits, the low byte first, and gives the path."
  (let ((path (join-path (bench-folder bench) "cases"))
        (octets (make-array (* 8 (length words)) :element-type '(unsigned-byte 8))))
    (loop for word in words
          for place from 0 by 8
          do (put-word octets place word))
    (write-bytes path octets)

    path))

(defun write-pairs (bench pairs)
  (write-words bench (loop for (one . two) in pairs
                           collect one
                           collect two)))

(defun read-words (path)
  "The bytes of a file of words, for word-at."
  (read-bytes path))

(defun word-at (octets index)
  "The word of 64 bits at an index. It is a fault if the results end before it."
  (let ((place (* 8 index))
        (word 0))
    (dotimes (i 8 word)
      (setf (ldb (byte 8 (* 8 i)) word) (aref octets (+ place i))))))
