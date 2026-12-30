;;;; Builds the judges in C and the programs in Ves for the tests of Random, and runs them.

(defpackage :random-bench
  (:use :cl :ves-base)
  (:export #:bench #:open-bench #:bench-seed #:bench-count #:*target-names* #:*host*
           #:failure #:fail #:find-judge #:build-source #:find-program #:run-checked))

(in-package :random-bench)

(defparameter *host* "LinuxX86_64")

(defparameter *runners*
  '(("LinuxX86_64")
    ("LinuxArm64" "qemu-aarch64")
    ("LinuxRISCV64" "qemu-riscv64")
    ("LinuxRISCV32" "qemu-riscv32")
    ("LinuxThumb" "qemu-arm")))

(defparameter *target-names* (mapcar #'first *runners*))

(defparameter *tests-folder* (this-folder))

(defparameter *seconds-of-a-build* 120)

(defparameter *seconds-of-a-run* 300)

(define-condition failure (error)
  ((message :initarg :message :reader read-failure))
  (:report (lambda (failure stream)
             (write-string (read-failure failure) stream)))
  (:documentation "A test that does not hold, as opposed to a slip in the driver."))

(defun fail (control &rest arguments)
  (error 'failure :message (apply #'format nil control arguments)))

(defstruct bench
  "The folder holds a library of its own beside the compiler, the judges and the projects."
  folder
  compiler
  seed
  count)

(defun copy-library (compiler folder)
  "The compiler finds its library beside it. Gives the path of the copy of the compiler."
  (let ((home (join-path folder "home")))
    (dolist (part '("core" "stdlib" "targets" "chips" "boards"))
      (copy-folder (project-path part) (join-path home part)))

    ;; The frame calls the system, which only a module of the library may do.
    (copy-file (project-path "tests" "math" "harness" "testing.ves")
               (join-path home "core" "testing.ves"))

    (let ((own-compiler (join-path home "build" "ves")))
      (make-folder (folder-of own-compiler))
      (copy-file compiler own-compiler)

      own-compiler)))

(defun find-judge (bench name)
  (join-path (bench-folder bench) "judges" name))

(defun find-last-words (outcome)
  "The end of what a program said, on both outputs."
  (flet ((find-end (bytes)
           (let ((text (decode-text bytes)))
             (subseq text (max 0 (- (length text) 300))))))
    (format nil "~a~a" (find-end (outcome-output outcome)) (find-end (outcome-errors outcome)))))

(defun run-checked (words &key input (wanted-code 0))
  "The bytes that a program gives. Another exit code than the wanted one fails, NIL wants none."
  (let ((outcome (run-program words :input input :form :bytes :seconds *seconds-of-a-run*)))
    (when (outcome-timed-out outcome)
      (fail "~a runs over ~d seconds" (base-name (first words)) *seconds-of-a-run*))

    (unless (or (null wanted-code) (eql (outcome-code outcome) wanted-code))
      (fail "~a ends with ~a: ~a"
            (base-name (first words))
            (or (outcome-code outcome) "a signal")
            (find-last-words outcome)))

    (outcome-output outcome)))

(defun build-judge (bench source-name)
  (run-checked (list "gcc" "-O2"
                     "-o" (find-judge bench (base-name source-name ".c"))
                     (join-path *tests-folder* "judges" source-name)
                     "-lmpfr" "-lgmp" "-lm")))

(defun build-judges (bench jobs)
  (make-folder (find-judge bench "."))

  (run-jobs (lambda (source-name)
              (build-judge bench source-name))
            (list-files (join-path *tests-folder* "judges") :pattern "*.c")
            :jobs jobs))

(defun open-bench (folder &key compiler seed count jobs)
  "A bench in the folder with all judges built."
  (let ((bench (make-bench :folder folder
                           :compiler (copy-library compiler folder)
                           :seed seed
                           :count count)))
    (build-judges bench jobs)

    bench))

(defun print-build-file (target proof)
  (let ((settings (read-text (project-path "tests" "programs" "shared" "build.ves"))))
    (replace-once (replace-once settings *host* target)
                  "proof = Flow"
                  (format nil "proof = ~a" proof))))

(defun build-source (bench path target proof)
  "Builds a file of the tests, given from their folder on. Gives the path of the program, or NIL
without one, and what the compiler says."
  (let* ((name (base-name path ".ves"))
         (folder (join-path (bench-folder bench) "projects" (format nil "~a.~a" name target)))
         (program (join-path folder "build" "program")))
    (make-folder (join-path folder "src"))
    (copy-file (join-path *tests-folder* path) (join-path folder "src" "main.ves"))
    (copy-file (project-path "tests" "programs" "shared" "show.ves")
               (join-path folder "src" "show.ves"))
    (copy-file (join-path *tests-folder* "shared" "judge.ves")
               (join-path folder "src" "judge.ves"))
    (write-text (join-path folder "build.ves") (print-build-file target proof))

    (let ((outcome (run-program (list (bench-compiler bench) folder)
                                :join-errors t
                                :seconds *seconds-of-a-build*)))
      (values (when (is-file program) program)
              (outcome-output outcome)))))

(defun find-program (bench name target)
  "The words that start a program of the tests on its target."
  (multiple-value-bind (program messages)
      (build-source bench (format nil "programs/~a.ves" name) target "Contracts")
    (unless program
      (fail "does not build: ~a" (cut-text messages 300)))

    (append (rest (assoc target *runners* :test #'string=)) (list program))))
