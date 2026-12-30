;;;; Builds single programs with secrets for the Linux targets and runs them.

(defpackage :secret-linux
  (:use :cl :ves-base :secret-projects)
  (:export #:*target-names* #:build-source #:build-source-file #:run-on-target
           #:built #:built-program #:built-messages #:keep-projects #:collect-complaints))

(in-package :secret-linux)

(defparameter *runners*
  '(("LinuxX86_64")
    ("LinuxThumb" "qemu-arm")
    ("LinuxCortexM0" "qemu-arm" "-cpu" "cortex-m0")
    ("LinuxRISCV32" "qemu-riscv32")
    ("LinuxRISCV64" "qemu-riscv64")
    ("LinuxArm64" "qemu-aarch64")))

(defparameter *target-names* (mapcar #'first *runners*))

(defparameter *shared-folder* (project-path "tests" "programs" "shared"))

(defparameter *seconds-of-a-build* 60)

(defparameter *seconds-of-a-run* 60)

(defstruct built
  "The path of the program, or NIL without one, and what the compiler says."
  program
  messages)

(defun print-settings (target restarts)
  "The settings that all test programs share, with a target and how often a reactor may restart."
  (replace-once (replace-once (read-text (join-path *shared-folder* "build.ves"))
                              "LinuxX86_64"
                              target)
                "limit = 0, within = 1s"
                (format nil "limit = ~d, within = ~:[1s~;1000s~]" restarts (plusp restarts))))

(defun build-source (compiler folder target source &key (restarts 0))
  "Builds the text of a main file in the folder."
  (write-text (join-path folder "build.ves") (print-settings target restarts))
  (write-text (join-path folder "src" "main.ves") source)
  (copy-file (join-path *shared-folder* "show.ves") (join-path folder "src" "show.ves"))

  (let ((outcome (run-program (list compiler folder)
                              :seconds *seconds-of-a-build*
                              :stack :unlimited
                              :join-errors t))
        (program (join-path folder "build" "program")))
    (make-built :program (when (is-file program) program)
                :messages (outcome-output outcome))))

(defun build-source-file (compiler folder target path &key (restarts 0))
  "Builds a main file of these tests, given by its path from their folder on."
  (build-source compiler
                folder
                target
                (read-text (join-path *secrets-folder* path))
                :restarts restarts))

(defun run-on-target (program target &optional words)
  "The outcome of the program, with the errors in its output."
  (run-program (append (rest (assoc target *runners* :test #'string=)) (list program) words)
               :seconds *seconds-of-a-run*
               :join-errors t))

(defvar *kept-folder* nil
  "Where the projects go that earn a complaint, or NIL.")

(defun keep-projects (folder)
  (setf *kept-folder* folder))

(defun name-item (item)
  "A name for a folder, made of the letters and digits of the item."
  (cut-text (substitute-if #\_
                           (lambda (letter)
                             (not (or (alphanumericp letter) (find letter "_.-"))))
                           (string-trim "()" (format nil "~a" item)))
            80))

(defun judge-item (judge item)
  (with-work-folder (folder)
    (let ((complaint (funcall judge folder item)))
      (when (and complaint *kept-folder*)
        (copy-folder folder (join-path *kept-folder* (name-item item))))

      complaint)))

(defun collect-complaints (judge items)
  "How many items there are, and what the judge says of them. It gets a folder and an item."
  (let ((complaints (run-jobs (lambda (item) (judge-item judge item)) items)))
    (values (length complaints) (remove nil complaints))))
