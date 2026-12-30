;;;; The projects that ves new makes: their files, and what the commands that it prints do.

(defpackage :new-projects
  (:use :cl :ves-base :checks)
  (:export #:list-boards #:run-new #:run-in #:check-new-project #:check-light
           #:check-board-in-small-letters #:check-names-like-modules))

(in-package :new-projects)

(defconstant +arm+ 40)
(defconstant +riscv+ 243)
(defconstant +x86-64+ 62)

(defparameter *greeting* (format nil "Hello from Ves.~%"))

(defparameter *emulator-words*
  '("qemu-system-arm" "-M" "netduinoplus2" "-display" "none" "-monitor" "none" "-serial" "null"
    "-semihosting-config" "enable=on,target=native" "-d" "unimp"))

(defparameter *light-line*
  "GPIOC: unimplemented device write (size 4, offset 0x018, value 0x00000002)"
  "What the emulator writes when the program sets PC1, the pin of the red light.")

(defun list-boards ()
  (list-folders (project-path "boards")))

(defun run-in (folder &rest words)
  (run-program (cons (find-compiler) words) :folder folder :seconds 60))

(defun run-new (folder &rest words)
  (apply #'run-in folder "new" words))

(defun check-quiet (what outcome)
  (check-same (format nil "the errors of ~A" what) (outcome-errors outcome) "")
  (check-same (format nil "the exit code of ~A" what) (outcome-code outcome) 0))

(defun make-new-project (folder board)
  "Gives the folder of the project and what was printed."
  (let ((outcome (apply #'run-new folder "blinky" (and board (list board)))))
    (check-quiet "ves new" outcome)

    (values (join-path folder "blinky") (outcome-output outcome))))

(defun check-files (project board)
  (let ((templates (project-path "templates" (or board "Linux"))))
    (check-same "the files" (remove ".gitignore" (list-files project :is-deep t) :test #'string=)
                '("build.ves" "src/main.ves"))
    (check-same "what git leaves out" (read-text (join-path project ".gitignore"))
                (format nil "build/~%"))

    (loop for (name template) in '(("build.ves" "build.ves") ("src/main.ves" "main.ves"))
          do (check-that (format nil "~A is the template" name)
                         (has-same-bytes (join-path project name)
                                         (join-path templates template))))

    (when board
      (check-parts (read-text (join-path project "build.ves")) (format nil "board = ~A," board)))))

(defun find-wanted-machine (board)
  "The machine number of ELF, by the processor that the files of the board name."
  (flet ((has-processor (beginning)
           (loop for name in (list-files (project-path "boards" board) :pattern "*.ves")
                 thereis (contains (format nil "processor: text = \"~A" beginning)
                                   (read-text (project-path "boards" board name))))))
    (cond ((null board) +x86-64+)
          ((has-processor "X86") +x86-64+)
          ((has-processor "RV") +riscv+)
          (t +arm+))))

(defun read-machine (program)
  (let ((bytes (read-bytes program)))
    (+ (aref bytes 18) (* 256 (aref bytes 19)))))

(defun build-here (project)
  "Gives the path of the program."
  (check-quiet "ves build" (run-in project "build"))
  (join-path project "build/program"))

(defun check-greeting (project)
  (let ((outcome (run-in project "run")))
    (check-quiet "ves run" outcome)
    (check-same "what ves run prints" (outcome-output outcome) *greeting*)))

(defun check-new-project (folder board)
  "Without a board the project is for this computer."
  (multiple-value-bind (project printed) (make-new-project folder board)
    (check-files project board)
    (check-same "the last two lines" (last (split-lines printed) 2)
                (list "    cd blinky" "    ves run"))
    (check-same "the processor" (read-machine (build-here project)) (find-wanted-machine board))

    (unless board
      (check-greeting project))))

(defun check-board-in-small-letters (folder)
  "It is the same board, and build.ves has its name as it is written."
  (check-quiet "ves new" (run-new folder "blinky" "featherf405"))
  (check-files (join-path folder "blinky") "FeatherF405"))

(defun check-light (folder)
  "In the emulator the program for the Feather sets the pin of its light again and again."
  (let* ((project (make-new-project folder "FeatherF405"))
         (log (join-path folder "log.txt"))
         (words (append *emulator-words*
                        (list "-D" log "-kernel" (build-here project)))))
    (with-program (emulator words)
      (declare (ignorable emulator))

      (check-that "the light was set twice"
                  (await (lambda ()
                           (and (is-file log)
                                (>= (count-places *light-line* (read-text log)) 2)))
                         :seconds 30)))))

(defun check-names-like-modules (folder)
  "A project may have the name of a module, and it still uses that module."
  (check-each (lambda (name)
                (check-quiet "ves new" (run-new folder name))
                (check-quiet "ves build" (run-in folder "build" name)))
              '("clock" "math" "log")
              :name #'identity))
