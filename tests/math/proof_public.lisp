;;;; Builds a program that calls every public function of Math::Float32 and Math::Float64 with
;;;; inputs known only at run time: proof_public.lisp [--level NAME] [--target NAME].

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "library_copy" "public_functions")

(defpackage :public-proof
  (:use :cl :ves-base :library-copy :public-functions))

(in-package :public-proof)

(defparameter *settings* (project-path "tests" "programs" "shared" "build.ves"))

(defun describe-memory (board)
  "The start and size of the flash and the size of the memory from 0x2000_0000 on."
  (if (string= board "Pico2")
      '("0x1000_0000" "4MiB" "512KiB")
      '("0x0800_0000" "1MiB" "112KiB")))

(defun write-regions (board)
  (destructuring-bind (start flash-size memory-size) (describe-memory board)
    (format nil "~:{~A: Region = Region { start = ~A, size = ~A }~%~}~%"
            (list (list "flash" start flash-size)
                  (list "sram" "0x2000_0000" memory-size)))))

(defun fit-line (line board)
  "The line of the settings for a board, or NIL for one that only Linux has."
  (cond ((starts-with "    target = " line)
         (format nil "    board = ~A,~%    regions = [flash, sram]," board))
        ((starts-with "    image = " line) nil)
        (t (replace-text line "then = Exit" "then = ResetBoard"))))

(defun write-settings (level target board)
  (let ((settings (replace-text (read-text *settings*)
                                "proof = Flow"
                                (format nil "proof = ~A" level))))
    (if board
        (format nil "~A~{~A~%~}"
                (write-regions board)
                (loop for line in (split-lines settings)
                      for fitted = (fit-line line board)
                      when fitted
                        collect fitted))
        (replace-text settings "LinuxX86_64" target))))

(defun main (&key level target board library)
  (let ((calls (list-calls (join-path library "stdlib" "math"))))
    (with-work-folder (folder)
      (write-text (join-path folder "build.ves") (write-settings level target board))
      (write-text (join-path folder "src" "main.ves")
                  (write-calls calls (if board "Bare::exit(0)" "Linux::exit(0)")))
      (make-folder (join-path folder "build"))

      (multiple-value-bind (program messages) (build-project (find-compiler) folder)
        (print-line "~A" (or messages
                             (format nil "~D public functions build at the level ~A for ~A"
                                     (length calls)
                                     level
                                     (or board target))))

        (if (and program calls) 0 1)))))

(run-driver #'main
            :about "Builds every public function of the math library."
            :options `(("--level NAME" :text "Errors" "the proof level")
                       ("--target NAME" ,(list-targets) "LinuxX86_64" "a target of Linux")
                       ("--board NAME" :text nil "a board such as Pico2, in place of a target")
                       ("--library FOLDER" :text ,(project-path) "what holds stdlib")))
