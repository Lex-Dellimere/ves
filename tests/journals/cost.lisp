;;;; Counts the instructions of recover and commit on the STM32F405 in QEMU, without flash time.

;; VES=<compiler> cost.lisp

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(defpackage :journal-cost
  (:use :cl :ves-base))

(in-package :journal-cost)

(defparameter *most-seconds* 20)

(defun copy-tree-of-compiler (work)
  "A compiler of its own, whose chip can take another flash driver."
  (let ((folder (folder-of (folder-of (find-compiler)))))
    (copy-file (find-compiler) (join-path work "build/ves"))

    (dolist (part '("core" "stdlib" "boards" "targets" "chips"))
      (copy-folder (join-path folder part) (join-path work part)))))

(defun build-project (work)
  "The path of the program that counts, or NIL after the compiler has said why."
  (let ((project (join-path work "project")))
    (copy-tree-of-compiler work)
    (copy-file (project-path "tests/journals/cost/flash_in_ram.ves")
               (join-path work "chips/STM32F405/flash.ves"))
    (copy-folder (project-path "tests/journals/cost") project)

    (let ((made (run-program (list (join-path work "build/ves") project))))
      (if (has-succeeded made)
          (join-path project "build/program")
          (progn (write-string (outcome-errors made) *error-output*)
                 nil)))))

(defun list-qemu-words (program)
  ;; One instruction takes 8 ns here, and the counter runs at 168 MHz, so 1.344 ticks are one.
  (list "qemu-system-arm" "-M" "netduinoplus2" "-display" "none" "-monitor" "none"
        "-serial" "null" "-icount" "shift=3" "-semihosting-config" "enable=on,target=native"
        "-kernel" program))

(defun read-until-end (running)
  "The lines up to the one that ends the program, or those that came in time."
  (let ((deadline (+ (get-universal-time) *most-seconds*))
        (lines '()))
    (handler-case
        (loop for line = (read-output-line running
                                           :seconds (max 1 (- deadline (get-universal-time))))
              while line
              do (push line lines)

              until (starts-with "end" line))
      (error (fault)
        (format *error-output* "~A~%" fault)))

    (reverse lines)))

(defun run-counting (program)
  (with-program (running (list-qemu-words program) :join-errors t)
    (read-until-end running)))

(defun is-count-line (line)
  (or (starts-with "a " line)
      (starts-with "the first" line)))

(defun state-instructions (line)
  "The line with its last word, a count of ticks, turned into instructions."
  (let* ((words (split-words line))
         (ticks (parse-integer (first (last words)))))
    (format nil "~{~A ~}~D instructions"
            (butlast words)
            (truncate (/ (coerce ticks 'double-float) 1.344d0)))))

(defun main ()
  (with-work-folder (work)
    (let* ((program (build-project work))
           (lines (when program
                    (run-counting program)))
           (counts (remove-if-not #'is-count-line lines)))
      (dolist (line counts)
        (print-line (state-instructions line)))

      (if (and counts (some (lambda (line) (starts-with "end" line)) lines)) 0 1))))

(run-driver #'main :about "Counts the instructions of the journal on an STM32F405 in QEMU.")
