;;;; Compares the instruction tables of asm blocks with GNU as, and reads what reserve keeps free.

;; VES=<compiler> run_assembly.lisp [thumb|thumb33|thumb0|riscv32|riscv64|arm64|x86 ...]. A Linux
;; process may not hold the instructions of the chip, so a second compiler without that check
;; compares them.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :run-assembly
  (:use :cl :ves-base))

(in-package :run-assembly)

(defparameter *kinds* '("thumb" "thumb33" "thumb0" "riscv32" "riscv64" "arm64" "x86"))

(defparameter *chip-check* "entry.takes_chip and work.settings.ground == LinuxGround")

(defun copy-compiler-sources (folder)
  (dolist (name '("ves" "tools" "core" "stdlib" "targets" "chips" "boards"))
    (copy-folder (project-path name) (join-path folder name)))

  (copy-file (project-path "build.ves") (join-path folder "build.ves")))

(defun build-free-compiler (folder)
  "Builds a compiler that lets a process hold the instructions of the chip. Returns its path, or
NIL after a line that says why there is none."
  (copy-compiler-sources folder)
  (make-folder (join-path folder "build"))

  (let* ((path (join-path folder "ves/assembly/reading/lines.ves"))
         (text (read-text path))
         (program (join-path folder "build/program")))
    (cond ((not (contains *chip-check* text))
           (print-line "FAIL the check on instructions of the chip has moved")

           nil)
          (t
           (write-text path (replace-text text
                                          *chip-check*
                                          (replace-text *chip-check* "==" "!=")))
           (run-program (list (find-compiler) folder) :stack :unlimited)

           (if (is-file program)
               program
               (print-line "FAIL the compiler without that check does not build"))))))

(defun run-part (name kind folder &key free (is-shown (constantly t)))
  "Runs one test of tests/assembly and prints the lines that are to be shown. Returns its outcome
and how many lines were shown."
  (let* ((shown 0)
         (script (project-path "tests/assembly" (format nil "~A.lisp" name)))
         (words (cond ((string= name "reserved") (list folder kind "one"))
                      (t (list kind folder))))
         (outcome (run-program (append (list "sbcl" "--script" script) words)
                               :environment (list (cons "VES_FREE" free)
                                                  (cons "COUNT" (environment-text "COUNT" "300")))
                               :take-line (lambda (line)
                                            (when (funcall is-shown line)
                                              (incf shown)
                                              (print-line line))))))
    (format *error-output* "~A" (outcome-errors outcome))

    (values outcome shown)))

(defun check-kind (kind work free)
  "Whether every test of the processor passes."
  (let ((folders (lambda (name) (join-path work name))))
    (flet ((passes (name folder)
             (has-succeeded (run-part name kind (funcall folders folder) :free free))))
      (let ((is-good (passes "instructions" kind)))
        (unless (string= kind "thumb33")
          (unless (passes "writes" "writes")
            (setf is-good nil))

          (multiple-value-bind (outcome shown)
              (run-part "blocks" kind (funcall folders "blocks")
                        :free free
                        :is-shown (lambda (line) (not (ends-with "are right" line))))
            (unless (and (has-succeeded outcome) (zerop shown))
              (setf is-good nil)))

          (unless (passes "places" "places")
            (setf is-good nil))

          (unless (has-succeeded
                   (run-part "reserved" kind (funcall folders "reserved")
                             :free free
                             :is-shown (lambda (line) (not (starts-with "ok" line)))))
            (setf is-good nil)))

        is-good))))

(defun main (&key words)
  (with-work-folder (work)
    (let ((free (build-free-compiler (join-path work "free"))))
      (if (null free)
          1
          (let ((results (loop for kind in (or words *kinds*)
                               collect (check-kind kind work free))))
            (if (and results (every #'identity results)) 0 1))))))

(run-driver #'main
            :about "Compares the instruction tables of asm blocks with GNU as."
            :words "[thumb|thumb33|thumb0|riscv32|riscv64|arm64|x86 ...], else all")
