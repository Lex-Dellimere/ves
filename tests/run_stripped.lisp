;;;; Tests that strip and objcopy keep all that a program needs, on each target.

;; The words are targets and boards. VES is the compiler. A program of Linux runs before and after
;; strip. For a board, objcopy has to give the bytes that the program headers name.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))
(load (merge-pathnames "boards/simulator/load_simulator.lisp" *load-truename*))

(defpackage :run-stripped
  (:use :cl :ves-base :ves-tests)
  (:import-from :octets #:read-octets)
  (:import-from :elf-image
                #:load-image #:image-segments #:segment-load #:segment-data))

(in-package :run-stripped)

(defparameter *targets*
  '(("LinuxX86_64" "")
    ("LinuxArm64" "aarch64-linux-gnu-")
    ("LinuxThumb" "arm-none-eabi-")
    ("LinuxRISCV32" "riscv64-unknown-elf-")
    ("LinuxRISCV64" "riscv64-unknown-elf-")))

(defparameter *boards*
  '(("Pico2" "arm-none-eabi-")
    ("FeatherF405" "arm-none-eabi-")
    ("QemuVirt" "riscv64-unknown-elf-")))

(defparameter *wanted* (format nil "33558528~%10~%9~%13~%11~%14~%22~%"))

(defconstant +most-bytes+ 16384
  "The empty table of the program takes 16 KiB in memory, and none of it belongs in the file.")

(defun find-tool (name tool)
  (concatenate 'string (second (assoc name (append *targets* *boards*) :test #'equal)) tool))

(defun is-board (name)
  (assoc name *boards* :test #'equal))

(defun prepare-folder (name folder)
  (copy-folder (project-path "tests/stripped") folder)

  (cond ((is-board name)
         (copy-file (project-path "tests/stripped/boards" (format nil "~A.ves" name))
                    (join-path folder "build.ves"))
         (replace-in-file (join-path folder "src/main.ves") "Linux::exit" "Bare::exit"))
        (t (replace-in-file (join-path folder "build.ves") "LinuxX86_64" name))))

(defun run-tool (words)
  (let ((outcome (run-program words :seconds 20)))
    (unless (has-succeeded outcome)
      (error "~{~A~^ ~} fails: ~A" words (join-first-lines (outcome-errors outcome) 3)))))

(defun strip-program (name program stripped)
  (run-tool (list (find-tool name "strip") "-o" stripped program)))

(defun judge-run (name program)
  "NIL, or what is wrong with the log of a program of Linux."
  (let ((outcome (run-program (append (find-emulator name) (list program)) :seconds 20)))
    (cond ((not (has-succeeded outcome))
           (format nil "ends with ~A" (find-shell-code outcome)))
          ((string/= (outcome-errors outcome) *wanted*)
           (format nil "prints ~A" (join-first-lines (outcome-errors outcome) 8))))))

(defun judge-size (program)
  (let ((size (sb-posix:stat-size (sb-posix:stat program))))
    (when (> size +most-bytes+)
      (format nil "takes ~D bytes" size))))

(defun find-loaded-bytes (program)
  "The bytes that the program headers put into flash, as one vector from the first address on."
  (let* ((segments (remove 0 (image-segments (load-image program))
                           :key (lambda (segment) (length (segment-data segment)))))
         (first-place (reduce #'min segments :key #'segment-load))
         (end (loop for segment in segments
                    maximize (+ (segment-load segment) (length (segment-data segment)))))
         (bytes (make-array (- end first-place)
                            :element-type '(unsigned-byte 8)
                            :initial-element 0)))
    (dolist (segment segments bytes)
      (replace bytes (segment-data segment) :start1 (- (segment-load segment) first-place)))))

(defun judge-copy (name program folder)
  "NIL, or how the bytes of objcopy differ from the bytes that the program headers name."
  (let ((copy (join-path folder "program.bin")))
    (run-tool (list (find-tool name "objcopy") "-O" "binary" program copy))

    (let ((place (mismatch (read-octets copy) (find-loaded-bytes program))))
      (when place
        (format nil "differs from its copy at byte ~D" place)))))

(defun judge-linux (name folder)
  (let ((program (join-path folder "build/program"))
        (stripped (join-path folder "stripped")))
    (strip-program name program stripped)

    (or (judge-run name program)
        (judge-size program)
        (let ((fault (judge-run name stripped)))
          (when fault
            (format nil "~A after strip" fault))))))

(defun judge-board (name folder)
  (let ((program (join-path folder "build/program"))
        (stripped (join-path folder "stripped")))
    (strip-program name program stripped)

    (or (judge-copy name program folder)
        (judge-copy name stripped folder)
        (when (mismatch (find-loaded-bytes program) (find-loaded-bytes stripped))
          "loads other bytes after strip"))))

(defun judge-name (compiler name work)
  "NIL, or what is wrong with the program for a target or a board."
  (let ((folder (join-path work name)))
    (prepare-folder name folder)

    (let ((built (build-project compiler folder)))
      (cond ((not (has-succeeded built))
             (format nil "does not build: ~A" (join-first-lines (outcome-errors built) 3)))
            ((is-board name) (judge-board name folder))
            (t (judge-linux name folder))))))

(defun main (&key words)
  (with-work-folder (work)
    (let ((compiler (find-compiler))
          (tally (make-tally)))
      (dolist (name (or words (mapcar #'first (append *targets* *boards*))))
        (let ((fault (judge-name compiler name work)))
          (if fault
              (count-bad tally (format nil "~A ~A" name fault))
              (count-good tally))))

      (report-tally tally "programs survive strip and objcopy"))))

(run-driver #'main :about "Tests stripped programs." :words "[target or board ...]")
