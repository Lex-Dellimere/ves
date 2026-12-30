;;;; Moves the programs of tests/programs to a board without a system, for TARGET=QemuVirt64,
;;;; QemuVirt and QemuPC.

(defpackage :bare-programs
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:is-bare #:runs-bare #:move-program #:find-bare-runner #:correct-code))

(in-package :bare-programs)

(defparameter *machines*
  '(("QemuVirt" "qemu-system-riscv32" "-M" "virt" "-bios" "none")
    ("QemuVirt64" "qemu-system-riscv64" "-M" "virt" "-bios" "none")
    ("QemuPC" "qemu-system-x86_64" "-M" "q35" "-cpu" "max" "-net" "none"
     "-device" "isa-debug-exit,iobase=0xf4,iosize=4")))

(defparameter *needs-a-system*
  "Log::|Linux::[A-Z]|Linux::(argument|read_|write_file|time_now|wait_until)|Files|Stdin|stderr"
  "The log shares the serial port with what a program prints, so programs with a log stay out.")

(defun is-bare (target)
  (and (assoc target *machines* :test #'string=) t))

(defun find-bare-runner (target)
  (append (rest (assoc target *machines* :test #'string=))
          (list "-display" "none" "-monitor" "none" "-serial" "stdio" "-kernel")))

(defun correct-code (code target)
  "A PC in QEMU ends with 0, or with 2 * code + 1."
  (if (and (string= target "QemuPC") (oddp code) (> code 1))
      (floor code 2)
      code))

(defun list-sources (folder)
  (mapcar (lambda (path) (join-path folder path))
          (list-files folder :pattern "*.ves" :is-deep t)))

(defparameter *left-out* '("large_zeroed_memory" "reactor_priority")
  "One needs more memory than a board has, and one a level above that of a board.")

(defun runs-bare (source)
  "Whether the program in this folder needs nothing but a place to print to."
  (and (not (member (base-name source) *left-out* :test #'string=))
       (not (is-file (join-path source "build.ves")))
       (not (is-file (join-path source "errors.txt")))
       (not (is-file (join-path source "only.txt")))
       (notany (lambda (path) (find-match *needs-a-system* (read-text path)))
               (list-sources (join-path source "src")))))

(defun name-module (text)
  "The text with a line that names the module Linux, inside of its module if it has one."
  (let ((head (find-match "^module [A-Za-z0-9_:]+ \\{" text)))
    (if head
        (concatenate 'string (first head) (format nil "~%    use Linux~%")
                     (subseq text (length (first head))))
        (format nil "use Linux~%~A" text))))

(defparameter *new-names*
  '(("= stdout\\b" "= serial0")
    ("\\bStdout\\b" "SerialPort")
    ("= arguments\\b" "= Linux::arguments")
    ("\\bArguments\\b" "Linux::Arguments")))

(defun rename-all (text)
  (reduce (lambda (so-far pair)
            (replace-matches (first pair) so-far (second pair)))
          *new-names*
          :initial-value text))

(defun move-text (text)
  (let ((moved (rename-all text)))
    (if (contains "Linux::" moved)
        (name-module moved)
        moved)))

(defparameter *own-argument*
  "    argument(given: Arguments, index: usize) = u64 -> Linux::number(given, index) $ {
        public
    }
}
")

(defun change-show (path)
  "Show takes the arguments from the module Linux of the board."
  (let* ((text (read-text path))
         (start (search (format nil "    @function \"\"\"~%    Reads one argument") text)))
    (when start
      (write-text path (concatenate 'string (subseq text 0 start) *own-argument*)))))

(defun read-number (word)
  "The low 64 bits of a word as Show::argument reads it."
  (let ((size (parse-integer (concatenate 'string "0" (remove-if-not #'digit-char-p word)))))
    (ldb (byte 64 0) (if (starts-with "-" word) (- size) size))))

(defun fill-numbers (text words)
  "The module Linux with the arguments of the program."
  (let ((numbers (loop for index below 32
                       collect (read-number (or (nth index words) "0")))))
    (replace-text text "map(0..31, (_) -> 0 as u64)" (format nil "[~{~D~^, ~}]" numbers))))

(defun read-arguments (folder)
  (let ((path (join-path folder "arguments.txt")))
    (when (is-file path)
      (split-words (read-text path)))))

(defun make-build (shared target)
  "The memory of a PC begins at 0, and that of the RISC-V boards at 0x8000_0000."
  (let ((text (replace-text (read-text (join-path shared "bare/build.ves")) "QemuVirt64" target)))
    (if (string= target "QemuPC")
        (replace-text text "start = 0x80" "start = 0x02")
        text)))

(defun move-program (folder shared target)
  "Changes the copy of a program, so that it prints through the serial port of the board."
  (change-show (join-path folder "src/show.ves"))

  (dolist (path (list-sources (join-path folder "src")))
    (write-text path (move-text (read-text path))))

  (write-text (join-path folder "src/linux.ves")
              (fill-numbers (read-text (join-path shared "bare/linux.ves"))
                            (read-arguments folder)))
  (write-text (join-path folder "build.ves") (make-build shared target)))
