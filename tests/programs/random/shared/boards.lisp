;;;; The boards of QEMU for programs with interrupts and loops: their builds and their runs.

(defpackage :boards
  (:use :cl :ves-base)
  (:export #:board #:board-name #:board-lines #:board-most-levels #:board-bare-machine
           #:board-stack-start #:board-stack-size #:board-fault-room #:find-board #:*most-faults*
           #:program-path #:build-on-board #:find-error #:run-on-board))

(in-package :boards)

(defparameter *most-faults* 6
  "The restarts that a project allows.")

(defparameter *seconds-of-a-build* 60)

(defparameter *seconds-of-a-run* 30)

(defstruct board
  "The lines are the interrupts that programs take, each with its number. A debugger runs the bare
machine, which has no serial line, and reads the stack."
  name
  regions
  machine
  lines
  (most-levels 15)
  bare-machine
  ;; The start of the room of the stack, its bytes and those at its bottom that a fault keeps.
  stack-start
  stack-size
  fault-room)

(defparameter *feather-regions* "flash: Region = Region { start = 0x0800_0000, size = 1MiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }
")

(defparameter *virt-regions* "flash: Region = Region { start = 0x8000_0000, size = 1MiB }
sram: Region = Region { start = 0x8010_0000, size = 112KiB }
")

(defparameter *microbit-regions* "flash: Region = Region { start = 0, size = 256KiB }
sram: Region = Region { start = 0x2000_0000, size = 16KiB }
")

(defparameter *feather-lines*
  '(("timer3" . 29) ("timer4" . 30) ("spi1" . 35) ("spi2" . 36) ("usart1" . 37)
    ("usart2" . 38) ("usart3" . 39) ("timer5" . 50)))

(defparameter *virt-lines*
  '(("virtio_0" . 1) ("virtio_1" . 2) ("virtio_4" . 5) ("virtio_5" . 6) ("virtio_6" . 7)
    ("virtio_7" . 8) ("clock_calendar" . 11) ("pci_d" . 35)))

(defparameter *microbit-lines*
  '(("radio" . 1) ("uart_0" . 2) ("serial_bus_0" . 3) ("serial_bus_1" . 4) ("empty_5" . 5)
    ("pin_events" . 6) ("converter" . 7) ("timer_0" . 8)))

(defparameter *semihosting*
  (list "-serial" "null" "-semihosting-config" "enable=on,target=native")
  "The words for a board whose programs print and end by semihosting.")

(defun make-feather (name)
  (make-board :name name
              :regions *feather-regions*
              :machine (list* "qemu-system-arm" "-M" "netduinoplus2" *semihosting*)
              :lines *feather-lines*))

(defun make-virt (name)
  (let* ((is-wide (ends-with "64" name))
         (bare-machine (list (format nil "qemu-system-riscv~d" (if is-wide 64 32))
                             "-M" "virt" "-bios" "none")))
    (make-board :name name
                :regions *virt-regions*
                :machine (append bare-machine (list "-serial" "stdio"))
                :lines *virt-lines*
                :bare-machine bare-machine
                :stack-start #x80100000
                :stack-size (* 112 1024)
                :fault-room (if is-wide 1024 512))))

(defun make-microbit (name)
  "A Cortex-M0, which has four levels of interrupts."
  (let ((bare-machine (list "qemu-system-arm" "-M" "microbit")))
    (make-board :name name
                :regions *microbit-regions*
                :machine (append bare-machine *semihosting*)
                :lines *microbit-lines*
                :most-levels 4
                :bare-machine bare-machine
                :stack-start #x20000000
                :stack-size (* 16 1024)
                :fault-room 512)))

(defun find-board (default-name)
  "The board that BOARD names, or else the default one."
  (let* ((name (environment-text "BOARD" default-name))
         (family (cut-ending "64" name)))
    (cond ((string= family "FeatherF405") (make-feather name))
          ((string= family "QemuVirt") (make-virt name))
          ((string= name "QemuMicrobit") (make-microbit name))
          (t (error "there is no board ~a" name)))))

(defun print-build-file (board)
  (format nil "~a
build: Project = Project {
    entry = \"src/main.ves\",
    board = ~a,
    regions = [flash, sram],
    proof = Flow,
    faults = Restart { limit = ~d, within = 1000s, then = Exit },
}
"
          (board-regions board) (board-name board) *most-faults*))

(defun program-path (folder)
  (join-path folder "build" "program"))

(defun find-exit-code (outcome)
  "A signal counts below zero."
  (or (outcome-code outcome) (- (outcome-signal outcome))))

(defun describe-build (outcome)
  (cond ((outcome-timed-out outcome) "the compiler takes over 60 seconds")
        ((string/= (outcome-errors outcome) "") (outcome-errors outcome))
        (t (format nil "the compiler ends with ~d" (find-exit-code outcome)))))

(defun build-on-board (compiler folder board text)
  "NIL when the program is built, or else what stopped it."
  (let ((program (program-path folder)))
    (write-text (join-path folder "build.ves") (print-build-file board))
    (write-text (join-path folder "src" "main.ves") text)
    (make-folder (join-path folder "build"))
    (when (is-file program)
      (delete-path program))

    (let ((outcome (run-program (list compiler folder "all") :seconds *seconds-of-a-build*)))
      (unless (and (has-succeeded outcome) (is-file program))
        (describe-build outcome)))))

(defun find-error (printed)
  "The first error in what the compiler printed, or NIL."
  (find "error" (read-messages printed) :key #'message-kind :test #'string=))

(defun join-line-ends (text)
  (let ((newline (string #\Newline)))
    (replace-text (replace-text text (coerce (list #\Return #\Newline) 'string) newline)
                  (string #\Return)
                  newline)))

(defun drop-clock-lines (text)
  "Without the lines in which QEMU warns about its instruction count."
  (let ((newline (string #\Newline)))
    (join-texts (remove-if (lambda (line) (contains "icount" line))
                           (split-text text newline))
                newline)))

(defun cut-fault-places (text)
  "Without the address behind the words of a failed check."
  (destructuring-bind (start &rest pieces) (split-text text "a check failed at 0x")
    (format nil "~a~{a check failed~a~}"
            start
            (mapcar (lambda (piece) (string-left-trim "0123456789abcdef" piece)) pieces))))

(defun read-printed (outcome)
  (split-lines (cut-fault-places
                (concatenate 'string
                             (join-line-ends (outcome-output outcome))
                             (drop-clock-lines (join-line-ends (outcome-errors outcome)))))))

(defun run-on-board (board folder)
  "The lines that the program prints, and its exit code or the words too long."
  (let* ((words (append (board-machine board)
                        (list "-icount" "shift=3,sleep=off" "-display" "none" "-monitor" "none"
                              "-kernel" (program-path folder))))
         (outcome (run-program words :seconds *seconds-of-a-run*)))
    (if (outcome-timed-out outcome)
        (values (split-lines (join-line-ends (outcome-output outcome))) "too long")
        (values (read-printed outcome) (find-exit-code outcome)))))
