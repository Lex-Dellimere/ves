;;;; Boards of QEMU on which an urgent timer interrupts slower reactions, and their clocks.

(defpackage :interrupts-boards
  (:use :cl :ves-base/seeded-random)
  (:export #:board #:board-name #:board-timer-levels #:board-changes-parts #:board-before
           #:board-owned #:board-line #:board-raising #:board-regions #:board-runner #:board-stack
           #:stack-facts-machine #:stack-facts-flash-place #:stack-facts-sram-place
           #:stack-facts-sram-size #:stack-facts-lines #:stack-facts-levels
           #:*boards* #:find-board
           #:clock #:clock-board #:clock-period #:clock-speed #:draw-clock #:describe-clock
           #:count-instructions))

(in-package :interrupts-boards)

(defparameter *speeds* '(3 4 5)
  "An instruction takes 2^n nanoseconds in QEMU.")

(defstruct board
  "How its slow reaction is triggered: what stands before the reactor, what the reactor owns, the
name of the interrupt line, and the statement that raises it. Between two interruptions lie so many
instructions, those of the urgent reaction among them. The clock of a board in QEMU may run faster
than the program believes, by a factor."
  name
  instructions-between
  (clock-factor 1)
  ;; Whether its processor changes a half word or a byte in one step.
  changes-parts
  ;; So many levels of timers and inputs fit beside the interrupt of the program.
  (timer-levels 4)
  regions
  before
  owned
  line
  raising
  runner
  ;; NIL for a board whose stack no test measures.
  stack)

(defstruct stack-facts
  "What a run under gdb needs to know of a board whose stack grows down through RAM, from the
address in the first word of its flash. The lines have no device in QEMU, each with its number."
  machine
  flash-place
  sram-place
  sram-size
  lines
  levels)

(defparameter *pending-register* "type LineWord: layout {
    value: u32 at byte 0
} states {
    Any ? true
} $ {
    public
}

line_word: LineWord at 0xE000_E204

")

(defun print-regions (flash-place sram-place sram-size &optional (flash-size "1MiB"))
  (format nil "flash: Region = Region { start = ~d, size = ~a }
sram: Region = Region { start = ~d, size = ~a }
"
          flash-place flash-size sram-place sram-size))

(defun make-feather-stack ()
  (make-stack-facts :machine "netduinoplus2"
                    :flash-place #x08000000
                    :sram-place #x20000000
                    :sram-size (* 112 1024)
                    :lines '(("timer3" . 29) ("timer4" . 30) ("spi1" . 35) ("spi2" . 36)
                             ("usart1" . 37) ("usart2" . 38) ("usart3" . 39) ("timer5" . 50))
                    :levels 5))

(defun make-microbit-stack ()
  (make-stack-facts :machine "microbit"
                    :flash-place 0
                    :sram-place #x20000000
                    :sram-size (* 16 1024)
                    :lines '(("swi_0" . 20) ("swi_1" . 21) ("swi_2" . 22) ("swi_3" . 23)
                             ("swi_4" . 24) ("swi_5" . 25))
                    :levels 3))

(defun make-feather-board ()
  (make-board :name "FeatherF405"
              :stack (make-feather-stack)
              :instructions-between '(700 900 1300 2100 5300)
              :clock-factor 10.5
              :changes-parts t
              :regions (print-regions #x08000000 #x20000000 "112KiB")
              :before *pending-register*
              :owned (format nil "    owns raised: LineWord = line_word~%")
              :line "usart1"
              :raising "raised.value = 0x20"
              :runner (list "qemu-system-arm" "-M" "netduinoplus2" "-display" "none" "-monitor"
                            "none" "-serial" "null" "-semihosting-config"
                            "enable=on,target=native")))

(defun make-virt-board (bits)
  (make-board :name (if (= bits 32) "QemuVirt" "QemuVirt64")
              :instructions-between '(2500 3100 4700 7300 12000)
              :regions (print-regions #x80000000 #x80100000 "8MiB")
              :before ""
              :owned ""
              :line "virtio_4"
              :raising "Pending::set(5)"
              :runner (list (format nil "qemu-system-riscv~d" bits)
                            "-M" "virt" "-m" "128" "-bios" "none" "-display" "none"
                            "-monitor" "none" "-serial" "stdio")))

(defun make-microbit-board ()
  "The board with the Cortex-M0."
  (make-board :name "QemuMicrobit"
              :stack (make-microbit-stack)
              :instructions-between '(2100 2900 4700 7300)
              :changes-parts t
              :timer-levels 3
              :regions (print-regions 0 #x20000000 "16KiB" "256KiB")
              :before ""
              :owned ""
              :line "swi_0"
              :raising "Pending::set(20)"
              :runner (list "qemu-system-arm" "-M" "microbit" "-display" "none" "-monitor" "none"
                            "-serial" "null" "-semihosting-config" "enable=on,target=native")))

(defparameter *boards*
  (list (make-feather-board) (make-virt-board 32) (make-virt-board 64) (make-microbit-board))
  "The boards that a clock is drawn from.")

(defun find-board (name)
  (or (find name *boards* :key #'board-name :test #'string=)
      (error "there is no board ~a" name)))

(defstruct clock
  "A board, the microseconds from one interruption to the next, and the speed of its core."
  board
  period
  speed)

(defun draw-clock (source boards)
  (let* ((board (choose source boards))
         (speed (choose source *speeds*))
         (instructions (choose source (board-instructions-between board)))
         (nanoseconds (* instructions (ash 1 speed) (board-clock-factor board))))
    (make-clock :board board :period (ceiling nanoseconds 1000) :speed speed)))

(defun count-instructions (clock microseconds)
  "So many instructions run while the program counts that many microseconds."
  (floor (* microseconds 1000)
         (* (ash 1 (clock-speed clock)) (board-clock-factor (clock-board clock)))))

(defun describe-clock (clock)
  (format nil "~a, every ~dus at shift ~d"
          (board-name (clock-board clock)) (clock-period clock) (clock-speed clock)))
