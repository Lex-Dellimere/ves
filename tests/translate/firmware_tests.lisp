;;;; Firmware in C becomes reactors and layouts, and runs on an emulated board.

(defpackage :firmware-tests
  (:use :cl :ves-base :checks :translations))

(in-package :firmware-tests)

(defparameter *emulator*
  '("qemu-system-arm" "-M" "netduinoplus2" "-nographic" "-monitor" "none" "-serial" "stdio"
    "-kernel"))

(defun read-letters (program text count)
  "The text with the next letters of the serial line behind it, until it has so many letters or
the emulator ends."
  (loop while (< (length text) count)
        do (let ((piece (read-output-piece program :seconds 20)))
             (if (and piece (plusp (length piece)))
                 (setf text (join-texts (list text (decode-text piece))))
                 (return text)))
        finally (return text)))

(defun check-serial-line (first given wanted)
  "Sends some letters over the serial line once the program has said the first."
  (with-program (program (append *emulator* (list (place-result "made/build/program")))
                         :seconds 40)
    (let ((said (read-letters program "" (length first)))
          (whole (join-texts (list first wanted))))
      (check-that (format nil "it starts with ~A" first) (starts-with first said))
      (send-input program given)
      (check-same "all letters" (read-letters program said (length whole)) whole))))

(defun test-main-loop-and-interrupt-run-on-a-board ()
  (translate-only "firmware/serial")
  (build-result)
  (check-parts (read-result "src/main.ves") "on interrupt usart1 {" "on every 1ms {")
  (check-serial-line ">" "hello" "hello"))

(defun test-a-variable-named-as-its-device-says-state ()
  (write-text (place-result "given/port.c")
              "#include <stdint.h>
typedef struct { volatile uint32_t data; } port_regs_t;
#define PORT1 ((port_regs_t *)0x40011000u)
typedef struct { uint32_t count; } port_t;
static port_t port1;
void port_put(uint8_t byte) { PORT1->data = byte; port1.count++; }
")
  (translate (list "--no-compare" (place-result "given") (place-result)))
  (check-parts (read-result "src/port.ves") "port1_state: Port" "state.port1_state.count"))

(defun test-pauses-become-reactions ()
  (translate-only "firmware/light")
  (build-result)
  (check-parts (read-result "src/main.ves") "on every 50ms {")
  (check-serial-line "a-b-" "" "c-d-"))

(defun list-left-out (report)
  "The lines on the work of the core that Ves does."
  (let ((rest (second (split-text report " left out, since Ves does their work:"))))
    (split-lines (string-trim '(#\Newline)
                              (first (split-text rest (format nil "~%~%")))))))

(defun test-work-of-the-core-is-left-out ()
  (let* ((report (translate-only "firmware/button"))
         (left-out (list-left-out report)))
    (build-result)
    (check-same "how many lines are left out" (length left-out) 9)
    (check-parts (join-texts left-out (string #\Newline))
                 "reactions of one reactor never interrupt each other")
    (check-parts report "SysTick_Handler runs every 1ms")
    (check-parts (read-result "src/lines.ves") "exti0: u32 = 6")
    (check-parts (read-result "src/main.ves") "on interrupt exti0 {")))

(defun test-registers-read-as-layouts ()
  (translate-only "firmware/lock" "lock")
  (translate-only "firmware/pins" "pins")
  (check-parts (read-result "src/lock.ves" "lock")
               "divider: u16 at bit 9 width 16 read write"
               "frame.retries = (frame.retries as u32 -% 1) & 0x0F")
  (check-parts (read-result "src/devices.ves" "pins")
               "func0_out_sel_cfg: [u32; 32] at byte 1364 read write"
               "gpio: GpioRegisters at 0x6009_1000 $ {"))
