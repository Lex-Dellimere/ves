;;;; The command that runs the program of a board project, in QEMU or the simulator.

(in-package :run-boards)

(defun list-counted-words (more)
  "The first word free lets the core run beside the clock of the host, without a counted clock."
  (if (equal (first more) "free")
      (values nil (rest more))
      (values (list "-icount" "shift=3,sleep=off") more)))

(defun list-arm-words (counted more)
  (append (list "qemu-system-arm")
          counted
          (list "-M" "netduinoplus2" "-display" "none" "-monitor" "none" "-serial" "stdio"
                "-semihosting-config" "enable=on,target=native")
          more
          (list "-kernel")))

(defun list-virt-words (counted more)
  (append (list (format nil "qemu-system-riscv~A" (environment-text "VIRT" "32")))
          counted
          (list "-M" "virt" "-bios" "none" "-display" "none" "-monitor" "none" "-serial" "stdio")
          more
          (list "-kernel")))

(defun list-simulator-words (source more)
  (append (call-simulator "run_pico2.lisp")
          more
          (let ((steps (join-path source "steps.txt")))
            (when (is-file steps)
              (list "--writes" steps)))))

(defun list-feather-words (more)
  (append (call-simulator "run_feather.lisp") more))

(defun list-logging-words (folder)
  "QEMU writes every register write of the program into log.txt."
  (list "qemu-system-arm" "-icount" "shift=3,sleep=off" "-M" "netduinoplus2" "-display" "none"
        "-monitor" "none" "-serial" "null" "-semihosting-config" "enable=on,target=native"
        "-D" (join-path folder "log.txt")
        "-d" (format nil "~{~A~^,~}" '("unimp" "guest_errors" "trace:stm32_rcc_write"
                                       "trace:stm32f4xx_exti_write"
                                       "trace:stm32f4xx_syscfg_write"
                                       "trace:stm32f2xx_usart_write"))
        "-kernel"))

(defun list-target-words (target counted more)
  (cond ((equal target "LinuxX86_64") nil)
        ((find-emulator target))
        (t (list-arm-words counted more))))

(defun needs-simulator (build)
  "Rover is a board that a project makes of the chip of the Pico 2."
  (or (contains "board = Pico2" build)
      (contains "board = Rover" build)))

(defun find-machine (source folder build)
  "The words in front of the program, and the seconds that it may take."
  (multiple-value-bind (counted more)
      (list-counted-words (read-first-words (find-own-file source "arguments")))
    (let ((words (cond ((contains "board = QemuVirt" build) (list-virt-words counted more))
                       ((contains "board = QemuPC" build) (list-pc-words counted more))
                       ((contains "board = QemuMicrobit" build)
                        (list-microbit-words counted more))
                       (t (list-target-words (find-target build) counted more))))
          (seconds 20))
      (when (needs-simulator build)
        (setf words (list-simulator-words source more))
        (setf seconds 300))

      (when (contains "board = Pico," build)
        (setf words (list-pico-words more))
        (setf seconds 300))

      (when (equal (first more) "pins")
        (setf words (list-feather-words (rest more))))

      (when (is-file (join-path source "writes.txt"))
        (setf words (list-logging-words folder)))

      (values words seconds))))
