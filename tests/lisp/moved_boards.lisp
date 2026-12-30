;;;; Moves the projects of a board to another one, for VIRT=pc, VIRT=microbit and VIRT=pico.

(in-package :run-boards)

(defstruct move
  "Prefix begins the names of the projects that move, but for those left out. Changes are texts of
build.ves and of the sources, each with the one that takes its place."
  name
  prefix
  changes
  left-out)

(defparameter *moves*
  (list
   (make-move
    :name "pc"
    :prefix "virt_"
    :changes '(("board = QemuVirt," "board = QemuPC,")
               ("start = 0x8000_0000, size = 1MiB" "start = 0x0200_0000, size = 2MiB")
               ("start = 0x8010_0000, size = 112KiB" "start = 0x0240_0000, size = 1MiB")
               ("start = 0x8010_0000, size = 128KiB" "start = 0x0240_0000, size = 1MiB")
               ("0x8011_0000" "0x0248_0000")
               ("0x8010_8000" "0x0247_8000")
               ("0x8010_" "0x0240_")
               ("0x8011_" "0x0251_")
               ("0x8020_" "0x0260_")
               ("0x8021_" "0x0261_")
               ("0x8040_" "0x0280_")
               ("0x8000_" "0x0200_")
               ("0x1000_F000" "0x000A_F000")
               ("0x9000_00" "0x0000_00")
               ("0x0040_0000" "0x0000_0000")
               ("Stack::carve(memory, 1536)" "Stack::carve(memory, 3072)")
               ("Stack::carve(sram, 2KiB)" "Stack::carve(sram, 4KiB)")
               ("virtio_0" "keyboard")
               ("virtio_1" "old_controller")
               ("virtio_2" "serial1")
               ("virtio_3" "serial0")
               ("virtio_4" "sound")
               ("virtio_5" "floppy")
               ("virtio_6" "printer")
               ("virtio_7" "clock_calendar"))
    :left-out '("virt_device_line" "virt_forty_lines" "virt_instructions"
                "virt_interrupts_come_back"
                "virt_jump_from_a_device_line" "virt_lists_of_registers" "virt_many_cores"
                "virt_registers_in_functions" "virt_stack_guard"))
   (make-move
    :name "microbit"
    :prefix "virt_"
    :changes '(("board = QemuVirt," "board = QemuMicrobit,")
               ("start = 0x8000_0000, size = 1MiB" "start = 0x0000_0000, size = 256KiB")
               ("start = 0x8010_0000, size = 112KiB" "start = 0x2000_0000, size = 10KiB")
               ("start = 0x8010_0000, size = 128KiB" "start = 0x2000_0000, size = 10KiB")
               ("start = 0x8020_0000, size = 64KiB" "start = 0x2000_2800, size = 2KiB")
               ("start = 0x8011_C000, size = 16KiB" "start = 0x2000_3000, size = 2KiB")
               ("start = 0x8011_F000, size = 4KiB" "start = 0x2000_3800, size = 2KiB")
               ("0x8040_0" "0x2000_3")
               ("0x8010_8000" "0x2000_1000")
               ("0x8011_0000" "0x2000_2000")
               ("0x8010_" "0x2000_")
               ("0x8000_" "0x0000_")
               ("virtio_0" "radio")
               ("virtio_1" "uart_0")
               ("virtio_2" "serial_bus_0")
               ("virtio_3" "serial_bus_1")
               ("virtio_4" "empty_5")
               ("virtio_5" "pin_events")
               ("virtio_6" "converter")
               ("virtio_7" "timer_0"))
    :left-out '("virt_crash_of_the_core" "virt_device_line" "virt_elf_copy"
                "virt_fault_in_a_fault" "virt_firmware_after_a_jump"
                "virt_forty_lines" "virt_instructions" "virt_interrupts_come_back"
                "virt_jump_from_a_device_line" "virt_lists_of_registers" "virt_many_cores"
                "virt_regions" "virt_regions_of_constants" "virt_registers_in_functions"
                "virt_restarts" "virt_serial_interrupt" "virt_stack_guard" "virt_wait"))
   (make-move
    :name "pico"
    :prefix "pico2_"
    :changes '(("board = Pico2," "board = Pico,")
               ("size = 4MiB" "size = 2MiB")
               ("size = 520KiB" "size = 256KiB")
               ("size = 500KiB" "size = 240KiB")
               ("0x2004_0000" "0x2003_0000")
               ("0x2007_D000" "0x2004_0000")
               ("image: addr = 0x1000_0000" "image: addr = 0x1000_0100")
               ("0xE000_E40C" "0xE000_E404")
               ("0xE000_E420" "0xE000_E414")
               ("Pending::set(33)" "Pending::set(20)")
               ("Pending::set(34)" "Pending::set(21)"))
    :left-out '("pico2_floats_below_an_interrupt" "pico2_jump_from_nested_interrupts"
                "pico2_pulse_times" "pico2_roots_below_an_interrupt" "pico2_spi_speed")))
  "The projects left out of the first are about RISC-V, the devices of the machine virt, its places
of memory or its counter, and so are those of the second. Those left out of the third hold numbers
for a core of 150 MHz, name two words of interrupt lines, or calculate more floats than a core
without a float unit can in their time.")

(defun find-move ()
  "The move that VIRT names, or NIL."
  (find (environment-text "VIRT") *moves* :key #'move-name :test #'equal))

(defun find-own-file (source name)
  "The file of a project for the board it moves to, or the usual one when there is none."
  (let ((own (and (find-move)
                  (join-path source (format nil "~A_~A.txt" name (move-name (find-move)))))))
    (if (and own (is-file own))
        own
        (join-path source (format nil "~A.txt" name)))))

(defun fits-move (move name)
  (and (starts-with (move-prefix move) name)
       (not (member name (move-left-out move) :test #'string=))))

(defun change-file (move path)
  (loop for (old new) in (move-changes move)
        do (when (contains old (read-text path))
             (replace-in-file path old new))))

(defun move-project (move folder)
  (change-file move (join-path folder "build.ves"))

  (dolist (name (list-files (join-path folder "src")))
    (when (find-match "\\.ves$" name)
      (change-file move (join-path folder "src" name)))))

(defun list-pc-words (counted more)
  (append (list "qemu-system-x86_64")
          counted
          (list "-M" "q35" "-cpu" "max" "-net" "none" "-display" "none" "-monitor" "none"
                "-serial" "stdio" "-device" "isa-debug-exit,iobase=0xf4,iosize=4")
          more
          (list "-kernel")))

(defun list-microbit-words (counted more)
  (append (list "qemu-system-arm")
          counted
          (list "-M" "microbit" "-display" "none" "-monitor" "none" "-serial" "null"
                "-semihosting-config" "enable=on,target=native")
          more
          (list "-kernel")))

(defun list-pico-words (more)
  (append (list "sbcl" "--script" (join-path *sources* "simulator/run_pico.lisp"))
          more))
