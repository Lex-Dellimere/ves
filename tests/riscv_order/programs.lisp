;;;; The programs that are read: one on each RISC-V board and one on each Linux of RISC-V.

(in-package :riscv-order)

(defparameter *source* "type Device: layout {
    start: u32 at byte 0
    answer: untrusted u32 at byte 4 read
}

device: Device at 0x1000_1000

shared: atomic u32 = 0

reactor Main {
    owns port: Device = device
    var buffer: [u32; 4] = [0, 0, 0, 0]

    on every 1ms {
        buffer[1] = buffer[1] +% 7
        port.start = 1
        found = validate(port.answer)
        _ = Atomic::read_and_add(shared, found)
        _ = Atomic::swap(shared, buffer[2])
        buffer[3] = Atomic::read(shared)
    }
}
")

(defparameter *chip-settings* "flash: Region = Region { start = 0x8000_0000, size = 1MiB }
sram: Region = Region { start = 0x8010_0000, size = 112KiB }

build: Project = Project {
    entry = \"src/main.ves\",
    board = ~A,
    regions = [flash, sram],
    proof = Errors,
    faults = Restart { limit = 0, within = 1s, then = Exit },
}
")

(defparameter *linux-settings* "build: Project = Project {
    entry = \"src/main.ves\",
    target = ~A,
    proof = Errors,
    faults = Restart { limit = 0, within = 1s, then = Exit },
}
")

(defstruct task
  name
  settings
  source
  (is-on-chip nil))

(defun write-linux-source ()
  "The program without the device, which Linux has none of."
  (let* ((accesses "        port.start = 1
        found = validate(port.answer)
")
         (text (replace-once *source* accesses ""))
         (summed (replace-once text "shared, found" "shared, buffer[0]"))
         (printing (replace-once summed "port: Device = device" "out: Stdout = stdout")))
    (subseq printing (search "shared: atomic" printing))))

(defun list-boards (tree)
  (remove-if-not (lambda (name) (is-folder (join-path tree "boards" name)))
                 '("QemuVirt" "QemuVirt64")))

(defun list-tasks (tree)
  "tree: the folder of the compiler's project, which says what boards there are."
  (append (loop for name in (list-boards tree)
                collect (make-task :name name
                                   :settings (format nil *chip-settings* name)
                                   :source *source*
                                   :is-on-chip t))
          (loop for name in '("LinuxRISCV32" "LinuxRISCV64")
                collect (make-task :name name
                                   :settings (format nil *linux-settings* name)
                                   :source (write-linux-source)))))
