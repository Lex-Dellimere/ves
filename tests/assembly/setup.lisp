;;;; What each processor needs: its tables, its GNU tools and the words of a test program.

(in-package :ves-assembly)

(defstruct setup
  tables
  without
  tools
  options
  mark
  low-bit
  head
  process
  chip
  builds
  touches
  others
  call
  end
  end-size
  (most 40)
  (skip nil))

(defparameter *bare-regions* "
flash: Region = Region { start = 0x0800_0000, size = 1024KiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }
")

(defparameter *pico-regions* "
flash: Region = Region { start = 0x1000_0000, size = 4MiB }
sram: Region = Region { start = 0x2000_0000, size = 520KiB }
")

(defun write-project-text (target &optional (regions ""))
  (format nil "build: Project = Project {
    entry = \"src/main.ves\",
    target = ~A,
    proof = Flow,
}
~A"
          target regions))

(defun number-names (letters count &optional (ending ""))
  (loop for number below count
        collect (format nil "~A~D~A" letters number ending)))

(defun list-x86-registers (bits)
  (let ((small (split-words "ax cx dx bx sp bp si di"))
        (numbers (loop for number from 8 below 16 collect number)))
    (flet ((number-each (ending)
             (loop for number in numbers
                   collect (format nil "r~D~A" number ending))))
      (case bits
        (8 (append (split-words "al cl dl bl spl bpl sil dil") (number-each "b")))
        (128 (number-names "xmm" 16))
        (16 (append small (number-each "w")))
        (32 (append (loop for name in small collect (format nil "e~A" name)) (number-each "d")))
        (64 (append (loop for name in small collect (format nil "r~A" name)) (number-each "")))))))

(defun make-thumb-setup ()
  (make-setup
   :tables '("thumb_table.ves" "thumb_memory.ves")
   :without '("second_edition")
   :tools "arm-none-eabi-"
   :options nil
   :mark "#"
   :low-bit 1
   :head (format nil ".syntax unified~%.arch armv7e-m~%.fpu fpv4-sp-d16~%.thumb~%")
   :process "LinuxThumb"
   :chip "CortexM4"
   :builds (list (cons "LinuxThumb" (write-project-text "LinuxThumb"))
                 (cons "CortexM4" (write-project-text "CortexM4" *bare-regions*)))
   :touches (join-texts (append (number-names "r" 13) '("sp" "lr" "memory") (number-names "s" 32))
                        ", ")
   :others (append (number-names "r" 13) '("sp" "lr" "pc" "sl" "fp" "ip"))
   :call "bl"
   :end "bx lr"
   :end-size 2))

(defun make-thumb33-setup ()
  (let ((setup (make-thumb-setup)))
    (setf (setup-skip setup) "(add|sub)\\w* sp, ")
    (setf (setup-tables setup) (append (setup-tables setup) '("thumb_coprocessors.ves")))
    (setf (setup-without setup) nil)
    (setf (setup-options setup) '("-march=armv8-m.main+dsp+fp"))
    (setf (setup-head setup) (format nil ".syntax unified~%.thumb~%"))
    (setf (setup-process setup) "Pico2")
    (setf (setup-chip setup) "Pico2")
    (setf (setup-builds setup)
          (list (cons "Pico2" (replace-text (write-project-text "X" *pico-regions*)
                                            "target = X"
                                            "board = Pico2"))))

    setup))

(defun make-thumb0-setup ()
  "The Cortex-M0 has the same table, of which it takes the instructions of ARMv6-M alone."
  (let ((setup (make-thumb-setup)))
    (setf (setup-options setup) '("-mcpu=cortex-m0"))
    (setf (setup-skip setup) "^nop$|^stm(db|fd) sp!")
    (setf (setup-head setup) (format nil ".syntax unified~%.thumb~%"))
    (setf (setup-process setup) "LinuxCortexM0")
    (setf (setup-chip setup) "CortexM0")
    (setf (setup-builds setup)
          (list (cons "LinuxCortexM0" (write-project-text "LinuxCortexM0"))
                (cons "CortexM0" (write-project-text "CortexM0" *bare-regions*))))
    (setf (setup-touches setup)
          (join-texts (append (number-names "r" 13) '("sp" "lr" "memory")) ", "))

    setup))

(defun make-riscv-setup (bits)
  (let ((registers (number-names "x" 32))
        (more "_zicsr_zifencei_zihintpause_zicbom_zicboz_svinval")
        (target (format nil "LinuxRISCV~D" bits)))
    (make-setup
     :tables '("riscv_table.ves" "riscv_system.ves")
     :without (list (if (= bits 32) "wide" "narrow"))
     :tools "riscv64-unknown-elf-"
     :options (list (format nil "-march=rv~Dima~A" bits more)
                    (format nil "-mabi=~A" (if (= bits 32) "ilp32" "lp64"))
                    "-mpriv-spec=1.12")
     :head (format nil ".option norvc~%.option norelax~%")
     :mark ""
     :low-bit 0
     :process target
     :chip target
     :builds (list (cons target (write-project-text target)))
     :touches (join-texts (cons "memory" (rest registers)) ", ")
     :others registers
     :call "jal"
     :end "ret"
     :end-size 4)))

(defun make-arm64-setup ()
  (let ((registers (number-names "x" 31)))
    (make-setup
     :tables '("arm64_table.ves" "arm64_memory.ves" "arm64_words.ves" "arm64_shared.ves"
               "arm64_system.ves")
     :most 4
     :tools "aarch64-linux-gnu-"
     :options '("-march=armv8.5-a+rng+memtag+profile")
     :head ""
     :mark "#"
     :low-bit 0
     :process "LinuxArm64"
     :chip "LinuxArm64"
     :builds (list (cons "LinuxArm64" (write-project-text "LinuxArm64")))
     :touches (join-texts (append '("memory" "sp") registers (number-names "q" 32)) ", ")
     :others (append registers '("xzr" "sp") (number-names "w" 31) '("wzr" "wsp"))
     :call "bl"
     :end "ret"
     :end-size 4)))

(defun make-x86-setup ()
  (make-setup
   :tables '("x86_table.ves" "x86_system.ves")
   :most 6
   :skip "xchg (rax, rax|eax, eax|ax, ax)$"
   :tools "x86_64-linux-gnu-"
   :options nil
   :head (format nil ".intel_syntax noprefix~%")
   :mark ""
   :low-bit 0
   :process "LinuxX86_64"
   :chip "LinuxX86_64"
   :builds (list (cons "LinuxX86_64" (write-project-text "LinuxX86_64")))
   :touches (join-texts (append '("memory") (list-x86-registers 64) (list-x86-registers 128)) ", ")
   :others (loop for bits in '(8 16 32 64)
                 append (list-x86-registers bits))
   :call "call"
   :end "ret"
   :end-size 1))

(defun find-setup (kind)
  (cond ((string= kind "thumb") (make-thumb-setup))
        ((string= kind "thumb33") (make-thumb33-setup))
        ((string= kind "thumb0") (make-thumb0-setup))
        ((string= kind "riscv32") (make-riscv-setup 32))
        ((string= kind "riscv64") (make-riscv-setup 64))
        ((string= kind "arm64") (make-arm64-setup))
        ((string= kind "x86") (make-x86-setup))
        (t (error "there is no processor ~A" kind))))

(defun find-build-text (setup target)
  (cdr (assoc target (setup-builds setup) :test #'string=)))
