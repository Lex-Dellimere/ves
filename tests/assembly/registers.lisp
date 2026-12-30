;;;; The registers of each processor and the names the disassembler gives them.

(in-package :assembly-reserved)

(defstruct processor
  kind
  target
  objdump
  runner
  registers)

(defun number-registers (letter first limit)
  (loop for number from first below limit
        collect (format nil "~A~D" letter number)))

(defun find-processor (kind)
  (destructuring-bind (target objdump runner registers)
      (cond ((string= kind "thumb")
             (list "LinuxThumb" "arm-none-eabi-objdump" '("qemu-arm") (number-registers "r" 4 12)))
            ((string= kind "thumb0")
             (list "LinuxCortexM0" "arm-none-eabi-objdump" '("qemu-arm" "-cpu" "cortex-m0")
                   (number-registers "r" 4 8)))
            ((string= kind "board")
             (list nil "arm-none-eabi-objdump" :none (number-registers "r" 4 12)))
            ((string= kind "riscv32")
             (list "LinuxRISCV32" "riscv64-unknown-elf-objdump" '("qemu-riscv32")
                   (number-registers "s" 0 12)))
            ((string= kind "riscv64")
             (list "LinuxRISCV64" "riscv64-unknown-elf-objdump" '("qemu-riscv64")
                   (number-registers "s" 0 12)))
            ((string= kind "arm64")
             (list "LinuxArm64" "aarch64-linux-gnu-objdump" '("qemu-aarch64")
                   (number-registers "x" 19 29)))
            ((string= kind "x86")
             (list "LinuxX86_64" "x86_64-linux-gnu-objdump" nil
                   '("rbx" "rbp" "r12" "r13" "r14" "r15")))
            (t (error "there is no processor ~A" kind)))
    (make-processor :kind kind
                    :target target
                    :objdump objdump
                    :runner runner
                    :registers registers)))

(defun is-thumb (processor)
  (member (processor-kind processor) '("thumb" "thumb0" "board") :test #'string=))

(defun is-digits (text)
  (and (plusp (length text)) (every #'digit-char-p text)))

(defun list-spellings (processor register)
  "Every name the disassembler gives a register or a part of it."
  (let ((kind (processor-kind processor))
        (rest-name (subseq register 1)))
    (cond ((is-thumb processor)
           (list register (cond ((string= register "r9") "sb")
                                ((string= register "r10") "sl")
                                ((string= register "r11") "fp")
                                (t register))))
          ((string= kind "arm64") (list register (format nil "w~A" rest-name)))
          ((string= kind "x86")
           (if (is-digits rest-name)
               (loop for ending in '("" "d" "w" "b")
                     collect (format nil "~A~A" register ending))
               (append (list register (format nil "e~A" rest-name) rest-name)
                       (if (string= register "rbx") '("bl" "bh") '("bpl")))))
          ((string= register "s0") '("fp" "s0"))
          (t (list register)))))

(defun list-all-spellings (processor registers)
  (loop for register in registers
        append (list-spellings processor register)))

(defun find-number (name)
  (or (cdr (assoc name '(("sb" . 9) ("sl" . 10) ("fp" . 11) ("ip" . 12) ("sp" . 13) ("lr" . 14)
                         ("pc" . 15))
                  :test #'string=))
      (if (and (plusp (length name))
               (char= (char name 0) #\r)
               (is-digits (subseq name 1)))
          (parse-integer name :start 1)
          99)))

(defun list-named (operands)
  "The registers an instruction names, with each list of Thumb written out."
  (let ((text operands))
    (loop for (nil low high)
            in (find-matches "\\b(r\\d+|sb|sl|fp)-(r\\d+|sb|sl|fp|ip|lr)\\b" operands)
          do (setf text (format nil "~A ~{~A~^ ~}"
                                text
                                (number-registers "r"
                                                  (find-number low)
                                                  (1+ (find-number high))))))

    (mapcar #'first (find-matches "[a-z]+\\d*[a-z]?" text))))

(defun names-any (names wanted)
  (some (lambda (name) (member name wanted :test #'string=)) names))
