;;;; Builds one block with Ves and with GNU as and compares the bytes.

(in-package :assembly-blocks)

(defstruct block-target
  tools
  options
  head
  name
  touched)

(defun find-block-target (kind)
  (destructuring-bind (tools options head name touched)
      (cond ((string= kind "thumb")
             (list "arm-none-eabi-" nil (format nil ".syntax unified~%.arch armv7e-m~%.thumb~%")
                   "LinuxThumb" "r0, r1, r2, r3, r4, r5, r8, r10, r11, sp, lr, memory"))
            ((string= kind "thumb0")
             (list "arm-none-eabi-" '("-mcpu=cortex-m0") (format nil ".syntax unified~%.thumb~%")
                   "LinuxCortexM0" "r0, r1, r2, r3, r4, r5, r8, r10, r11, sp, lr, memory"))
            ((string= kind "riscv32")
             (list "riscv64-unknown-elf-" '("-march=rv32ima_zicsr" "-mabi=ilp32")
                   (format nil ".option norvc~%.option norelax~%")
                   "LinuxRISCV32" "a0, a1, a2, t0, t1, ra, memory"))
            ((string= kind "riscv64")
             (list "riscv64-unknown-elf-" '("-march=rv64ima_zicsr")
                   (format nil ".option norvc~%.option norelax~%")
                   "LinuxRISCV64" "a0, a1, a2, t0, t1, ra, memory"))
            ((string= kind "x86")
             (list "x86_64-linux-gnu-" nil (format nil ".intel_syntax noprefix~%")
                   "LinuxX86_64" "rax, rcx, rdx, rsi, rdi, rsp, memory"))
            ((string= kind "arm64")
             (list "aarch64-linux-gnu-" '("-march=armv8.2-a") ""
                   "LinuxArm64" "x0, x1, x2, x4, x10, lr")))
    (make-block-target :tools tools :options options :head head :name name :touched touched)))

(defun write-block-project (kind target folder block-text)
  (let* ((is-for-chip (contains "msp" block-text))
         (aim (cond ((not is-for-chip) (block-target-name target))
                    ((string= kind "thumb") "CortexM4")
                    ((string= kind "thumb0") "CortexM0")
                    (t (block-target-name target))))
         (regions (if is-for-chip
                      "
flash: Region = Region { start = 0x0800_0000, size = 1024KiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }
"
                      ""))
         (body (join-texts
                (loop for line in (split-lines (replace-text block-text "rip+" ""))
                      collect (format nil "        ~A~%" (string-trim " " line))))))
    (write-text (join-path folder "build.ves") (write-project-text aim regions))
    (write-text (join-path folder "src/main.ves")
                (format nil "block() = never {
    asm touches ~A {
~A    }
} $ {
    naked
}

reactor Main {
    on start {
        block()
    }
}
"
                        (block-target-touched target)
                        body))))

(defun run-checked (words folder)
  (let ((outcome (run-tool words :folder folder)))
    (unless (has-succeeded outcome)
      (give-up "~A" (spell-command-fault words outcome)))

    outcome))

(defun assemble-block (kind target folder block-text)
  "The bytes of the section .text that GNU as and ld write."
  (let ((pool (if (or (starts-with "riscv" kind) (string= kind "x86")) "" "    .ltorg
"))
        (tools (block-target-tools target)))
    (write-text (join-path folder "all.s")
                (format nil "~A~A~A" (block-target-head target) block-text pool))

    (run-checked (append (list (format nil "~Aas" tools))
                         (block-target-options target)
                         (list "-o" "all.o" "all.s"))
                 folder)
    (run-checked (append (list (format nil "~Ald" tools))
                         (when (string= kind "riscv32")
                           (list "-m" "elf32lriscv"))
                         (list "-Ttext=0x400000" "-e" "0" "-o" "all" "all.o"))
                 folder)
    (run-checked (list (format nil "~Aobjcopy" tools) "-O" "binary" "-j" ".text" "all" "all.bin")
                 folder)

    (read-bytes (join-path folder "all.bin"))))

(defun find-function-place (target program)
  "The address and the size of the function block."
  (let* ((words (list (format nil "~Anm" (block-target-tools target)) "-S" program))
         (line (find-if (lambda (line) (ends-with " block" line))
                        (split-lines (outcome-output (run-tool words)))))
         (fields (split-words line)))
    (values (logandc2 (parse-integer (first fields) :radix 16) 1)
            (parse-integer (second fields) :radix 16))))

(defun read-block-bytes (target program)
  "The bytes of the function block in the program."
  (multiple-value-bind (address size) (find-function-place target program)
    (let* ((words (list (format nil "~Aobjdump" (block-target-tools target)) "-h" program))
           (headers (split-lines (outcome-output (run-tool words))))
           (fields (split-words
                    (find-if (lambda (line) (starts-with "0 " (string-trim " " line))) headers)))
           (all-fields (if (> (length fields) 6)
                           fields
                           (append (list "0" "") (rest fields))))
           (start (parse-integer (fourth all-fields) :radix 16))
           (offset (parse-integer (sixth all-fields) :radix 16))
           (first-byte (+ (- address start) offset)))
      (subseq (read-bytes program) first-byte (+ first-byte size)))))

(defun find-difference (made wanted)
  "The first place, in steps of 2 bytes, at which the two differ."
  (let ((shorter (min (length made) (length wanted))))
    (or (loop for place from 0 below shorter by 2
              unless (equalp (subseq made place (min (length made) (+ place 2)))
                             (subseq wanted place (min (length wanted) (+ place 2))))
                return place)
        shorter)))

(defun cut-bytes (bytes place)
  (subseq bytes (min place (length bytes)) (min (length bytes) (+ place 8))))

(defun compare-block (index made wanted tally)
  (cond ((equalp made wanted)
         (count-good tally)
         (format t "block ~D: ~D bytes are right~%" index (length made)))
        (t
         (incf (tally-bad tally))

         (let ((place (find-difference made wanted)))
           (format t "block ~D: differs at ~D of ~D and ~D: ~A wanted ~A~%"
                   index
                   place
                   (length made)
                   (length wanted)
                   (spell-hex (cut-bytes made place))
                   (spell-hex (cut-bytes wanted place)))))))

(defun check-block (kind target scratch index block-text tally)
  (let* ((folder (join-path scratch (format nil "block_~D" index)))
         (program (join-path folder "build/program")))
    (make-folder (join-path folder "src"))
    (make-folder (join-path folder "build"))
    (write-block-project kind target folder block-text)

    (when (is-file program)
      (delete-path program))

    (let ((built (run-tool (list (find-compiler) folder "all"))))
      (cond ((or (string/= (outcome-errors built) "") (not (is-file program)))
             (incf (tally-bad tally))
             (format t "block ~D does not build: ~A~%"
                     index (cut-text (outcome-errors built) 600)))
            (t
             (let ((wanted (assemble-block kind target folder block-text)))
               (compare-block index (read-block-bytes target program) wanted tally)))))))
