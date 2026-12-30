;;;; How each processor loads its registers, runs one case and writes them out.

(in-package :assembly-writes)

(defstruct machine
  registers
  runner
  word
  spare
  again
  skip
  load-text
  save-text
  start-text
  head
  (entry "")
  (flags nil))

(defun join-lines (lines)
  (format nil "~{~A~^~%~}" lines))

(defun number-registers (letter numbers)
  (loop for number in numbers
        collect (format nil "~A~D" letter number)))

(defun list-numbers (first limit)
  (loop for number from first below limit
        collect number))

(defun make-thumb-machine ()
  (make-machine
   :registers (append (number-registers "r" (list-numbers 0 13)) '("lr"))
   :runner '("qemu-arm")
   :word 4
   :spare "s31"
   :again "b.w ~A"
   :skip (format nil "\\bsp\\b|\\bpc\\b|^(b|bl|bx|blx|b\\w\\w|cb\\w*|tb\\w|svc|udf|bkpt|push|pop|~
                      wfi|wfe|it|v\\w+|sev|yield|sg|msr)\\b|r13")
   :load-text (join-lines (append (loop for number below 13
                                        collect (format nil "ldr r~D, =VALUE~:*~D" number))
                                  '("ldr lr, =VALUE13")))
   :save-text (join-lines '("push {r0-r12, lr}" "mov r1, sp" "movs r0, #1" "movs r2, #56"
                            "movs r7, #4" "svc 0" "movs r0, #0" "movs r7, #1" "svc 0" ".ltorg"))
   :start-text (join-lines '("ldr r0, [sp, #8]" "movs r1, #0" "1: ldrb r2, [r0], #1" "cbz r2, 2f"
                             "subs r2, #48" "movs r3, #10" "mla r1, r1, r3, r2" "b 1b"
                             "2: ldr r3, =table" "ldr pc, [r3, r1, lsl #2]" ".ltorg"))
   :head (format nil ".syntax unified~%.arch armv7e-m~%.fpu fpv4-sp-d16~%.thumb~%")
   :entry (format nil ".thumb_func~%")))

(defun make-thumb0-machine ()
  "Only r0 to r7 are read and written directly, so r8 to r12 go through r0."
  (let ((machine (make-thumb-machine)))
    (setf (machine-runner machine) '("qemu-arm" "-cpu" "cortex-m0"))
    (setf (machine-spare machine) "sp")
    (setf (machine-again machine) "bx lr")
    (setf (machine-head machine) (format nil ".syntax unified~%.cpu cortex-m0~%.thumb~%"))
    (setf (machine-load-text machine)
          (join-lines (append (loop for number in '(8 9 10 11 12 13)
                                    for name in '("r8" "r9" "r10" "r11" "r12" "lr")
                                    collect (format nil "ldr r0, =VALUE~D~%mov ~A, r0"
                                                    number name))
                              (loop for number below 8
                                    collect (format nil "ldr r~D, =VALUE~:*~D" number)))))
    (setf (machine-save-text machine)
          (join-lines (append '("push {lr}" "sub sp, #20" "push {r0-r7}")
                              (loop for number from 8 below 13
                                    collect (format nil "mov r0, r~D~%str r0, [sp, #~D]"
                                                    number (* 4 number)))
                              '("mov r1, sp" "movs r0, #1" "movs r2, #56" "movs r7, #4"
                                "svc 0" "movs r0, #0" "movs r7, #1" "svc 0" ".ltorg"))))
    (setf (machine-start-text machine)
          (join-lines '("ldr r0, [sp, #8]" "movs r1, #0" "1: ldrb r2, [r0]" "adds r0, #1"
                        "cmp r2, #0" "beq 2f" "subs r2, #48" "movs r3, #10" "muls r1, r3"
                        "adds r1, r2" "b 1b" "2: ldr r3, =table" "lsls r1, #2"
                        "ldr r3, [r3, r1]" "bx r3" ".ltorg")))

    machine))

(defun make-arm64-machine ()
  (make-machine
   :registers (number-registers "x" (list-numbers 0 31))
   :runner '("qemu-aarch64")
   :word 8
   :spare "q31"
   :again "b ~A"
   :skip (format nil "\\bw?sp\\b|\\b[qd]\\d+\\b|^(b|bl|br|blr|b\\.\\w+|cb\\w*|tb\\w*|ret|svc|brk|~
                      hlt|udf|wfe|wfi|msr|pac\\w*|aut\\w*|xpaclri|bti|hint|dc|ic|sev\\w*|yield)\\b")
   :load-text (join-lines (loop for number below 31
                                collect (format nil "ldr x~D, =VALUE~:*~D" number)))
   :save-text (join-lines (append
                           '("sub sp, sp, #256")
                           (loop for number below 31
                                 collect (format nil "str x~D, [sp, #~D]" number (* 8 number)))
                           '("mov x1, sp" "mov x0, #1" "mov x2, #248" "mov x8, #64" "svc #0"
                             "mov x0, #0" "mov x8, #93" "svc #0" ".ltorg")))
   :start-text (join-lines '("ldr x0, [sp, #16]" "mov x1, #0" "1: ldrb w2, [x0], #1" "cbz w2, 2f"
                             "sub w2, w2, #48" "mov x3, #10" "madd x1, x1, x3, x2" "b 1b"
                             "2: ldr x3, =table" "ldr x3, [x3, x1, lsl #3]" "br x3" ".ltorg"))
   :head ""))

(defun make-x86-machine ()
  (let ((registers (append '("rax" "rcx" "rdx" "rbx" "rbp" "rsi" "rdi")
                           (number-registers "r" (list-numbers 8 16)))))
    (make-machine
     :registers registers
     :runner nil
     :word 8
     :spare "xmm15"
     :again "jmp ~A"
     :skip (format nil "\\b(rsp|esp|sp|spl)\\b|xmm|^(j\\w+|call|ret|leave|push\\w*|pop\\w*|loop|~
                        syscall|int3|int|ud2|rd\\w*|xsave\\w*|xrstor\\w*|xgetbv|cpuid|std|lock|~
                        cl\\w+|prefetch\\w*|fx\\w*|ldmxcsr|mov \\w+, [cdefgs]s$)\\b")
     :load-text (join-lines (loop for register in registers
                                  for number from 0
                                  collect (format nil "mov ~A, VALUE~D" register number)))
     :save-text (join-lines (append
                             '("cld")
                             (loop for register in (reverse registers)
                                   collect (format nil "push ~A" register))
                             '("mov rsi, rsp" "mov edi, 1" "mov edx, 120" "mov eax, 1" "syscall"
                               "xor edi, edi" "mov eax, 60" "syscall")))
     :start-text (join-lines '("mov rsi, [rsp+16]" "xor ecx, ecx" "1: movzx eax, byte ptr [rsi]"
                               "test eax, eax" "jz 2f" "sub eax, 48" "imul ecx, ecx, 10"
                               "add ecx, eax" "inc rsi" "jmp 1b" "2: jmp qword ptr [table+rcx*8]"))
     :head (format nil ".intel_syntax noprefix~%"))))

(defun write-riscv-start (bits)
  (let ((load-word (if (= bits 32) "lw" "ld")))
    (join-lines (list (format nil "~A a0, ~D(sp)" load-word (floor (* 2 bits) 8))
                      "li a1, 0" "1: lbu a2, 0(a0)" "addi a0, a0, 1" "beqz a2, 2f"
                      "addi a2, a2, -48" "li a3, 10" "mul a1, a1, a3" "add a1, a1, a2" "j 1b"
                      (format nil "2: slli a1, a1, ~D" (if (= bits 32) 2 3))
                      "la a3, table" "add a3, a3, a1"
                      (format nil "~A a3, 0(a3)" load-word)
                      "jr a3"))))

(defun write-riscv-save (bits numbers)
  (let ((store-word (if (= bits 32) "sw" "sd")))
    (join-lines (append
                 '("addi sp, sp, -256")
                 (loop for number in numbers
                       for place from 0
                       collect (format nil "~A x~D, ~D(sp)"
                                       store-word number (floor (* place bits) 8)))
                 (list "mv a1, sp" "li a0, 1" (format nil "li a2, ~D" (floor (* 30 bits) 8))
                       "li a7, 64" "ecall" "li a0, 0" "li a7, 93" "ecall")))))

(defun make-riscv-machine (bits)
  (let ((numbers (remove 2 (list-numbers 1 32))))
    (make-machine
     :registers (number-registers "x" numbers)
     :runner (list (format nil "qemu-riscv~D" bits))
     :word (floor bits 8)
     :spare "t6"
     :again "j ~A"
     :skip (format nil "\\b(sp|x2|x31|t6)\\b|^(b\\w+|j\\w*|call|tail|ret|e\\w+|unimp|~
                        cbo\\.\\w+|la|lla|pause)\\b")
     :load-text (join-lines (loop for number in numbers
                                  collect (format nil "li x~D, VALUE~:*~D" number)))
     :save-text (write-riscv-save bits numbers)
     :start-text (write-riscv-start bits)
     :head (format nil ".option norvc~%.option norelax~%")
     :flags (if (= bits 32) '("-m" "elf32lriscv") nil))))

(defun find-machine (kind)
  (cond ((string= kind "thumb") (make-thumb-machine))
        ((string= kind "thumb0") (make-thumb0-machine))
        ((string= kind "arm64") (make-arm64-machine))
        ((string= kind "x86") (make-x86-machine))
        ((string= kind "riscv32") (make-riscv-machine 32))
        ((string= kind "riscv64") (make-riscv-machine 64))
        (t (error "there is no machine ~A" kind))))
