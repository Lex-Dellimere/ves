;;;; The blocks that are compared, for each processor.

(in-package :assembly-blocks)

(defun repeat-line (line count)
  (join-texts (make-list count :initial-element line)))

(defun join-lines (&rest lines)
  (format nil "~{~A~%~}" lines))

(defun list-thumb-blocks ()
  (let ((far (format nil "    movw r4, #4660~%")))
    (list
     (join-lines "again:" "    subs r0, #1" "    bne again" "    b done" "    nop" "done:"
                 "    bx lr")
     (join-lines "    cbz r0, out" "    cbnz r3, out" "    ldr r1, =0x12345678"
                 "    ldr r10, =0xDEADBEEF" "    ldr r2, =0x12345678" "out:" "    bx lr")
     (join-lines "    tst lr, #4" "    ite eq" "    mrseq r0, msp" "    mrsne r0, psp" "    bx lr")
     (join-lines "    cmp r0, #3" "    itttt ge" "    movge r1, #7" "    addge r1, r2, r3"
                 "    lslge r1, r1, #2" "    addge.w r8, r8, #1" "    ittee ne"
                 "    ldrne r4, [r5, #8]" "    strne r4, [r5]" "    andeq r4, r5"
                 "    popeq {r4, pc}" "    bx lr")
     (join-lines "    it cc" "    bxcc lr" "    adr r0, table" "    ldr r1, table"
                 "    ldr.w r11, table" "    bx lr" "    .balign 4" "table:"
                 "    .word 0x01020304, 5, table_end - table" "    .hword 7" "    .byte 1, 2"
                 "table_end:")
     (format nil "    beq there~%~Athere:~%    bhi there~%    b near~%~Anear:~%~A"
             (repeat-line far 200)
             (repeat-line far 700)
             (join-lines "    bl there" "    beq there" "    b there"))
     (join-lines "    movs r0, r0" "    movs.w r0, r1" "    mov.w r2, #3" "    b.w here"
                 "    b.n here" "here:" "    beq.w here" "    adds.w r1, r1, #1"
                 "    ldr.w r0, [r1, #4]" "    b.w here")
     (join-lines "    movs r0, #(1 << 4) | 3" "    movw r1, #4 * (3 + 2)"
                 "    ldr r2, [sp, #64 - 8]" "    mov r3, #~0xFF" "    bx lr"))))

(defun list-thumb0-blocks ()
  (let ((far (format nil "    adds r4, #1~%")))
    (list
     (join-lines "again:" "    subs r0, #1" "    bne again" "    b done" "    adds r0, #2"
                 "done:" "    bx lr")
     (join-lines "    ldr r1, =0x12345678" "    ldr r5, =0xDEADBEEF" "    ldr r2, =0x12345678"
                 "    bx lr")
     (join-lines "    mov r0, lr" "    movs r1, #4" "    tst r0, r1" "    mrs r0, msp"
                 "    mrs r1, psp" "    dsb" "    isb" "    bx lr")
     (join-lines "    adr r0, table" "    ldr r1, table" "    movs r2, #1" "    bx lr"
                 "    .balign 4" "table:" "    .word 0x01020304, 5, table_end - table"
                 "    .hword 7" "    .byte 1, 2" "table_end:")
     (format nil "    beq there~%~Athere:~%    bhi there~%    b near~%~Anear:~%~A"
             (repeat-line far 100)
             (repeat-line far 700)
             (join-lines "    bl there" "    b near"))
     (join-lines "    movs r0, #(1 << 4) | 3" "    ldr r2, [sp, #64 - 8]" "    rev16 r3, r2"
                 "    push {r4, lr}" "    pop {r4, pc}"))))

(defun list-riscv-blocks ()
  (let ((far (format nil "    addi t0, t0, 1~%")))
    (list
     (join-lines "again:" "    addi a0, a0, -1" "    bnez a0, again" "    j done" "    nop"
                 "done:" "    ret")
     (format nil "~A~A    j out~%"
             (join-lines "    beq a0, a1, out" "    bltu a0, a1, out" "    bge a1, a2, out" "out:"
                         "    jal ra, out" "    jal out")
             (repeat-line far 400))
     (join-lines "    la t1, table" "    lw a0, 4(t1)" "    li a1, 0x12345678"
                 "    addi a2, zero, 16" "    j over" "table:" "    .word 1, 2, 3"
                 "    .byte 1, 0, 0, 0" "table_end:" "over:" "    j over")
     (join-lines "    csrr t0, cycle" "    fence rw, w" "    amoadd.w.aqrl a0, a1, (a2)"
                 "    ret"))))

(defun list-arm64-blocks ()
  (let ((far (format nil "    add x4, x4, #1~%")))
    (list
     (join-lines "again:" "    subs x0, x0, #1" "    b.ne again" "    b done" "    nop" "done:"
                 "    ret")
     (join-lines "    cbz x0, out" "    cbnz w3, out" "    tbz x4, #35, out"
                 "    tbnz w5, #3, out" "    ldr x1, =0x123456789ABCDEF0"
                 "    ldr x10, =0xFFFFFFFFDEADBEEF" "    ldr x2, =0x123456789ABCDEF0" "out:"
                 "    ret")
     (join-lines "    adr x0, table" "    ldr x1, table" "    ldr w2, table" "    b.lt later"
                 "later:" "    ret" "    .balign 8" "table:" "    .quad 0x0102030405060708"
                 "    .word 5, table_end - table" "table_end:")
     (join-lines "    ldr w10, =0xDEADBEEF" "    b.vs over" "    nop" "over:" "    b over")
     (format nil "~A~Ahere:~%~A"
             (join-lines "    beq here" "    bl here")
             (repeat-line far 300)
             (join-lines "    b.hi here" "    bl here" "    adr x4, here" "    adr x2, there"
                         "there:" "    b here")))))

(defun list-x86-blocks ()
  (list
   (join-lines "again:" "    dec rax" "    jnz again" "    jmp done" "    nop" "done:" "    ret")
   (join-lines "    test rax, rax" "    jz out" "    lea rcx, [rip+out]"
               "    mov rdx, [rip+table+8]" "    jmp out" "table:" "    .quad 1, 2" "out:"
               "    lock add dword ptr [rcx], 1" "    rep movsb" "    repne scasb"
               "    call out" "    ret")
   (format nil "    jc away~%    jmp away~%~Aaway:~%    ja away~%    ret~%"
           (repeat-line (format nil "    mov rax, 0x1122334455667788~%") 14))))

(defun list-blocks (kind)
  (cond ((string= kind "thumb") (list-thumb-blocks))
        ((string= kind "thumb0") (list-thumb0-blocks))
        ((starts-with "riscv" kind) (list-riscv-blocks))
        ((string= kind "arm64") (list-arm64-blocks))
        ((string= kind "x86") (list-x86-blocks))
        (t (error "there are no blocks for ~A" kind))))
