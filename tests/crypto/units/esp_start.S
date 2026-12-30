# Start code for a LinuxRISCV32 program on a bare ESP32 chip: its system calls go to semihosting.
    .option norvc
    .section .text.start
    .globl start
start:
    la sp, kernel_stack_end
    csrw mscratch, sp
    la t0, trap
    csrw mtvec, t0
    la a1, open_input
    li a0, 1
    call semihost
    la t0, input_handle
    sw a0, 0(t0)
    la a1, open_output
    li a0, 1
    call semihost
    la t0, output_handle
    sw a0, 0(t0)
    li sp, STACK_END
    li t0, ENTRY
    jr t0

    .balign 16
semihost:
    slli x0, x0, 0x1f
    ebreak
    srai x0, x0, 7
    ret

    .balign 256
trap:
    csrrw sp, mscratch, sp
    addi sp, sp, -32
    sw ra, 0(sp)
    sw t0, 4(sp)
    sw t1, 8(sp)
    sw a1, 12(sp)
    csrr t0, mcause
    li t1, 11
    bne t0, t1, broken
    csrr t0, mepc
    addi t0, t0, 4
    csrw mepc, t0
    li t0, 63
    beq a7, t0, read
    li t0, 64
    beq a7, t0, write
    li t0, 93
    beq a7, t0, exit
    li t0, 94
    beq a7, t0, exit
    li a0, 0
back:
    lw a1, 12(sp)
    lw t1, 8(sp)
    lw t0, 4(sp)
    lw ra, 0(sp)
    addi sp, sp, 32
    csrrw sp, mscratch, sp
    mret

read:
    la t0, input_handle
    li a0, 6
    j move
write:
    la t0, output_handle
    li a0, 5
move:
    lw t0, 0(t0)
    la t1, request
    sw t0, 0(t1)
    sw a1, 4(t1)
    sw a2, 8(t1)
    mv a1, t1
    call semihost
    sub a0, a2, a0
    j back

exit:
    mv t0, a0
stop:
    la a1, request
    li t1, 0x20026
    sw t1, 0(a1)
    sw t0, 4(a1)
    li a0, 0x20
    call semihost
    j .

broken:
    csrr t1, mepc
    csrr a0, mtval
    la a1, trapped
    sw t0, 0(a1)
    sw t1, 4(a1)
    sw a0, 8(a1)
    la t1, request
    la t0, output_handle
    lw t0, 0(t0)
    sw t0, 0(t1)
    sw a1, 4(t1)
    li t0, 12
    sw t0, 8(t1)
    mv a1, t1
    li a0, 5
    call semihost
    li t0, 99
    j stop

    .balign 4
open_input:
    .word name, 0, 3
open_output:
    .word name, 4, 3
name:
    .asciz ":tt"
    .balign 4
input_handle: .word 0
output_handle: .word 0
request: .word 0, 0, 0
trapped: .word 0, 0, 0
    .balign 16
    .space 256
kernel_stack_end:
