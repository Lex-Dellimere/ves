@ The boot stage in chips/RP2040/boot_stage.ves. check_boot_stage.lisp compares the two.
.syntax unified
.cpu cortex-m0plus
.thumb

.equ pads, 0x40020000
.equ first_pad, 8
.equ control, 0x00
.equ frames, 0x04
.equ enable, 0x08
.equ divider, 0x14
.equ state, 0x28
.equ data, 0x60

run:
    push {lr}
    ldr r3, =pads
    movs r0, #0x21
    str r0, [r3, #4]
    ldr r0, [r3, #first_pad]
    movs r1, #2
    bics r0, r1
    str r0, [r3, #first_pad]
    str r0, [r3, #first_pad + 4]
    str r0, [r3, #first_pad + 8]
    str r0, [r3, #first_pad + 12]

    movs r3, #0x18
    lsls r3, r3, #24
    movs r7, #0
    movs r6, #1
    str r7, [r3, #enable]
    movs r1, #2
    str r1, [r3, #divider]
    movs r2, #0xF0
    str r6, [r3, r2]

    movs r1, #7
    lsls r1, r1, #16
    str r1, [r3, #control]
    str r6, [r3, #enable]

    movs r0, #0x35
    bl ask
    movs r1, #2
    tst r0, r1
    bne is_quad
    movs r0, #6
    str r0, [r3, #data]
    bl settle
    ldr r0, [r3, #data]
    str r6, [r3, #data]
    str r7, [r3, #data]
    str r1, [r3, #data]
    bl settle
    ldr r0, [r3, #data]
    ldr r0, [r3, #data]
    ldr r0, [r3, #data]

still_writes:
    movs r0, #5
    bl ask
    tst r0, r6
    bne still_writes

is_quad:
    str r7, [r3, #enable]
    ldr r0, =0x005F0300
    str r0, [r3, #control]
    str r7, [r3, #frames]
    movs r2, #0xF4
    ldr r0, =0x00002221
    str r0, [r3, r2]
    str r6, [r3, #enable]
    movs r0, #0xEB
    str r0, [r3, #data]
    movs r0, #0xA0
    str r0, [r3, #data]
    bl settle

    str r7, [r3, #enable]
    ldr r0, =0xA0002022
    str r0, [r3, r2]
    str r6, [r3, #enable]

    pop {r0}
    cmp r0, #0
    beq begin
    bx r0

begin:
    ldr r0, =0x10000100
    ldr r1, =0xE000ED08
    str r0, [r1]
    ldm r0, {r0, r1}
    msr msp, r0
    bx r1

ask:
    mov r5, lr
    str r0, [r3, #data]
    str r0, [r3, #data]
    bl settle
    ldr r0, [r3, #data]
    ldr r0, [r3, #data]
    bx r5

settle:
    movs r4, #5
wait:
    ldr r0, [r3, #state]
    ands r0, r4
    cmp r0, #4
    bne wait
    bx lr

    .ltorg
