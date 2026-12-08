@ hidtest.s - ctr_hid's program: hid:USER's sensors, touch screen and circle pad, read from its shared memory.
@ SPDX-License-Identifier: GPL-3.0-or-later
@
@ The block mapped at 10000000h; the gyroscope's calibration; the accelerometer and the gyroscope enabled, each
@ event waited for (100 ms at most) and its last entry and raw entry read (src/sys/ctr/service/hid.lisp, after
@ Azahar's hid.cpp and ScarletNX's hid.c); then, after the pad script (hid.pad) has touched the lower screen's middle
@ and let go and pushed the circle pad right, the touch screen's last entry and the pad's circle position.
@ REPORT says "hid: <what> R0 R1 R2", the words the line names; the sensors' s16 sign-extended.
        .syntax unified
        .arm
        .text
        .include "ctrtest.inc"
        ctr_3dsx_header

        .equ    BLOCK, 0x10000000

        .macro  word i, value
        ldr     r0, =\value
        str     r0, [r10, #(0x80+4*\i)]
        .endm
        .macro  request
        mov     r0, r11
        svc     0x32
        ldr     r1, [r10, #0x84]
        ldr     r2, [r10, #0x88]
        .endm

code:   mrc     p15, 0, r10, c13, c0, 3
        ldr     r1, hidname
        ldr     r2, hidname+4
        mov     r3, #8
        mov     lr, pc
        b       service
        mov     r11, r0
        cmp     r0, #0
        movne   r0, #1
        mov     r1, #0
        mov     r2, #0
        report  "hid:USER from srv:, a session"

        word    0, 0x000A0000           @ GetIPCHandles
        request
        ldr     r5, [r10, #0x8C]        @ the block
        ldr     r6, [r10, #0x98]        @ the accelerometer's event
        ldr     r7, [r10, #0x9C]        @ the gyroscope's
        mov     r2, #0
        report  "GetIPCHandles"
        mov     r0, r5
        ldr     r1, =BLOCK
        mov     r2, #1                  @ read
        ldr     r3, =0x10000000         @ the other side's: whatever
        svc     0x1F
        mov     r1, #0
        mov     r2, #0
        report  "MapMemoryBlock"

        word    0, 0x00160000           @ GetGyroscopeLowCalibrateParam
        request
        ldr     r8, [r10, #0x8C]
        ldr     r9, [r10, #0x90]
        ldr     r0, [r10, #0x88]
        mov     r1, r8
        mov     r2, r9
        report  "the gyroscope's calibration, words 0 to 2"
        ldr     r0, [r10, #0x94]
        ldr     r1, [r10, #0x98]
        mov     r2, #0
        report  "words 3 and 4"

        word    0, 0x00110000           @ EnableAccelerometer
        request
        word    0, 0x00130000           @ EnableGyroscopeLow
        request
        mov     r0, r6
        ldr     r2, =100000000
        mov     r3, #0
        svc     0x24
        mov     r1, #0
        mov     r2, #0
        report  "the accelerometer's event, 100 ms at most"
        ldr     r9, =(BLOCK+0x108)
        mov     lr, pc
        b       sensor
        report  "the accelerometer's last entry"
        ldrsh   r0, [r9, #0x18]
        ldrsh   r1, [r9, #0x1A]
        ldrsh   r2, [r9, #0x1C]
        report  "its raw entry"
        mov     r0, r7
        ldr     r2, =100000000
        mov     r3, #0
        svc     0x24
        mov     r1, #0
        mov     r2, #0
        report  "the gyroscope's event, 100 ms at most"
        ldr     r9, =(BLOCK+0x158)
        mov     lr, pc
        b       sensor
        report  "the gyroscope's last entry"
        ldrsh   r0, [r9, #0x18]
        ldrsh   r1, [r9, #0x1A]
        ldrsh   r2, [r9, #0x1C]
        report  "its raw entry"

        ldr     r0, =700000000          @ 700 ms: the pad script touches, lets go and pushes the circle pad
        mov     r1, #0
        svc     0x0A
        ldr     r9, =(BLOCK+0xA8)
        ldr     r3, [r9, #0x10]         @ the touch screen's last entry
        add     r3, r9, r3, lsl #3
        ldrh    r0, [r3, #0x20]
        ldrh    r1, [r3, #0x22]
        ldr     r2, [r3, #0x24]
        report  "the touch screen after a release: x, y, valid"
        ldr     r9, =BLOCK
        ldr     r3, [r9, #0x10]         @ the pad's last entry
        add     r3, r9, r3, lsl #4
        ldrsh   r0, [r3, #0x34]
        ldrsh   r1, [r3, #0x36]
        mov     r2, #0
        report  "the circle pad pushed right: x, y"
        svc     0x03

@ the last entry of the sensor section at r9: its three s16 in r0 to r2
sensor: ldr     r3, [r9, #0x10]
        add     r3, r3, r3, lsl #1      @ 6 bytes an entry
        add     r3, r9, r3, lsl #1
        ldrsh   r0, [r3, #0x20]
        ldrsh   r1, [r3, #0x22]
        ldrsh   r2, [r3, #0x24]
        bx      lr

hidname: .ascii "hid:USER"
        ctr_service_routines
        ctr_report_routines hid
        .ltorg
code_end:
        .long   0
ro_end:
