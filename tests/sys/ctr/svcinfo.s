@ svcinfo.s - ctr_svc_info's program: the kernel's calls about a handle, a thread and the process, and the
@ process's cache calls, each with a handle of the kind it takes and one of another kind.
@ SPDX-License-Identifier: GPL-3.0-or-later
@
@ A 3DSX with no relocations, made without a linker (mk3dsx.cmake, ctrtest.inc). After each call, REPORT
@ says "svcinfo: <what> R0 R1 R2" through OutputDebugString, the registers in hex as the call left them;
@ tests.cmake holds the lines to what the kernel answers (src/sys/ctr/kernel/svc.lisp, after Azahar's
@ svc.cpp: [AZAHAR], docs/refs.md).
        .syntax unified
        .arm
        .text
        .include "ctrtest.inc"
        ctr_3dsx_header

        .equ    THREAD, 0xFFFF8000      @ the pseudo-handles of this thread and this process
        .equ    PROCESS, 0xFFFF8001

code:   ldr     r1, =PROCESS
        svc     0x35
        report  "GetProcessId process"
        ldr     r1, =THREAD
        svc     0x35
        report  "GetProcessId thread"
        ldr     r1, =THREAD
        svc     0x36
        report  "GetProcessIdOfThread thread"
        mov     r1, #0                  @ an event that resets on one wake
        svc     0x17
        mov     r11, r1                 @ its handle, kept (show keeps r4 to r11)
        report  "CreateEvent"
        mov     r1, r11
        svc     0x36
        report  "GetProcessIdOfThread event"

        ldr     r1, =THREAD
        mov     r2, #0
        svc     0x2C
        report  "GetThreadInfo thread 0"
        ldr     r1, =THREAD
        mov     r2, #0x10000
        svc     0x2C
        mov     r9, r1
        report  "GetThreadInfo thread 10000"
        mrc     p15, 0, r0, c13, c0, 3  @ the thread's TLS as the CPU reads it, less the one the call gave
        eor     r0, r0, r9
        mov     r1, #0
        mov     r2, #0
        report  "TLS register less the TLS given"
        mov     r1, r11
        mov     r2, #0x10000
        svc     0x2C
        report  "GetThreadInfo event 10000"

        ldr     r1, =PROCESS
        mov     r2, #0
        svc     0x29
        report  "GetHandleInfo process 0"
        ldr     r1, =PROCESS
        mov     r2, #3
        svc     0x29
        report  "GetHandleInfo process 3"
        ldr     r1, =PROCESS
        ldr     r2, =0x32107
        svc     0x29
        report  "GetHandleInfo process 32107"
        mov     r1, r11
        mov     r2, #1
        svc     0x29
        report  "GetHandleInfo event 1"
        mov     r1, r11
        mov     r2, #0
        svc     0x29
        report  "GetHandleInfo event 0"
        mov     r1, #0
        mov     r2, #0
        svc     0x29
        report  "GetHandleInfo 0 0"

        ldr     r0, =PROCESS
        mov     r1, #0x00100000
        mov     r2, #0x1000
        svc     0x54
        report  "FlushProcessDataCache process"
        ldr     r0, =PROCESS
        mov     r1, #0x00100000
        mov     r2, #0x1000
        svc     0x53
        report  "StoreProcessDataCache process"
        ldr     r0, =PROCESS
        mov     r1, #0x00100000
        mov     r2, #0x1000
        svc     0x52
        report  "InvalidateProcessDataCache process"
        ldr     r0, =THREAD
        mov     r1, #0x00100000
        mov     r2, #0x1000
        svc     0x54
        report  "FlushProcessDataCache thread"
        mov     r0, r11
        mov     r1, #0x00100000
        mov     r2, #0x1000
        svc     0x53
        report  "StoreProcessDataCache event"
        mov     r0, #0x00100000
        mov     r1, #0x1000
        mov     r2, #0
        svc     0x93
        report  "InvalidateInstructionCacheRange"
        mov     r0, #0
        mov     r1, #0
        mov     r2, #0
        svc     0x94
        report  "InvalidateEntireInstructionCache"

        ldr     r1, =0x10000            @ Luma's: the application region's size, a New 3DS or not
        mov     r2, #0x80
        svc     0x2A
        report  "GetSystemInfo 10000 80"
        ldr     r1, =0x10000
        ldr     r2, =0x201
        svc     0x2A
        report  "GetSystemInfo 10000 201"
        ldr     r1, =0x10001            @ a New 3DS's information, which an Old 3DS refuses
        mov     r2, #0
        svc     0x2A
        report  "GetSystemInfo 10001 0"
        mov     r1, #0
        mov     r2, #1
        svc     0x2A
        mov     r9, r1                  @ the application's memory in use, for the line after
        mov     r1, #0
        mov     r2, #0
        svc     0x2A
        eor     r1, r1, r9
        report  "GetSystemInfo 0 0 less 0 1"

        ldr     r1, =PROCESS
        ldr     r2, =0x10005
        svc     0x2B
        report  "GetProcessInfo process 10005"
        ldr     r1, =PROCESS
        ldr     r2, =0x10002
        svc     0x2B
        report  "GetProcessInfo process 10002"
        ldr     r1, =PROCESS
        ldr     r2, =0x10004
        svc     0x2B
        report  "GetProcessInfo process 10004"
        ldr     r1, =PROCESS
        mov     r2, #22
        svc     0x2B
        report  "GetProcessInfo process 22"
        ldr     r1, =PROCESS
        mov     r2, #9
        svc     0x2B
        report  "GetProcessInfo process 9"
        ldr     r1, =THREAD
        mov     r2, #0
        svc     0x2B
        report  "GetProcessInfo thread 0"

        ldr     r1, =THREAD
        svc     0x38
        report  "GetResourceLimit thread"
        ldr     r1, =PROCESS
        svc     0x38
        mov     r8, r1                  @ the limit's handle, kept
        mov     r1, #0
        report  "GetResourceLimit process"
        sub     sp, sp, #32             @ the names at sp, the values from sp + 8
        mov     r0, #2
        str     r0, [sp]
        mov     r0, #10
        str     r0, [sp, #4]
        add     r0, sp, #8
        mov     r1, r8
        mov     r2, sp
        mov     r3, #1
        svc     0x39
        ldr     r1, [sp, #8]
        ldr     r2, [sp, #12]
        report  "GetResourceLimitLimitValues 2"
        add     r0, sp, #8
        mov     r1, r8
        add     r2, sp, #4
        mov     r3, #1
        svc     0x39
        mov     r1, #0
        mov     r2, #0
        report  "GetResourceLimitLimitValues 10"
        add     r0, sp, #8
        mov     r1, r11
        mov     r2, sp
        mov     r3, #1
        svc     0x39
        mov     r1, #0
        mov     r2, #0
        report  "GetResourceLimitLimitValues event"
        add     sp, sp, #32
        mov     r0, r8
        svc     0x23

        mov     r0, #3                  @ USERBREAK_LOAD_RO: a debugger told of a CRO, none attached
        mov     r1, #0
        mov     r2, #0
        svc     0x3C
        report  "Break 3"
        mov     r0, #0x00100000
        mvn     r1, #0
        svc     0x3D
        report  "OutputDebugString length -1"
        mov     r0, #0x04000000         @ nothing is mapped there
        mov     r1, #4
        svc     0x3D
        report  "OutputDebugString unmapped"

        @ code written at run time, as a JIT's: a heap page made executable, a function written in it and
        @ called, then written again and called after each instruction cache call
        mov     r0, #3                  @ COMMIT, read and write
        ldr     r1, =0x08000000
        mov     r2, #0
        mov     r3, #0x1000
        mov     r4, #3
        svc     0x01
        mov     r0, #6                  @ PROTECT, read, write and execute
        ldr     r1, =0x08000000
        mov     r2, #0
        mov     r3, #0x1000
        mov     r4, #7
        svc     0x01
        ldr     r5, =0x08000000
        ldr     r0, =0xE3A00001         @ mov r0, #1
        str     r0, [r5]
        ldr     r0, =0xE12FFF1E         @ bx lr
        str     r0, [r5, #4]
        mov     r6, #4                  @ called four times, so that a translation would be made and kept
1:      mov     lr, pc
        mov     pc, r5
        subs    r6, r6, #1
        bne     1b
        mov     r1, #0
        mov     r2, #0
        report  "code written at run time"
        ldr     r0, =0xE3A00002         @ mov r0, #2
        str     r0, [r5]
        mov     r0, r5
        mov     r1, #8
        svc     0x93
        mov     r6, #4
1:      mov     lr, pc
        mov     pc, r5
        subs    r6, r6, #1
        bne     1b
        mov     r1, #0
        mov     r2, #0
        report  "written again, InvalidateInstructionCacheRange"
        ldr     r0, =0xE3A00003         @ mov r0, #3
        str     r0, [r5]
        svc     0x94
        mov     r6, #4
1:      mov     lr, pc
        mov     pc, r5
        subs    r6, r6, #1
        bne     1b
        mov     r1, #0
        mov     r2, #0
        report  "written again, InvalidateEntireInstructionCache"

        mov     r0, r11
        svc     0x23
        report  "CloseHandle event"
        svc     0x03

        ctr_report_routines svcinfo
        .ltorg
code_end:
        .long   0                       @ the rodata: a word, so the segment has a page
ro_end:
