# llbctl.s - LLBCTL: ROLLB, KLO, WCLLB ([LAREF] Vol. 1, 7.4.17).
# SPDX-License-Identifier: GPL-3.0-or-later
#
# [QEMU] prints other values: its ROLLB reads 0, and KLO neither keeps the bit nor clears itself.
        .include "rt.inc"

.macro BIT name
        csrrd   $s0, LLBCTL
        andi    $s0, $s0, 5
        SHOW    "\name: llbctl", $s0
.endm

main:   move    $s8, $ra
        la.local $s1, data
        BIT     "reset"
        ll.w    $s2, $s1, 0
        BIT     "ll.w"
        li.w    $s3, 7
        sc.w    $s3, $s1, 0
        SHOW    "sc.w", $s3
        BIT     "sc.w"
        li.w    $s3, 8
        sc.w    $s3, $s1, 0
        SHOW    "sc.w again", $s3
        ld.w    $s0, $s1, 0
        SHOW    "the word", $s0
        # an exception's return clears the bit, unless KLO keeps it once
        ll.d    $s2, $s1, 0
        syscall 1
        BIT     "after ertn"
        li.w    $s3, 9
        sc.d    $s3, $s1, 0
        SHOW    "sc.d after ertn", $s3
        ll.d    $s2, $s1, 0
        li.w    $t0, 4
        csrwr   $t0, LLBCTL
        syscall 1
        BIT     "after ertn with KLO"
        li.w    $s3, 10
        sc.d    $s3, $s1, 0
        SHOW    "sc.d after it", $s3
        # WCLLB
        ll.d    $s2, $s1, 0
        li.w    $t0, 2
        csrwr   $t0, LLBCTL
        BIT     "after WCLLB"
        TRAPS   "end"
        jr      $s8

        .data
        .align  4
data:   .dword  0x1111111122222222, 0
        .text
