# align.s - LL, SC and the atomics at an address that is not aligned: ALE, and nothing changes ([LAREF] Vol. 1, 2.2.7);
# then a fetch of one: ADEF.
# SPDX-License-Identifier: GPL-3.0-or-later
#
# QEMU 11.1.2 ends with a segmentation fault at the first of them (on FreeBSD 15.2, amd64).
        .include "rt.inc"

main:   move    $s8, $ra
        li.w    $s0, 0x55
        la.local $s1, data
        addi.d  $s2, $s1, 2
        ll.w    $s0, $s2, 0
        SHOW    "ll.w leaves", $s0
        TRAPS   "ll.w"
        ll.d    $s0, $s1, 4
        TRAPS   "ll.d"
        ll.d    $s2, $s1, 0
        sc.d    $s0, $s1, 4
        SHOW    "sc.d leaves", $s0
        TRAPS   "sc.d"
        li.w    $s2, 1
        addi.d  $s3, $s1, 2
        amadd.w $s0, $s2, $s3
        TRAPS   "amadd.w"
        ld.d    $s0, $s1, 0
        SHOW    "the memory", $s0
        addi.d  $s2, $s1, 2
        jirl    $ra, $s2, 0
        TRAPS   "fetch, misaligned"
        TRAPS   "end"
        jr      $s8

        .data
        .align  4
data:   .dword  0x1111111122222222, 0
        .text
