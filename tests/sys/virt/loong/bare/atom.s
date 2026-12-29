# atom.s - LL and SC, what ends a reservation, the atomics.
# SPDX-License-Identifier: GPL-3.0-or-later
        .include "rt.inc"

main:   move    $s8, $ra
        la.local $s1, data
        ll.w    $s2, $s1, 0
        li.w    $s3, 7
        sc.w    $s3, $s1, 0
        SHOW    "sc.w", $s3
        li.w    $s3, 8
        sc.w    $s3, $s1, 0
        SHOW    "sc.w again", $s3
        ld.w    $s0, $s1, 0
        SHOW    "the word", $s0
        # an exception's return clears the bit
        ll.d    $s2, $s1, 0
        syscall 1
        li.w    $s3, 9
        sc.d    $s3, $s1, 0
        SHOW    "sc.d after ertn", $s3
        # the atomics
        li.d    $t0, 0x7ffffffffffffffe
        st.d    $t0, $s1, 0
        li.w    $s2, 5
        amadd.d $s0, $s2, $s1
        SHOW    "amadd.d", $s0
        ld.d    $s0, $s1, 0
        SHOW    "  memory", $s0
        ammax.du $s0, $s2, $s1
        SHOW    "ammax.du", $s0
        ammin.w $s0, $s2, $s1
        SHOW    "ammin.w", $s0
        ld.d    $s0, $s1, 0
        SHOW    "  memory", $s0
        amswap_db.w $s0, $s2, $s1
        SHOW    "amswap_db.w", $s0
        ld.d    $s0, $s1, 0
        SHOW    "  memory", $s0
        # the LA664's: undefined in the LA464
        amcas.w $s0, $s2, $s1
        amadd.b $s0, $s2, $s1
        frecipe.s $f0, $f1
        TRAPS   "end"
        jr      $s8

        .data
        .align  4
data:   .dword  0x1111111122222222, 0
        .text
