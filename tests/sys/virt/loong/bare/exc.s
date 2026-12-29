# exc.s - each exception that needs no paging: its code, ERA, BADV and BADI, and that the instruction changed nothing.
# SPDX-License-Identifier: GPL-3.0-or-later
        .include "rt.inc"

main:   move    $s8, $ra
        li.w    $s0, 0x55
        syscall 5
        TRAPS   "syscall"
        break   7
        TRAPS   "break"
        .word   0
        TRAPS   "undefined"
        # plain accesses need no alignment (align.s: LL, SC and the atomics do)
        la.local $s1, data
        ld.d    $s0, $s1, 3
        SHOW    "ld.d at 3", $s0
        ld.h    $s0, $s1, 7
        SHOW    "ld.h at 7", $s0
        # bounds
        li.w    $s0, 0x55
        li.w    $s2, 1
        asrtle.d $s2, $zero
        TRAPS   "asrtle.d"
        asrtgt.d $zero, $s2
        TRAPS   "asrtgt.d"
        asrtle.d $zero, $s2
        TRAPS   "asrtle.d, true"
        ldgt.d  $s0, $s1, $s1
        SHOW    "ldgt.d leaves", $s0
        TRAPS   "ldgt.d"
        ldle.d  $s0, $s1, $s1
        SHOW    "ldle.d", $s0
        # an address that nothing answers, for data and for a fetch
        li.w    $s0, 0x55
        li.d    $s2, WIN | 0x15000000
        ld.w    $s0, $s2, 0x10
        SHOW    "the hole gives", $s0
        TRAPS   "load of a hole"
        st.w    $s0, $s2, 0x20
        TRAPS   "store to a hole"
        jirl    $ra, $s2, 0
        TRAPS   "fetch of a hole"
        # the units that EUEN has off
        fadd.d  $f0, $f0, $f0
        TRAPS   "FPU off"
        vadd.b  $vr0, $vr0, $vr0
        TRAPS   "LSX off"
        xvadd.b $xr0, $xr0, $xr0
        TRAPS   "LASX off"
        li.w    $t0, 1
        csrwr   $t0, EUEN
        fadd.d  $f0, $f0, $f0
        TRAPS   "FPU on"
        vadd.b  $vr0, $vr0, $vr0
        TRAPS   "LSX off, FPU on"
        fld.d   $f1, $s1, 0
        vld     $vr1, $s1, 0
        TRAPS   "vld"
        # a trapped FP exception: Cause set, Flags and the register as they were
        li.w    $t0, 0x8
        movgr2fcsr $fcsr0, $t0
        li.d    $t0, 0x3ff0000000000000
        movgr2fr.d $f1, $t0
        movgr2fr.d $f2, $zero
        movgr2fr.d $f3, $s1
        fdiv.d  $f3, $f1, $f2
        movfcsr2gr $s0, $fcsr0
        SHOW    "fcsr", $s0
        movfr2gr.d $s0, $f3
        SHOW    "fd kept", $s0
        TRAPS   "fdiv.d by 0"
        fadd.d  $f3, $f1, $f1
        movfcsr2gr $s0, $fcsr0
        SHOW    "fcsr after", $s0
        movgr2fcsr $fcsr0, $zero
        # LSX and LASX on
        li.w    $t0, 7
        csrwr   $t0, EUEN
        vreplgr2vr.d $vr1, $s1
        xvreplgr2vr.w $xr2, $s8
        xvpickve2gr.d $s0, $xr2, 3
        SHOW    "xvreplgr2vr.w", $s0
        TRAPS   "LSX and LASX on"
        # vectors spaced by ECFG.VS: 2^1 instructions, SYS is 11
        li.d    $t0, 0x10000
        csrwr   $t0, ECFG
        la.local $t0, spaced
        csrwr   $t0, EENTRY
        li.w    $s0, 0
        syscall 1
        SHOW    "vector of syscall", $s0
        break   1
        SHOW    "vector of break", $s0
        csrwr   $zero, ECFG
        la.local $t0, handler
        csrwr   $t0, EENTRY
        # PLV3, without paging
        li.w    $t0, 3
        csrwr   $t0, PRMD
        la.local $t0, 1f
        csrwr   $t0, ERA
        ertn
1:      csrrd   $s0, CRMD
        rdtime.d $s2, $s3
        SHOW    "stable counter's ID", $s3
        TRAPS   "csrrd at PLV3"
        idle    0
        TRAPS   "idle at PLV3"
        iocsrrd.w $s0, $zero
        TRAPS   "iocsrrd.w at PLV3"
        tlbflush
        TRAPS   "tlbflush at PLV3"
        cacop   0, $s1, 0
        TRAPS   "cacop 0 at PLV3"
        ld.d    $s0, $s1, 0
        SHOW    "ld.d at PLV3", $s0
        syscall 0x77
        csrrd   $s0, CRMD
        SHOW    "crmd after", $s0
        TRAPS   "back to PLV0"
        # MISC.DRDTL3: the stable counter closed to PLV3
        li.w    $t0, 0x80
        csrwr   $t0, 3
        li.w    $t0, 3
        csrwr   $t0, PRMD
        la.local $t0, 1f
        csrwr   $t0, ERA
        ertn
1:      rdtime.d $zero, $zero
        TRAPS   "rdtime.d with DRDTL3"
        syscall 0x77
        csrwr   $zero, 3
        TRAPS   "end"
        jr      $s8

        # 64 vectors of 2 instructions: the vector's number to $s0, the common end
        .align  12
spaced:
        .set    i, 0
        .rept   64
        ori     $s0, $zero, i
        b       2f
        .set    i, i + 1
        .endr
2:      csrwr   $t0, 0x31
        csrrd   $t0, ERA
        addi.d  $t0, $t0, 4
        csrwr   $t0, ERA
        csrrd   $t0, 0x31
        ertn

        .data
        .align  4
data:   .dword  0x8877665544332211, 0xffeeddccbbaa9988, 0
        .text
