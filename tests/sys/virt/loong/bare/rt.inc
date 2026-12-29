# rt.inc - the start, the console, the exception handler and the end of a bare-metal LoongArch program.
# SPDX-License-Identifier: GPL-3.0-or-later
#
# A program is one source that includes this and defines "main". It runs on [QEMU]'s virt board and on the kit of
# src/sys/virt/loong (build.sh, README.md). It keeps its state in $s0-$s8; SHOW and TEXT change $a and $t registers.
#
#   SHOW "name", $r          prints "name 0123456789ABCDEF"
#   TEXT "words"             prints a line
#   TRAPS "name"             prints how many exceptions the handler took since the last TRAPS, and of the last one ESTAT,
#                            PRMD, ERA, BADV and BADI
#
# The program runs in the direct map window 9000000000000000h (DMW0, PLV0), whose addresses are also good before paging
# is on. The handler returns after the instruction; to $ra when the fetch itself failed; to the same instruction after
# an interrupt, with every interrupt off in ECFG. "syscall 0x77" returns at PLV0. The power goes off through the GED, as
# [QEMU] tests/tcg/loongarch64/system/boot.S does it.

.equ CRMD, 0x0
.equ PRMD, 0x1
.equ EUEN, 0x2
.equ ECFG, 0x4
.equ ESTAT, 0x5
.equ ERA, 0x6
.equ BADV, 0x7
.equ BADI, 0x8
.equ EENTRY, 0xc
.equ TLBIDX, 0x10
.equ TLBEHI, 0x11
.equ TLBELO0, 0x12
.equ TLBELO1, 0x13
.equ ASID, 0x18
.equ PGDL, 0x19
.equ PGDH, 0x1a
.equ PGD, 0x1b
.equ PWCL, 0x1c
.equ PWCH, 0x1d
.equ STLBPS, 0x1e
.equ SAVE0, 0x30
.equ TCFG, 0x41
.equ TVAL, 0x42
.equ TICLR, 0x44
.equ LLBCTL, 0x60
.equ TLBRENTRY, 0x88
.equ TLBRBADV, 0x89
.equ TLBRERA, 0x8a
.equ TLBRSAVE, 0x8b
.equ TLBRELO0, 0x8c
.equ TLBRELO1, 0x8d
.equ TLBREHI, 0x8e
.equ DMW0, 0x180
.equ DMW1, 0x181
.equ WIN, 0x9000000000000000
.equ UART, 0x900000001fe001e0

.macro TEXT words
        la.local $a0, 9001f
        bl      puts
        .section .rodata
9001:   .asciz  "\words\n"
        .text
.endm

.macro SHOW name, reg
        move    $a1, \reg
        la.local $a0, 9001f
        bl      show
        .section .rodata
9001:   .asciz  "\name "
        .text
.endm

.macro TRAPS name
        la.local $a0, 9001f
        bl      traps
        .section .rodata
9001:   .asciz  "\name"
        .text
.endm

        .text
        .globl  _start
_start:
        move    $s5, $a0                        # what the board gives: main finds it there
        move    $s6, $a1
        move    $s7, $a2
        li.d    $t0, WIN | 0x11
        csrwr   $t0, DMW0
        li.d    $t1, WIN
        la.local $t0, 1f
        or      $t0, $t0, $t1
        jr      $t0
1:      la.local $sp, stack_end
        la.local $t0, handler
        csrwr   $t0, EENTRY
        bl      main
        TEXT    "end"
power_off:
        li.d    $t0, WIN | 0x100e001c
        li.w    $t1, 0x34
        st.b    $t1, $t0, 0
1:      idle    0
        b       1b

putc:   li.d    $t0, UART
1:      ld.bu   $t1, $t0, 5
        andi    $t1, $t1, 0x20
        beqz    $t1, 1b
        st.b    $a0, $t0, 0
        ret

puts:   move    $t3, $ra
        move    $t2, $a0
1:      ld.bu   $a0, $t2, 0
        addi.d  $t2, $t2, 1
        beqz    $a0, 2f
        bl      putc
        b       1b
2:      jr      $t3

# the string at $a0, $a1 in 16 digits, a line feed
show:   move    $t6, $ra
        move    $t7, $a1
        bl      puts
        li.w    $t4, 60
1:      srl.d   $a0, $t7, $t4
        andi    $a0, $a0, 15
        sltui   $t5, $a0, 10
        addi.d  $a0, $a0, 0x37
        beqz    $t5, 2f
        addi.d  $a0, $a0, -7
2:      bl      putc
        addi.d  $t4, $t4, -4
        bge     $t4, $zero, 1b
        li.w    $a0, 10
        bl      putc
        jr      $t6

traps:  addi.d  $sp, $sp, -16
        st.d    $ra, $sp, 0
        st.d    $s0, $sp, 8
        la.local $s0, trap_n
        bl      puts
        ld.d    $a1, $s0, 0
        la.local $a0, 3f
        bl      show
        ld.d    $t0, $s0, 0
        beqz    $t0, 1f
        ld.d    $t0, $s0, 8
        SHOW    "  estat", $t0
        ld.d    $t0, $s0, 16
        SHOW    "  prmd ", $t0
        ld.d    $t0, $s0, 24
        SHOW    "  era  ", $t0
        ld.d    $t0, $s0, 32
        SHOW    "  badv ", $t0
        ld.d    $t0, $s0, 40
        SHOW    "  badi ", $t0
        st.d    $zero, $s0, 0
1:      ld.d    $ra, $sp, 0
        ld.d    $s0, $sp, 8
        addi.d  $sp, $sp, 16
        ret
        .section .rodata
3:      .asciz  ": traps "
        .text

        .align  12
handler:
        csrwr   $t0, 0x31
        csrwr   $t1, 0x32
        csrwr   $t2, 0x33
        la.local $t0, trap_n
        ld.d    $t1, $t0, 0
        addi.d  $t1, $t1, 1
        st.d    $t1, $t0, 0
        csrrd   $t1, PRMD
        st.d    $t1, $t0, 16
        csrrd   $t2, ERA
        st.d    $t2, $t0, 24
        csrrd   $t1, BADV
        st.d    $t1, $t0, 32
        csrrd   $t1, BADI
        st.d    $t1, $t0, 40
        csrrd   $t1, ESTAT
        st.d    $t1, $t0, 8
        bstrpick.d $t1, $t1, 21, 16
        beqz    $t1, 5f                         # an interrupt
        sltui   $t1, $t1, 9
        beqz    $t1, 1f
        andi    $t1, $t2, 3
        bnez    $t1, 2f
        csrrd   $t1, BADV
        bne     $t1, $t2, 1f
2:      csrwr   $ra, ERA                        # the fetch: back to the caller
        csrrd   $ra, ERA
        b       3f
1:      addi.d  $t2, $t2, 4
        csrwr   $t2, ERA
        ld.d    $t1, $t0, 40
        li.w    $t2, 0x002b0077
        bne     $t1, $t2, 3f
        li.w    $t1, 3
        csrxchg $zero, $t1, PRMD
3:      csrrd   $t0, 0x31
        csrrd   $t1, 0x32
        csrrd   $t2, 0x33
        ertn
5:      csrwr   $t1, ECFG                       # $t1 is 0
        b       3b

        .data
        .align  4
trap_n: .dword  0, 0, 0, 0, 0, 0
        .bss
        .align  4
stack:  .space  16384
stack_end:
        .text
