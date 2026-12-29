# csr.s - the CSRs' reset values and which bits a write keeps, CPUCFG, and the chip's IOCSRs.
# SPDX-License-Identifier: GPL-3.0-or-later
        .include "rt.inc"

# what is there, all ones written, and what stays; the old value comes back
.macro BITS name, csr
        csrrd   $s0, \csr
        SHOW    "\name", $s0
        li.d    $t0, -1
        csrwr   $t0, \csr
        csrrd   $s1, \csr
        csrwr   $zero, \csr
        csrrd   $s2, \csr
        csrwr   $s0, \csr
        SHOW    "  ones ", $s1
        SHOW    "  zeros", $s2
.endm
.macro VALUE name, csr
        csrrd   $s0, \csr
        SHOW    "\name", $s0
.endm
.macro WORD n
        li.w    $s1, \n
        cpucfg  $s0, $s1
        SHOW    "cpucfg \n", $s0
.endm
.macro IO a
        li.w    $s1, \a
        iocsrrd.d $s0, $s1
        SHOW    "iocsr \a", $s0
.endm

main:   move    $s8, $ra
        VALUE   "crmd", 0x0
        VALUE   "cpuid", 0x20
        VALUE   "prcfg1", 0x21
        VALUE   "prcfg2", 0x22
        VALUE   "prcfg3", 0x23
        BITS    "prmd", 0x1
        BITS    "euen", 0x2
        BITS    "misc", 0x3
        BITS    "ecfg", 0x4
        BITS    "era", 0x6
        BITS    "badv", 0x7
        BITS    "badi", 0x8
        BITS    "tlbidx", 0x10
        BITS    "tlbehi", 0x11
        BITS    "tlbelo0", 0x12
        BITS    "tlbelo1", 0x13
        BITS    "asid", 0x18
        BITS    "pgdl", 0x19
        BITS    "pgdh", 0x1a
        BITS    "pwcl", 0x1c
        BITS    "stlbps", 0x1e
        BITS    "rvacfg", 0x1f
        BITS    "save7", 0x37
        BITS    "tid", 0x40
        BITS    "cntc", 0x43
        BITS    "tlbrentry", 0x88
        BITS    "tlbrbadv", 0x89
        BITS    "tlbrera", 0x8a
        BITS    "tlbrsave", 0x8b
        BITS    "tlbrelo0", 0x8c
        BITS    "tlbrelo1", 0x8d
        BITS    "tlbrehi", 0x8e
        BITS    "tlbrprmd", 0x8f
        BITS    "merrera", 0x94
        BITS    "merrsave", 0x95
        BITS    "ctag", 0x98
        BITS    "dmw1", 0x181
        BITS    "dmw3", 0x183
        BITS    "estat", 0x5
        VALUE   "a hole", 0x9f
        TRAPS   "so far"
        # PGD by the sign of BADV
        li.d    $t0, 0x1111000
        csrwr   $t0, PGDL
        li.d    $t0, 0x2222000
        csrwr   $t0, PGDH
        csrwr   $zero, BADV
        VALUE   "pgd, low", 0x1b
        li.d    $t0, -4096
        csrwr   $t0, BADV
        VALUE   "pgd, high", 0x1b
        # csrwr and csrxchg give the old value; a masked exchange
        li.d    $s0, 0x1234
        csrwr   $s0, 0x30
        li.d    $s0, 0xffff
        li.d    $s1, 0x0ff0
        csrxchg $s0, $s1, 0x30
        SHOW    "xchg old", $s0
        VALUE   "xchg new", 0x30
        # a write of a read-only CSR
        li.d    $s0, 5
        csrwr   $s0, 0x20
        TRAPS   "csrwr cpuid"
        .irp n, 0, 1, 2, 3, 4, 5, 6, 16, 17, 18, 19, 20, 21
        WORD    \n
        .endr
        .irp a, 0x0, 0x8, 0x10, 0x20, 0x1000, 0x1008, 0x1400, 0x1600, 0x1800, 0x2000
        IO      \a
        .endr
        TRAPS   "end"
        jr      $s8
