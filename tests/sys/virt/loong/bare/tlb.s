# tlb.s - paging: the refill by LDDIR and LDPTE, the page fault codes, huge pages, the TLB's instructions, the windows.
# SPDX-License-Identifier: GPL-3.0-or-later
#
# 4 KiB pages, three levels: the page directory (PGDL) with bits 38:30, a middle one with 29:21, the table with 20:12.
        .include "rt.inc"

.equ V, 1
.equ D, 2
.equ P3, 0xc
.equ G, 0x40
.equ PR, 0x80
.equ W, 0x100

# the entry PTE of page N in the table TAB
.macro PTE tab, n, bits
        la.local $t0, \tab
        la.local $t1, frame
        bstrpick.d $t1, $t1, 47, 0
        li.d    $t2, \bits
        add.d   $t1, $t1, $t2
        st.d    $t1, $t0, \n * 8
.endm

# the last exception was a refill?
.macro REFILLS name
        la.local $t0, refills
        ld.d    $s0, $t0, 0
        st.d    $zero, $t0, 0
        SHOW    "\name: refills", $s0
.endm

main:   move    $s8, $ra
        # the tree
        la.local $t0, dir
        la.local $t1, mid
        bstrpick.d $t1, $t1, 47, 0
        st.d    $t1, $t0, 0
        la.local $t0, mid
        la.local $t1, tab
        bstrpick.d $t1, $t1, 47, 0
        st.d    $t1, $t0, 0
        # 2 MiB at 200000h: a huge page, V D, global (bit 12), at its own address
        li.w    $t1, 0x200000 | V | D | G | 0x1000
        st.d    $t1, $t0, 8
        PTE     tab, 0, V | D | P3
        PTE     tab, 1, 0x1000 + V | D
        PTE     tab, 2, 0x2000 + V                              # clean
        PTE     tab, 3, 0x3000 + V | D + (1 << 61)              # not readable
        PTE     tab, 4, 0x3000 + V | D + (1 << 62)              # not executable
        PTE     tab, 6, 0x2000 + V | D | P3 + (1 << 63)         # RPLV: PLV3 alone
        PTE     tab, 7, V | D | P3
        la.local $t0, dir
        bstrpick.d $t0, $t0, 47, 0
        csrwr   $t0, PGDL
        csrwr   $zero, PGDH
        li.d    $t0, 12 | (9 << 5) | (21 << 10) | (9 << 15) | (30 << 20) | (9 << 25)
        csrwr   $t0, PWCL
        csrwr   $zero, PWCH
        li.w    $t0, 12
        csrwr   $t0, STLBPS
        la.local $t0, refill
        bstrpick.d $t0, $t0, 47, 0
        csrwr   $t0, TLBRENTRY
        invtlb  0, $zero, $zero
        li.w    $t0, 0x10
        li.w    $t1, 0x18
        csrxchg $t0, $t1, CRMD                                  # PG, not DA
        csrrd   $s0, CRMD
        SHOW    "crmd", $s0

        la.local $s7, frame
        li.d    $t0, 0x1234567890abcdef
        st.d    $t0, $s7, 16
        ld.d    $s0, $zero, 16
        SHOW    "ld.d of page 0", $s0
        REFILLS "page 0"
        li.w    $s1, 0x1000
        st.d    $s1, $s1, 0                                     # the other half of the same entry
        REFILLS "page 1"
        ld.d    $s0, $s7, 0
        lu12i.w $t0, 1
        ldx.d   $s0, $s7, $t0
        SHOW    "page 1's frame", $s0
        li.w    $s1, 0x2000
        ld.d    $s0, $s1, 0
        st.d    $s1, $s1, 8
        TRAPS   "store to a clean page"
        li.w    $s1, 0x3000
        li.w    $s0, 0x55
        ld.d    $s0, $s1, 8
        SHOW    "ld.d leaves", $s0
        TRAPS   "load of a page not readable"
        li.w    $s1, 0x4000
        jirl    $ra, $s1, 0
        TRAPS   "fetch of a page not executable"
        li.w    $s1, 0x5000
        ld.d    $s0, $s1, 8
        TRAPS   "load of no page"
        st.d    $s0, $s1, 24
        TRAPS   "store to no page"
        jirl    $ra, $s1, 0
        TRAPS   "fetch of no page"
        li.w    $s1, 0x6000
        ld.d    $s0, $s1, 0
        TRAPS   "PLV0 at a page of PLV3 alone"
        # across pages: 1 and 2 (clean), and into 5 (no page)
        li.w    $s1, 0x1ffc
        li.d    $s2, 0x1122334455667788
        st.d    $s2, $s1, 0
        TRAPS   "store into the clean page"
        ld.d    $s0, $s1, 0
        SHOW    "and nothing stored", $s0
        li.w    $s1, 0x4ffd
        ld.d    $s0, $s1, 0
        TRAPS   "load into no page"
        # the huge page: the program itself
        la.local $s1, word
        bstrpick.d $s1, $s1, 47, 0
        ld.d    $s0, $s1, 0
        SHOW    "through the huge page", $s0
        TRAPS   "huge page"
        # not canonical
        li.d    $s1, 0x0001000000000000
        ld.d    $s0, $s1, 0
        TRAPS   "bit 48 alone"
        li.d    $s1, 0xffff800000000000
        ld.d    $s0, $s1, 0
        TRAPS   "the high half: no directory"
        la.local $t0, refills
        st.d    $zero, $t0, 0

        # TLBSRCH, TLBRD, TLBWR, INVTLB
        li.w    $t0, 0x1000
        csrwr   $t0, TLBEHI
        tlbsrch
        csrrd   $s0, TLBIDX
        srli.d  $s0, $s0, 31
        SHOW    "tlbsrch: NE", $s0
        tlbrd
        csrrd   $s0, TLBEHI
        SHOW    "tlbrd: EHI", $s0
        csrrd   $s0, TLBELO0
        SHOW    "tlbrd: ELO0", $s0
        csrrd   $s0, TLBELO1
        SHOW    "tlbrd: ELO1", $s0
        csrrd   $s0, TLBIDX
        li.d    $t0, 0xbf000000
        and     $s0, $s0, $t0
        SHOW    "tlbrd: PS", $s0
        # page 1 clean, by TLBWR
        csrrd   $s0, TLBELO1
        li.w    $t0, 2
        andn    $t1, $s0, $t0
        csrwr   $t1, TLBELO1
        tlbwr
        li.w    $s1, 0x1000
        st.d    $s1, $s1, 0
        TRAPS   "page 1 clean by tlbwr"
        # another ASID does not see it
        li.w    $t0, 5
        csrwr   $t0, ASID
        ld.d    $s0, $s1, 0
        REFILLS "ASID 5"
        csrwr   $zero, ASID
        ld.d    $s0, $s1, 0
        REFILLS "ASID 0"
        li.w    $t0, 5
        invtlb  4, $t0, $zero
        ld.d    $s0, $s1, 0
        REFILLS "after INVTLB 4 of ASID 5"
        invtlb  5, $zero, $s1
        ld.d    $s0, $s1, 0
        REFILLS "after INVTLB 5"
        invtlb  2, $zero, $zero
        ld.d    $s0, $s1, 0
        REFILLS "after INVTLB 2"
        la.local $s2, word
        bstrpick.d $s2, $s2, 47, 0
        ld.d    $s0, $s2, 0
        REFILLS "the huge page, global"
        invtlb  7, $zero, $zero
        TRAPS   "INVTLB 7"
        invtlb  0, $zero, $zero
        tlbsrch
        csrrd   $s0, TLBIDX
        srli.d  $s0, $s0, 31
        SHOW    "tlbsrch after INVTLB 0", $s0

        # at PLV3: its page, and one of PLV0's; the code is in a window of PLV0 and PLV3
        li.d    $t0, 0x8000000000000019
        csrwr   $t0, DMW1
        li.w    $t0, 3
        csrwr   $t0, PRMD
        la.local $t0, 1f
        bstrpick.d $t0, $t0, 47, 0
        li.d    $t1, 0x8000000000000000
        or      $t0, $t0, $t1
        csrwr   $t0, ERA
        ertn
1:      ld.d    $s2, $zero, 16
        li.w    $s0, 0x55
        li.w    $s1, 0x1000
        ld.d    $s0, $s1, 0
        syscall 0x77
        la.local $t0, 2f
        bstrpick.d $t0, $t0, 47, 0
        li.d    $t1, WIN
        or      $t0, $t0, $t1
        jr      $t0
2:      SHOW    "PLV3 reads", $s2
        SHOW    "and not", $s0
        TRAPS   "PLV3"
        TRAPS   "end"
        # paging off again
        li.w    $t0, 0x08
        li.w    $t1, 0x18
        csrxchg $t0, $t1, CRMD
        jr      $s8

        # the refill: at a physical address, no paging
        .align  12
refill: csrwr   $t0, TLBRSAVE
        csrrd   $t0, PGD
        lddir   $t0, $t0, 2
        lddir   $t0, $t0, 1
        ldpte   $t0, 0
        ldpte   $t0, 1
        tlbfill
        pcaddi  $t0, 0
        csrwr   $t1, 0x34
        la.local $t0, refills
        ld.d    $t1, $t0, 0
        addi.d  $t1, $t1, 1
        st.d    $t1, $t0, 0
        csrrd   $t1, 0x34
        csrrd   $t0, TLBRSAVE
        ertn

        .data
        .align  12
dir:    .space  4096
mid:    .space  4096
tab:    .space  4096
frame:  .space  16384
word:   .dword  0x0123456789abcdef
refills: .dword 0
        .text
