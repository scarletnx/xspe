@ SPDX-License-Identifier: GPL-3.0-or-later
@ gba_frame_hash's cartridge (tests/sys/gba/tests.cmake): one instruction starts a DMA of 65536 words in EWRAM, 12 cycles
@ each, 786432 in all: 638 lines, from line 126, where the BIOS's boot ends, past three vertical blanks. The picture is
@ the backdrop alone, red until the DMA is over and blue from there on.
        .syntax unified
        .arm
        .text
start:
        b       main
        .space  0xA0 - (. - start)
        .ascii  "XSPELONGDMA "          @ A0h: the title
        .ascii  "XSPE"                  @ ACh: the game code
        .ascii  "01"                    @ B0h: the maker code
        .byte   0x96, 0, 0
        .space  7
        .byte   0                       @ BCh: the version
        .byte   0x4E                    @ BDh: -(the sum of A0h-BCh) - 19h
        .space  2
main:
        ldr     r10, =0x04000000
        ldr     r9, =0x05000000
        mov     r0, #0x1F
        strh    r0, [r9]                @ the backdrop red
        mov     r0, #0
        strh    r0, [r10]               @ DISPCNT: the forced blank off, no layer
        ldr     r1, =0x02000000
        ldr     r2, =0x02020000
        ldr     r3, =0x84000000         @ at once, words, 0 for 65536 of them
        ldr     r4, =0x040000D4
        stmia   r4, {r1, r2, r3}
        mov     r0, #0x7C00
        strh    r0, [r9]                @ blue
1:      b       1b
