# virtio.s - a PCI function driven as a program does it: virtio-rng in slot 2, its interrupt by MSI-X and by INTA#.
# SPDX-License-Identifier: GPL-3.0-or-later
#
# QEMU needs -device virtio-rng-pci,addr=2,disable-legacy=on (run.sh). Offsets: [VIRTIO12] 4.1.4.3 (the common
# configuration), 4.1.4.5 (ISR) and 2.7 (the split queue); [QEMU] puts the structures at 0, 1000h and 3000h of BAR 4.
        .include "rt.inc"

.equ CFG, WIN | 0x20010000
.equ BAR1, 0x40000000
.equ BAR4, 0x40010000
.equ COMMON, WIN | BAR4

.macro PHYS r, sym
        la.local \r, \sym
        bstrpick.d \r, \r, 47, 0
.endm

# one request: 32 bytes to buffer; \n is the index after it
.macro REQUEST n
        la.local $t0, avail
        li.w    $t1, \n
        st.h    $t1, $t0, 2
        dbar    0
        li.d    $t0, COMMON + 0x3000
        st.h    $zero, $t0, 0
        la.local $s1, used
1:      ld.hu   $s0, $s1, 2
        li.w    $t0, \n
        bne     $s0, $t0, 1b
        ld.wu   $s0, $s1, 4 + 8 * (\n - 1) + 4
        SHOW    "request \n: bytes", $s0
.endm

main:   move    $s8, $ra
        li.d    $s2, CFG
        ld.wu   $s0, $s2, 0
        SHOW    "id", $s0
        li.d    $t0, -1
        st.w    $t0, $s2, 0x14
        ld.wu   $s0, $s2, 0x14
        SHOW    "bar 1 size", $s0
        st.w    $t0, $s2, 0x20
        ld.wu   $s0, $s2, 0x20
        bstrins.d $s0, $zero, 3, 3                              # QEMU says prefetchable, src/dev/bus/virtio does not
        SHOW    "bar 4 size", $s0
        li.d    $t0, BAR1
        st.w    $t0, $s2, 0x14
        li.d    $t0, BAR4
        st.w    $t0, $s2, 0x20
        st.w    $zero, $s2, 0x24
        li.w    $t0, 6
        st.h    $t0, $s2, 4
        # the features' high word: VERSION_1 alone
        li.d    $s3, COMMON
        st.b    $zero, $s3, 0x14
        li.w    $t0, 1
        st.b    $t0, $s3, 0x14
        li.w    $t0, 3
        st.b    $t0, $s3, 0x14
        li.w    $t0, 1
        st.w    $t0, $s3, 0
        ld.wu   $s0, $s3, 4
        andi    $s0, $s0, 1
        SHOW    "VERSION_1", $s0
        li.w    $t0, 1
        st.w    $t0, $s3, 8
        st.w    $t0, $s3, 0xc
        st.w    $zero, $s3, 8
        st.w    $zero, $s3, 0xc
        li.w    $t0, 11
        st.b    $t0, $s3, 0x14
        ld.bu   $s0, $s3, 0x14
        SHOW    "status", $s0
        ld.hu   $s0, $s3, 0x12
        SHOW    "queues", $s0
        # MSI-X: the capability, entry 0 = vector 41, on
        ld.bu   $s4, $s2, 0x34
1:      add.d   $s4, $s4, $s2
        ld.bu   $t0, $s4, 0
        li.w    $t1, 0x11
        beq     $t0, $t1, 2f
        ld.bu   $s4, $s4, 1
        b       1b
2:      li.d    $t0, WIN | BAR1
        li.w    $t1, 0x2ff00000
        st.w    $t1, $t0, 0
        st.w    $zero, $t0, 4
        li.w    $t1, 41
        st.w    $t1, $t0, 8
        st.w    $zero, $t0, 12
        ld.hu   $t0, $s4, 2
        li.w    $t1, 0x8000
        or      $t0, $t0, $t1
        st.h    $t0, $s4, 2
        # queue 0
        st.h    $zero, $s3, 0x16
        li.w    $t0, 8
        st.h    $t0, $s3, 0x18
        st.h    $zero, $s3, 0x1a
        ld.hu   $s0, $s3, 0x1a
        SHOW    "queue 0's vector", $s0
        PHYS    $t0, desc
        st.d    $t0, $s3, 0x20
        PHYS    $t0, avail
        st.d    $t0, $s3, 0x28
        PHYS    $t0, used
        st.d    $t0, $s3, 0x30
        li.w    $t0, 1
        st.h    $t0, $s3, 0x1c
        li.w    $t0, 15
        st.b    $t0, $s3, 0x14
        la.local $t0, desc
        PHYS    $t1, buffer
        st.d    $t1, $t0, 0
        li.w    $t1, 32
        st.w    $t1, $t0, 8
        li.w    $t1, 2                                          # the device writes
        st.w    $t1, $t0, 12
        li.w    $t0, 0x1604
        li.w    $t1, 0x200
        iocsrwr.w $t1, $t0
        REQUEST 1
        TEXT    "vector 41"
        li.w    $t0, 0x1804
        iocsrrd.w $s0, $t0
        SHOW    "  in service", $s0
        li.w    $t0, 0x1804
        li.w    $t1, 0x200
        iocsrwr.w $t1, $t0
        # INTA#: slot 2 is the PCH-PIC's input 18
        ld.hu   $t0, $s4, 2
        li.w    $t1, 0x8000
        andn    $t0, $t0, $t1
        st.h    $t0, $s4, 2
        li.d    $s5, WIN | 0x10000000
        li.w    $t0, 18
        st.b    $t0, $s5, 0x212
        li.d    $t0, ~(1 << 18)
        st.d    $t0, $s5, 0x20
        REQUEST 2
        TEXT    "INTA#"
        ld.d    $s0, $s5, 0x3a0
        SHOW    "  the PIC in service", $s0
        li.d    $t0, COMMON + 0x1000
        ld.bu   $s0, $t0, 0
        SHOW    "  ISR", $s0
        TEXT    "read"
        ld.d    $s0, $s5, 0x3a0
        SHOW    "  the PIC after", $s0
        li.d    $t0, -1
        st.d    $t0, $s5, 0x20
        st.b    $zero, $s3, 0x14
        ld.bu   $s0, $s3, 0x14
        SHOW    "status after a reset", $s0
        TRAPS   "end"
        jr      $s8

        .data
        .align  12
desc:   .space  128
avail:  .space  32
        .align  6
used:   .space  128
buffer: .space  64
        .text
