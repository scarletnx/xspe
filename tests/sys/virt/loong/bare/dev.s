# dev.s - the board's devices as a program reads them: what the board gives a kernel, PCI, fw_cfg, the PIC, the UART.
# SPDX-License-Identifier: GPL-3.0-or-later
        .include "rt.inc"

.macro RD32 name, a
        li.d    $t0, WIN | \a
        ld.wu   $s0, $t0, 0
        SHOW    "\name", $s0
.endm
.macro RD64 name, a
        li.d    $t0, WIN | \a
        ld.d    $s0, $t0, 0
        SHOW    "\name", $s0
.endm
.macro WR32 a, v
        li.d    $t0, WIN | \a
        li.w    $t1, \v
        st.w    $t1, $t0, 0
.endm
.macro WR64 a, v
        li.d    $t0, WIN | \a
        li.d    $t1, \v
        st.d    $t1, $t0, 0
.endm
.macro SELECT key
        li.d    $t0, WIN | 0x1e020008
        li.w    $t1, ((\key & 255) << 8) | (\key >> 8)
        st.h    $t1, $t0, 0
.endm

main:   move    $s8, $ra
        SHOW    "a0", $s5
        SHOW    "a1", $s6
        RD32    "the devicetree's magic", 0x100000
        ld.d    $s0, $s7, 0                                     # its place is not the same in every QEMU
        SHOW    "the system table's signature", $s0
        # PCI: the host bridge, an empty slot
        RD32    "0:0.0 vendor, device", 0x20000000
        RD32    "0:0.0 command, status", 0x20000004
        RD32    "0:0.0 class", 0x20000008
        RD32    "0:0.0 header", 0x2000000c
        RD32    "0:0.0 bar 0", 0x20000010
        RD32    "0:0.0 subsystem", 0x2000002c
        RD32    "0:0.0 interrupt", 0x2000003c
        RD32    "0:5.0", 0x20028000
        RD32    "bus 1", 0x20100000
        RD32    "pci memory", 0x40000000
        RD32    "pci i/o", 0x18004000
        TRAPS   "pci"
        # fw_cfg: the signature, the interface, RAM's size, the CPUs, the DMA register
        SELECT  0
        RD32    "fw_cfg 0", 0x1e020000
        SELECT  1
        RD32    "fw_cfg 1", 0x1e020000
        SELECT  3
        RD64    "fw_cfg 3, RAM", 0x1e020000
        SELECT  5
        li.d    $t0, WIN | 0x1e020000
        ld.hu   $s0, $t0, 0
        SHOW    "fw_cfg 5, CPUs", $s0
        ld.bu   $s0, $t0, 0
        SHOW    "fw_cfg after the end", $s0
        RD64    "fw_cfg dma", 0x1e020010
        # a DMA: select item 0, read 4 bytes
        la.local $s1, dma
        bstrpick.d $t1, $s1, 47, 0
        la.local $t0, room
        bstrpick.d $t0, $t0, 47, 0
        revb.d  $t0, $t0
        st.d    $t0, $s1, 8
        revb.d  $t1, $t1
        li.d    $t0, WIN | 0x1e020010
        st.d    $t1, $t0, 0
        ld.wu   $s0, $s1, 0
        SHOW    "dma control after", $s0
        la.local $t0, room
        ld.d    $s0, $t0, 0
        SHOW    "dma data", $s0
        TRAPS   "fw_cfg"
        # the PCH-PIC
        RD64    "pic id", 0x10000000
        RD64    "pic mask", 0x10000020
        RD64    "pic htmsi_en", 0x10000040
        RD64    "pic edge", 0x10000060
        RD64    "pic polarity", 0x100003e0
        RD64    "pic vectors 0-7", 0x10000200
        WR64    0x10000020, 0x5555555500000000
        RD64    "pic mask after", 0x10000020
        WR32    0x10000024, 0x77777777
        RD64    "pic mask, high word", 0x10000020
        WR64    0x10000060, 0x40
        RD32    "pic edge after", 0x10000060
        WR64    0x10000060, 0
        WR64    0x10000020, -1
        TRAPS   "pic"
        # the EIOINTC's registers keep what is written
        .irp a, 0x14a0, 0x14c0, 0x1580, 0x1600, 0x1680, 0x1800, 0x1c00
        li.w    $t0, \a
        li.w    $t1, 0x01020304
        iocsrwr.w $t1, $t0
        iocsrrd.w $s0, $t0
        SHOW    "eiointc \a", $s0
        li.w    $t0, \a
        iocsrwr.w $zero, $t0
        .endr
        # the IPI's mail boxes, by MAIL_SEND with byte masks
        li.w    $t0, 0x1048
        li.d    $t1, 0xcafef00d80000000
        iocsrwr.d $t1, $t0
        li.d    $t1, 0x112233448000000c | (3 << 27)
        iocsrwr.d $t1, $t0
        li.w    $t0, 0x1020
        iocsrrd.d $s0, $t0
        SHOW    "mail 0", $s0
        li.w    $t0, 0x1028
        iocsrrd.d $s0, $t0
        SHOW    "mail 1", $s0
        TRAPS   "iocsr"
        # the UART's scratch, line control and divisor
        li.d    $s1, UART
        li.w    $t0, 0x5a
        st.b    $t0, $s1, 7
        ld.bu   $s0, $s1, 7
        SHOW    "uart scr", $s0
        ld.bu   $s0, $s1, 3
        SHOW    "uart lcr", $s0
        ld.bu   $s0, $s1, 6
        SHOW    "uart msr", $s0
        ld.bu   $s0, $s1, 5
        SHOW    "uart lsr", $s0
        ld.bu   $s0, $s1, 2
        SHOW    "uart iir", $s0
        li.d    $s1, UART + 0x100
        ld.bu   $s0, $s1, 5
        SHOW    "uart 1 lsr", $s0
        TRAPS   "uart"
        # the flash
        RD32    "flash 1", 0x1d000000
        TRAPS   "flash"
        # the RTC: its counter off, a day written
        RD32    "rtc control", 0x100d0140
        RD32    "rtc counter", 0x100d0168
        WR32    0x100d0140, 0x900
        WR32    0x100d0128, 126                                 # TOY_WRITE1: 2026
        WR32    0x100d0124, (2 << 26) | (3 << 21) | (4 << 16) | (5 << 10)
        RD32    "rtc year", 0x100d0130
        li.d    $t0, WIN | 0x100d012c
        ld.wu   $s0, $t0, 0
        srli.d  $s0, $s0, 10
        SHOW    "rtc month, day, hour, minute", $s0
        TRAPS   "end"
        jr      $s8

        .data
        .align  4
dma:    .word   0x0a000000, 0x04000000, 0, 0
room:   .dword  0
        .text
