# irq.s - interrupts: the constant timer, the software ones, the IPI, a UART through the PCH-PIC and the EIOINTC, an
# MSI, the RTC's alarm.
# SPDX-License-Identifier: GPL-3.0-or-later
#
# The handler (rt.inc) turns every interrupt off in ECFG and returns.
        .include "rt.inc"

.equ PIC, WIN | 0x10000000
.equ RTC, WIN | 0x100d0100

# the lines \lie taken: ECFG, IE on, IDLE until one came
.macro WAIT name, lie
        li.w    $t0, \lie
        csrwr   $t0, ECFG
        li.w    $t0, 4
        csrxchg $t0, $t0, CRMD
1:      la.local $t0, trap_n
        ld.d    $t0, $t0, 0
        bnez    $t0, 2f
        idle    0
        b       1b
2:      li.w    $t0, 4
        csrxchg $zero, $t0, CRMD
        la.local $t0, trap_n
        ld.d    $s0, $t0, 0
        st.d    $zero, $t0, 0
        SHOW    "\name: interrupts", $s0
        la.local $t0, trap_n
        ld.d    $s0, $t0, 8
        SHOW    "  estat", $s0
        la.local $t0, trap_n
        ld.d    $s0, $t0, 16
        SHOW    "  prmd ", $s0
.endm
.macro PENDING name
        TEXT    ""                              # QEMU gives the core a line's new level after a while
        csrrd   $s0, ESTAT
        bstrpick.d $s0, $s0, 12, 0
        SHOW    "\name: pending", $s0
.endm
.macro IOR name, a
        li.w    $t0, \a
        iocsrrd.w $s0, $t0
        bstrpick.d $s0, $s0, 31, 0
        SHOW    "\name", $s0
.endm
.macro IOW a, v
        li.w    $t0, \a
        li.w    $t1, \v
        iocsrwr.w $t1, $t0
.endm

main:   move    $s8, $ra
        # one shot of the timer: 10000h ticks
        li.w    $t0, 0x10001
        csrwr   $t0, TCFG
        WAIT    "timer", 0x800
        PENDING "timer, not cleared"
        li.w    $t0, 1
        csrwr   $t0, TICLR
        PENDING "timer, cleared"
        # a periodic one, twice
        li.w    $t0, 0x8003
        csrwr   $t0, TCFG
        WAIT    "period 1", 0x800
        li.w    $t0, 1
        csrwr   $t0, TICLR
        WAIT    "period 2", 0x800
        csrwr   $zero, TCFG
        li.w    $t0, 1
        csrwr   $t0, TICLR
        PENDING "timer off"
        # software interrupts: both pending, one enabled
        li.w    $t0, 3
        csrwr   $t0, ESTAT
        WAIT    "swi 1", 0x2
        WAIT    "swi 0 and 1", 0x3
        csrwr   $zero, ESTAT
        PENDING "swi off"

        # an IPI of the core to itself
        IOW     0x1004, 0xffffffff
        IOW     0x1040, 0x80000007
        IOR     "ipi status", 0x1000
        WAIT    "ipi", 0x1000
        IOW     0x100c, 0x80
        IOR     "ipi status after", 0x1000
        PENDING "ipi cleared"
        IOW     0x1008, 0x3                                     # SET, not SEND
        IOR     "ipi set", 0x1000
        IOW     0x100c, 0x3

        # the UART's THR empty: the PIC's input 2, vector 2, the core's interrupt 2
        IOW     0x1600, 0x1ffffff
        li.d    $s1, PIC
        li.w    $t0, 2
        st.b    $t0, $s1, 0x202
        li.d    $t0, -5
        st.d    $t0, $s1, 0x20
        ld.d    $s0, $s1, 0x20
        SHOW    "pic mask", $s0
        li.d    $s2, UART
        li.w    $t0, 2
        st.b    $t0, $s2, 1
        ld.d    $s0, $s1, 0x3a0
        SHOW    "pic isr", $s0
        IOR     "eiointc isr", 0x1800
        WAIT    "uart", 0x4
        ld.bu   $s0, $s2, 2                                     # IIR: THR empty, and it is taken
        andi    $s0, $s0, 0xf
        SHOW    "iir", $s0
        st.b    $zero, $s2, 1
        PENDING "uart off, eiointc still"
        IOW     0x1800, 4
        PENDING "uart off"

        # a message: vector 40, whose group of 32 goes to the output 1 << 3
        IOW     0x14c0, 0x00000800                              # IPMAP: vectors 32 to 63 to line 3
        IOW     0x1604, 0x100
        li.d    $t0, WIN | 0x2ff00000
        li.w    $t1, 40
        st.w    $t1, $t0, 0
        IOR     "eiointc isr of 32-63", 0x1804
        WAIT    "msi", 0x20
        IOW     0x1804, 0x100
        PENDING "msi cleared"

        # the RTC's counter: a match 100 ticks (3 ms) on, input 6
        li.w    $t0, 6
        st.b    $t0, $s1, 0x206
        li.d    $t0, -65
        st.d    $t0, $s1, 0x20
        li.d    $s3, RTC
        li.w    $t0, 0x2100
        st.w    $t0, $s3, 0x40
        st.w    $zero, $s3, 0x64
        li.w    $t0, 100
        st.w    $t0, $s3, 0x6c
        WAIT    "rtc", 0x4
        IOR     "eiointc isr, rtc", 0x1800
        li.d    $t0, -1
        st.d    $t0, $s1, 0x20
        IOW     0x1800, 0x40
        TRAPS   "end"
        jr      $s8
