# SPDX-License-Identifier: GPL-3.0-or-later
# MIPS system boards (malta, mipssim, magnum, pica61, fuloong, boston, loong3v, README.md):
# MIPS III 64-bit VR4300 with COP0/TLB and XSPE_MIPS_BUS, GT-64120/Bonito64/R4030/Boston/LIOINTC,
# dual i8259 PIC, i8254 PIT, MC146818 RTC, NS16550A UART, PCI, ATA, CFI flash, and VGA.
set(XSPE_MACHINE_NAME "MIPS Boards")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(mipsbrd ${CMAKE_CURRENT_LIST_DIR} malta)
set(XSPE_GUESTS mips vga)
set(XSPE_MACHINE_PIXELS vga:screen)
xspe_machine_models(mips vr4300 REQUIRE vr4300)
set(XSPE_MIPS_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU vr4300)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/bus/pci dev/irq/i8259 dev/timer/i8254 dev/timer/rtc dev/io/uart dev/storage/blk dev/storage/ata dev/storage/pflash dev/video/vga)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI mips-o32)
