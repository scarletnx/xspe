# SPDX-License-Identifier: GPL-3.0-or-later
# Alpha Clipper (DEC/Compaq 21272 Tsunami/Typhoon, README.md): Alpha 21264A (ev67)
# with 21272 Cchip/Dchip/Pchip0, Cypress 82C693 PCI-ISA/IDE bridge, dual 8259A PICs,
# 8254 PIT, MC146818 RTC, NS16550A COM1, ATA IDE, and PCI standard VGA. LLE only.
set(XSPE_MACHINE_NAME "Alpha Clipper")
set(XSPE_MACHINE_MAKER "DEC")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(clipper ${CMAKE_CURRENT_LIST_DIR} clipper)
set(XSPE_GUESTS alpha vga)
set(XSPE_MACHINE_PIXELS vga:screen)
xspe_machine_models(alpha ev67 REQUIRE ev67)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_CPU ev67)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev dev/bus/pci dev/irq/i8259 dev/timer/i8254 dev/timer/rtc
    dev/io/uart dev/storage/blk dev/storage/ata dev/storage/mscp
    dev/net/deqna dev/video/vga)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
