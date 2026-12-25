# SPDX-License-Identifier: GPL-3.0-or-later
# PowerPC Embedded / PReP / CHRP boards (ppce500, mpc8544, prep40p, bamboo, ref405ep,
# sam460ex, ml507, amigaone, pegasos2, README.md): 32-bit PowerPC OEA with XSPE_PPC_BUS,
# MPIC / i8259 / UIC / XPS INTC, NS16550A UART, MC146818 RTC, PCI, ATA, and CFI flash.
set(XSPE_MACHINE_NAME "PowerPC Embedded/PReP")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(ppcemb ${CMAKE_CURRENT_LIST_DIR} ppce500)
set(XSPE_GUESTS ppc)
if(NOT DEFINED CACHE{XSPE_PPC_MODEL})
    set(XSPE_PPC_MODEL broadway CACHE STRING "PowerPC CPU model: src/isa/ppc/model/<model>.lisp")
endif()
set(XSPE_PPC_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_PPC_MODEL})
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/bus/pci dev/irq/mpic dev/irq/i8259 dev/io/uart dev/timer/rtc dev/storage/blk dev/storage/ata dev/storage/pflash)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI ppc32-eabi)
