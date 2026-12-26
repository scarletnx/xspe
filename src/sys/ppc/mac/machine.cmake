# SPDX-License-Identifier: GPL-3.0-or-later
# Apple PowerPC Macintosh boards (mac99 Core99 and g3beige Gossamer, README.md):
# 32-bit PowerPC with OEA (src/isa/ppc, broadway with XSPE_PPC_BUS), UniNorth/Grackle PCI,
# KeyLargo/Heathrow MacIO, OpenPIC/Heathrow PIC, Z8530 ESCC, PMU/CUDA VIA + ADB, ATA, and VGA.
set(XSPE_MACHINE_NAME "PowerPC Mac")
set(XSPE_MACHINE_MAKER "Apple")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(ppcmac ${CMAKE_CURRENT_LIST_DIR} mac99)
set(XSPE_GUESTS ppc vga)
set(XSPE_MACHINE_PIXELS vga:screen)
if(NOT DEFINED CACHE{XSPE_PPC_MODEL})
    set(XSPE_PPC_MODEL broadway CACHE STRING "PowerPC CPU model: src/isa/ppc/model/<model>.lisp")
endif()
set(XSPE_PPC_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_PPC_MODEL})
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/bus/pci dev/irq/mpic dev/io/z8530 dev/io/m6522 dev/input/adb dev/storage/blk dev/storage/ata dev/video/vga)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI ppc32-eabi)
