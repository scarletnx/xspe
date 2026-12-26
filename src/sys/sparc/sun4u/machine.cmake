# SPDX-License-Identifier: GPL-3.0-or-later
# Sun SPARC64 sun4u / sun4v / Niagara platforms (README.md):
# SPARC v9 (src/isa/sparc, model sparcv9), Sabre/Simba PCI, EBus NS16550A UART,
# MC146818 RTC, CMD646 ATA, PCI VGA, OpenBIOS flash PROM, and sun4v Hypervisor API.
set(XSPE_MACHINE_NAME "SPARC64 sun4u / sun4v")
set(XSPE_MACHINE_MAKER "Sun")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(sun4u ${CMAKE_CURRENT_LIST_DIR} sun4u)
set(XSPE_GUESTS sparc vga)
set(XSPE_MACHINE_PIXELS vga:screen)
if(NOT DEFINED CACHE{XSPE_SPARC_MODEL})
    set(XSPE_SPARC_MODEL sparcv9 CACHE STRING "SPARC model: src/isa/sparc/model/<model>.lisp")
endif()
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_SPARC_MODEL})
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/bus/pci dev/io/uart dev/timer/rtc dev/storage/blk dev/storage/ata dev/storage/pflash dev/video/vga)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
