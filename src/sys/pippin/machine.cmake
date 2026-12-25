# SPDX-License-Identifier: GPL-3.0-or-later
# Apple Bandai Pippin (src/sys/pippin/README.md): PowerPC 603 at 66 MHz
# (src/isa/ppc with XSPE_PPC_BUS), 6 MiB RAM, 4 MiB Boot ROM, 128 KiB NVRAM,
# TAOS ASIC (640x480 / 512x384 8-bit CLUT & 16-bit RGB555 + flicker filter,
# IRQ/DMA/memory controller), 4x CD-ROM (SCSI/IDE), AppleJack P-ADB, GeoPort
# Z8530 SCC, and 16-bit stereo AWACS/Screamer audio.
set(XSPE_MACHINE_NAME "Apple Bandai Pippin")
set(XSPE_MACHINE_MAKER "Apple/Bandai")
set(XSPE_MACHINE_KIND home)
xspe_machine_revisions(pippin ${CMAKE_CURRENT_LIST_DIR} pippin-atmark)
set(XSPE_GUESTS ppc)
if(NOT DEFINED CACHE{XSPE_PPC_MODEL})
    set(XSPE_PPC_MODEL gekko CACHE STRING "PowerPC CPU model: src/isa/ppc/model/<model>.lisp")
endif()
set(XSPE_PPC_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_PPC_MODEL})
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/bus/pci dev/io/z8530 dev/input/adb dev/storage/blk dev/storage/scsi)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI ppc32-eabi)
