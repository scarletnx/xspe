# SPDX-License-Identifier: GPL-3.0-or-later
# QEMU Xtensa Virt, sim and XTFPGA boards (src/sys/virt/xtensa/README.md).
# Revisions (cmake/models.cmake): virt (default), sim, lx60, lx200, ml605, kc705.
set(XSPE_MACHINE_NAME "Xtensa Virt")
set(XSPE_MACHINE_MAKER "QEMU")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)

xspe_machine_revisions(virt_xtensa ${CMAKE_CURRENT_LIST_DIR} virt)

set(XSPE_GUESTS xtensa)
if(NOT DEFINED CACHE{XSPE_XTENSA_MODEL})
    set(XSPE_XTENSA_MODEL de233 CACHE STRING "Xtensa configuration: src/isa/xtensa/model/<model>.lisp")
endif()

set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_XTENSA_MODEL})
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev dev/bus/pci dev/bus/virtio
    dev/io/uart
    dev/storage/blk dev/storage/pflash dev/storage/virtblk
    dev/crypto/virtrng)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
