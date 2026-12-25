# SPDX-License-Identifier: GPL-3.0-or-later
# QEMU OpenRISC 1000 Virt and or1k-sim machines (src/sys/virt/or1k/README.md).
# Revisions (cmake/models.cmake): virt (default), or1ksim.
set(XSPE_MACHINE_NAME "OpenRISC Virt")
set(XSPE_MACHINE_MAKER "QEMU")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)

xspe_machine_revisions(virt_or1k ${CMAKE_CURRENT_LIST_DIR} virt)

set(XSPE_GUESTS or1k)
if(NOT DEFINED CACHE{XSPE_OR1K_MODEL})
    set(XSPE_OR1K_MODEL or32 CACHE STRING "OpenRISC 1000 model: src/isa/or1k/model/<model>.lisp")
endif()

set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_OR1K_MODEL})
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev dev/bus/pci dev/bus/virtio
    dev/io/uart dev/timer/goldfish dev/misc/sftest
    dev/storage/blk dev/storage/virtblk
    dev/crypto/virtrng)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
