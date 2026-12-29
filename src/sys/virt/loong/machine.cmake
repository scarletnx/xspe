# SPDX-License-Identifier: GPL-3.0-or-later
# QEMU's LoongArch virt machine (src/sys/virt/loong/README.md).
set(XSPE_MACHINE_NAME "LoongArch Virt")
set(XSPE_MACHINE_MAKER "QEMU")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)

xspe_machine_revisions(virt_loong ${CMAKE_CURRENT_LIST_DIR} virt)

set(XSPE_GUESTS loongarch)
# the core with its CSRs, TLB, exceptions and timer (src/isa/loongarch/files.cmake); la464 is QEMU's virt's default CPU
set(XSPE_LOONGARCH_SYS ON)
if(NOT DEFINED CACHE{XSPE_LOONGARCH_MODEL})
    set(XSPE_LOONGARCH_MODEL la464 CACHE STRING "LoongArch model: src/isa/loongarch/model/<model>.lisp")
endif()

set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_LOONGARCH_MODEL})
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev dev/bus/pci dev/bus/virtio
    dev/irq/eiointc dev/irq/pchpic dev/irq/laipi
    dev/io/uart dev/timer/ls7artc dev/misc/fwcfg dev/misc/ged
    dev/storage/blk dev/storage/pflash dev/storage/virtblk
    dev/crypto/virtrng)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
