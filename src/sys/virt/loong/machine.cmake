# SPDX-License-Identifier: GPL-3.0-or-later
# QEMU LoongArch64 Virt machine (src/sys/virt/loong/README.md).
set(XSPE_MACHINE_NAME "LoongArch Virt")
set(XSPE_MACHINE_MAKER "QEMU")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)

xspe_machine_revisions(virt_loong ${CMAKE_CURRENT_LIST_DIR} virt)

set(XSPE_GUESTS loongarch)
if(NOT DEFINED CACHE{XSPE_LOONGARCH_MODEL})
    set(XSPE_LOONGARCH_MODEL la64 CACHE STRING "LoongArch model: src/isa/loongarch/model/<model>.lisp")
endif()

set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_LOONGARCH_MODEL})
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev dev/bus/pci dev/bus/virtio
    dev/io/uart dev/timer/goldfish dev/misc/fwcfg
    dev/storage/blk dev/storage/pflash dev/storage/virtblk
    dev/crypto/virtrng)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
