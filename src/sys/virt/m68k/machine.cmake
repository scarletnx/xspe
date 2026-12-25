# SPDX-License-Identifier: GPL-3.0-or-later
# QEMU m68k 68040 Virt machine (src/sys/virt/m68k/README.md).
set(XSPE_MACHINE_NAME "m68k Virt")
set(XSPE_MACHINE_MAKER "QEMU")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)

xspe_machine_revisions(virt_m68k ${CMAKE_CURRENT_LIST_DIR} virt)

set(XSPE_GUESTS m68k)
xspe_machine_models(m68k m68040 REQUIRE m68040)
set(XSPE_M68K_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU m68040)
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev dev/bus/pci dev/bus/virtio
    dev/timer/goldfish
    dev/storage/blk dev/storage/virtblk
    dev/crypto/virtrng)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
