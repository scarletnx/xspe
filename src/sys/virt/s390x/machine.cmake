# SPDX-License-Identifier: GPL-3.0-or-later
# QEMU s390x CCW Virt (s390-ccw-virtio) machine (src/sys/virt/s390x/README.md).
set(XSPE_MACHINE_NAME "s390x CCW Virt")
set(XSPE_MACHINE_MAKER "QEMU")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)

xspe_machine_revisions(virt_s390x ${CMAKE_CURRENT_LIST_DIR} ccwvirt)

set(XSPE_GUESTS s390)
xspe_machine_models(s390 zarch REQUIRE zarch)
set(XSPE_S390_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU zarch)
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev dev/bus/pci dev/bus/css dev/bus/virtio
    dev/storage/blk dev/storage/virtblk
    dev/net/virtnet dev/crypto/virtrng)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
