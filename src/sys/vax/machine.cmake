# SPDX-License-Identifier: GPL-3.0-or-later
# DEC VAX machine family (src/sys/vax/README.md): all 13 OpenSIMH VAX
# hardware models (VAX-11/780 through VAX 6000 and VAXstation 4000) as
# :role :machine revisions over src/isa/vax, wired to the shared DEC peripherals.
set(XSPE_MACHINE_NAME "DEC VAX")
set(XSPE_MACHINE_MAKER "DEC")
set(XSPE_MACHINE_KIND computer)
xspe_machine_revisions(vaxsys ${CMAKE_CURRENT_LIST_DIR} uvax3900)
set(XSPE_GUESTS vax)
xspe_machine_models(vax nvax vax780 vax780e uvax2 vax8600 REQUIRE nvax)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_CPU nvax)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev
    dev/bus/pci dev/bus/sbi dev/bus/unibus dev/bus/massbus
    dev/timer/kw11
    dev/io/dl11 dev/io/dz11 dev/io/dh11 dev/io/cr11 dev/io/pc11
    dev/storage/blk dev/storage/mscp dev/storage/tmscp
    dev/storage/rl11 dev/storage/rk11 dev/storage/rp11 dev/storage/rx11
    dev/storage/tm11 dev/storage/tu58 dev/storage/ht11 dev/storage/scsi
    dev/net/deqna dev/net/deuna dev/net/ni dev/net/dmc11 dev/net/imp
    dev/video/vt11)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
