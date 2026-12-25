# SPDX-License-Identifier: GPL-3.0-or-later
# DEC PDP-11 machine family (src/sys/pdp11/README.md): all 19 OpenSIMH PDP-11
# hardware models (11/03 through 11/94) as :role :machine revisions over
# src/isa/pdp11, wired to the shared DEC UNIBUS/Q-bus/MASSBUS peripherals.
set(XSPE_MACHINE_NAME "DEC PDP-11")
set(XSPE_MACHINE_MAKER "DEC")
set(XSPE_MACHINE_KIND computer)
xspe_machine_revisions(pdp11sys ${CMAKE_CURRENT_LIST_DIR} 1170)
set(XSPE_GUESTS pdp11)
xspe_machine_models(pdp11 pdp1170f lsi11 lsi11kev pdp1134 pdp1134f pdp1144c pdp1145 pdp1145f pdp1160 pdp1170 j11 REQUIRE pdp1170f)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_CPU pdp1170f)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev
    dev/bus/unibus dev/bus/massbus
    dev/timer/kw11
    dev/io/dl11 dev/io/dz11 dev/io/dh11 dev/io/pc11 dev/io/cr11
    dev/storage/blk dev/storage/mscp dev/storage/rl11 dev/storage/rk11
    dev/storage/rp11 dev/storage/rx11 dev/storage/rf11
    dev/storage/tm11 dev/storage/tmscp dev/storage/tu58 dev/storage/ht11
    dev/net/deqna dev/net/deuna dev/net/dmc11 dev/net/imp
    dev/video/vt11)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
