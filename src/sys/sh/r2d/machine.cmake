# SPDX-License-Identifier: GPL-3.0-or-later
# SuperH R2D-PLUS (SH7751R) and SHIX (SH7750) machine family (README.md).
set(XSPE_MACHINE_NAME "SuperH R2D / SHIX")
set(XSPE_MACHINE_MAKER "Renesas")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
# hardware revisions (:role :machine): r2d (default, R2D-PLUS SH7751R), shix (SH7750 minimal)
xspe_machine_revisions(r2d ${CMAKE_CURRENT_LIST_DIR} r2d)
set(XSPE_GUESTS sh)
xspe_machine_models(sh sh4 REQUIRE sh4)
set(XSPE_SH_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_CPU sh4)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev dev/bus/pci dev/storage/blk dev/storage/ata dev/storage/pflash)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
