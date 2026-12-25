# SPDX-License-Identifier: GPL-3.0-or-later
# Renesas RX GDBSim boards (src/sys/rx/gdbsim/README.md): R5F562N7 (rx62n7)
# and R5F562N8 (rx62n8) with RX62N ICU, SCI0..2, CMT0/1, TPU0..5 and Flash/RAM
# over src/isa/rx with XSPE_RX_BUS.
set(XSPE_MACHINE_NAME "Renesas RX GDBSim")
set(XSPE_MACHINE_MAKER "Renesas")
set(XSPE_MACHINE_KIND chip)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(rxgdb ${CMAKE_CURRENT_LIST_DIR} rx62n7)
set(XSPE_GUESTS rx)
xspe_machine_models(rx rxv1 REQUIRE rxv1)
set(XSPE_RX_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU rxv1)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
