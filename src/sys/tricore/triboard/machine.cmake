# SPDX-License-Identifier: GPL-3.0-or-later
# TriCore TriBoard family (src/sys/tricore/triboard/README.md): TriCore
# testboard (testbrd) and Infineon AURIX TC277 TFT Kit (tc277) over
# src/isa/tricore (tc161) with XSPE_TRICORE_BUS.
set(XSPE_MACHINE_NAME "TriCore TriBoard")
set(XSPE_MACHINE_MAKER "Infineon")
set(XSPE_MACHINE_KIND chip)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(tribrd ${CMAKE_CURRENT_LIST_DIR} testbrd)
set(XSPE_GUESTS tricore)
xspe_machine_models(tricore tc161 REQUIRE tc161)
set(XSPE_TRICORE_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU tc161)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
