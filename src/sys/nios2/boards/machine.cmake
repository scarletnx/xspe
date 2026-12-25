# SPDX-License-Identifier: GPL-3.0-or-later
# Nios II Boards (src/sys/nios2/boards/README.md): MAX 10 10M50 GHRD (m50ghrd)
# and generic No-MMU (nommu) over src/isa/nios2 with XSPE_NIOS2_BUS and
# shared dev/io/uart.
set(XSPE_MACHINE_NAME "Nios II Boards")
set(XSPE_MACHINE_MAKER "Intel/Altera")
set(XSPE_MACHINE_KIND chip)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(nios2b ${CMAKE_CURRENT_LIST_DIR} m50ghrd)
set(XSPE_GUESTS nios2)
xspe_machine_models(nios2 r1 REQUIRE r1)
set(XSPE_NIOS2_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU r1)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/io/uart)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
