# SPDX-License-Identifier: GPL-3.0-or-later
# LatticeMico32 Boards (src/sys/lm32/boards/README.md): lm32-evr (evr),
# lm32-uclinux (uclinux) and Milkymist One (milkymst) over src/isa/lm32 with
# XSPE_LM32_BUS and shared dev/storage/pflash.
set(XSPE_MACHINE_NAME "LatticeMico32 Boards")
set(XSPE_MACHINE_MAKER "Lattice")
set(XSPE_MACHINE_KIND chip)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(lm32b ${CMAKE_CURRENT_LIST_DIR} evr)
set(XSPE_GUESTS lm32)
if(NOT DEFINED CACHE{XSPE_LM32_MODEL})
    set(XSPE_LM32_MODEL lm32 CACHE STRING "LatticeMico32 model: src/isa/lm32/model/<model>.lisp")
endif()
set(XSPE_LM32_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU lm32)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/storage/pflash)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
