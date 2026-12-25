# SPDX-License-Identifier: GPL-3.0-or-later
# Atari 7800 ProSystem (src/sys/a7800/README.md): SALLY 6502C at 1.79 MHz fast /
# 1.19 MHz slow (src/isa/m6502, model mos6502, XSPE_M6502_BUS), MARIA display-list
# GPU (src/dev/video/maria, 0020h-003Fh), TIA audio/inputs (0000h-001Fh), RIOT 6532
# (0280h-02FFh), 4 KiB RAM (1800h-27FFh), 4K/16K BIOS, and .a78 mappers.
set(XSPE_MACHINE_NAME "Atari 7800")
set(XSPE_MACHINE_MAKER "Atari")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS m6502)
xspe_machine_models(m6502 mos6502 REQUIRE mos6502)
xspe_machine_revisions(a7800hw ${CMAKE_CURRENT_LIST_DIR} a7800_ntsc)
set(XSPE_M6502_BUS ON)
set(XSPE_MACHINE_BASE dev/audio/tiasound dev/audio/pokey dev/video/maria)
set(XSPE_MACHINE_MODES hle lle)
set(XSPE_MACHINE_CPU mos6502)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
