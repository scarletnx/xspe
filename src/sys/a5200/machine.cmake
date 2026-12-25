# SPDX-License-Identifier: GPL-3.0-or-later
# Atari 5200 SuperSystem (src/sys/a5200/README.md): SALLY 6502C at 1.79 MHz
# (src/isa/m6502, model mos6502, XSPE_M6502_BUS), 16 KiB RAM (0000h-3FFFh),
# GTIA (C000h), ANTIC (D400h), POKEY (E800h, 4-port analog pots + keypad scan),
# 2 KiB BIOS (F800h-FFFFh), 16K 1/2-chip, 32K, and Bounty Bob 40K mappers.
set(XSPE_MACHINE_NAME "Atari 5200")
set(XSPE_MACHINE_MAKER "Atari")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS m6502)
xspe_machine_models(m6502 mos6502 REQUIRE mos6502)
xspe_machine_revisions(a5200hw ${CMAKE_CURRENT_LIST_DIR} a5200_4port)
set(XSPE_M6502_BUS ON)
set(XSPE_MACHINE_BASE dev/audio/pokey)
set(XSPE_MACHINE_MODES hle lle)
set(XSPE_MACHINE_CPU mos6502)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
