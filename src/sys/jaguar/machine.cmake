# SPDX-License-Identifier: GPL-3.0-or-later
# Atari Jaguar (src/sys/jaguar/README.md): MC68000 at 13.295 MHz (src/isa/m68k, model m68000
# with XSPE_M68K_BUS), 2 MiB DRAM ($000000-$1FFFFF), Cartridge ROM ($800000-$DFFFFF),
# Boot ROM ($E00000-$E1FFFF), Tom ($F00000: MEMCON1/2, VMODE, BG, BORD1/2, VI/VC, INT1/2,
# PIT0/1, OLP Object Processor RGB16/CRY16 320x240, Blitter, GPU SRAM/refusal), Jerry
# ($F10000: JPIT1/2, J_INT, JOYSTICK/JOYBUTS, DSP SRAM/refusal), and Cartridge/ABS/binary loader.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "Atari Jaguar")
set(XSPE_MACHINE_MAKER "Atari")
set(XSPE_MACHINE_KIND home)
# Jaguar hardware revisions (src/core/model.lisp, :role :machine): ntsc by default
xspe_machine_revisions(jaguar ${CMAKE_CURRENT_LIST_DIR} ntsc)
set(XSPE_GUESTS m68k jagtom)
xspe_machine_models(m68k m68000 REQUIRE m68000)
set(XSPE_MACHINE_REC m68k)
set(XSPE_M68K_BUS ON)
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU m68000)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
