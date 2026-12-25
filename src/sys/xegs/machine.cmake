# SPDX-License-Identifier: GPL-3.0-or-later
# Atari XE Game System (XEGS) (src/sys/xegs/README.md): SALLY 6502C at 1.79/1.77 MHz
# (src/isa/m6502, model mos6502, XSPE_M6502_BUS), 64 KiB RAM, ANTIC (D400h),
# GTIA (D000h, TRIG2 keyboard detection), POKEY (D200h), PIA (D300h Port B MMU),
# 32 KiB system ROM, XEGS D500h bankswitched carts (32/64/128K), and .XEX loader.
set(XSPE_MACHINE_NAME "Atari XEGS")
set(XSPE_MACHINE_MAKER "Atari")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS m6502)
xspe_machine_models(m6502 mos6502 REQUIRE mos6502)
xspe_machine_revisions(xegshw ${CMAKE_CURRENT_LIST_DIR} xegs_ntsc)
set(XSPE_M6502_BUS ON)
set(XSPE_MACHINE_BASE dev/audio/pokey dev/io/m6821)
set(XSPE_MACHINE_MODES hle lle)
set(XSPE_MACHINE_CPU mos6502)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
