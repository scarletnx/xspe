# SPDX-License-Identifier: GPL-3.0-or-later
# Atari Lynx / Lynx II handheld console (src/sys/lynx/README.md): 65SC02 CPU at
# 4 MHz (src/isa/m6502, model g65sc02, cycle-by-cycle bus via XSPE_M6502_BUS),
# 64 KiB RAM, 512 B boot ROM (MAPCTL FFF9h), Suzy sprite engine & math coprocessor,
# Mikey 160x102 12-bit RGB LCD DMA, 8 cascaded timers, 4-ch LFSR audio (Lynx II
# stereo panning), ComLynx UART, and .lnx/.lyx/.o loader.
set(XSPE_MACHINE_NAME "Lynx")
set(XSPE_MACHINE_MAKER "Atari")
set(XSPE_MACHINE_KIND handheld)
# Hardware revisions (:role :machine): lynx1, lynx2 (default)
xspe_machine_revisions(lynx ${CMAKE_CURRENT_LIST_DIR} lynx2)
set(XSPE_GUESTS m6502)
xspe_machine_models(m6502 g65sc02 REQUIRE g65sc02)
set(XSPE_M6502_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU g65sc02)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
