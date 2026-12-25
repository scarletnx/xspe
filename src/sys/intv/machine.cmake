# SPDX-License-Identifier: GPL-3.0-or-later
# Mattel Intellivision console (src/sys/intv/README.md): General Instrument CP1610
# (src/isa/cp1610, 894.886 kHz NTSC / 1.0 MHz PAL), AY-3-8900 STIC 160x192 video &
# 8 MOBs with pixel collisions, AY-3-8914 PSG + dual 16-direction disc/keypad
# controllers, Scratchpad/System RAM, EXEC/GROM/GRAM, optional Intellivoice & ECS,
# and .int/.bin/.rom (Intellicart/CC3 + Mattel page-flipping) cartridge loaders.
set(XSPE_MACHINE_NAME "Intellivision")
set(XSPE_MACHINE_MAKER "Mattel")
set(XSPE_MACHINE_KIND home)
xspe_machine_revisions(intv ${CMAKE_CURRENT_LIST_DIR} intv)
set(XSPE_GUESTS cp1610)
set(XSPE_MACHINE_MODES hle lle)
set(XSPE_MACHINE_CPU cp1610)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
