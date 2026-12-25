# SPDX-License-Identifier: GPL-3.0-or-later
# Tiger Game.com handheld console (src/sys/gamecom/README.md): Sharp SM8521 CPU
# at 5.5296 MHz (src/isa/sm8500, model sm8521), 200x160 4-shade STN LCD with
# dual VRAM banks and hardware DMA bit-blitter, 4-ch sound (2x PSG + DAC + noise),
# dual cartridge slots (slot0/slot1), internal ROM, touchscreen grid, timers & IRQs.
set(XSPE_MACHINE_NAME "Game.com")
set(XSPE_MACHINE_MAKER "Tiger Electronics")
set(XSPE_MACHINE_KIND handheld)
xspe_machine_revisions(gamecom ${CMAKE_CURRENT_LIST_DIR} gamecom)
set(XSPE_GUESTS sm8500)
xspe_machine_models(sm8500 sm8521 REQUIRE sm8521)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU sm8521)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
