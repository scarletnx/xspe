# SPDX-License-Identifier: GPL-3.0-or-later
# ARM Versatile Express and Calxeda Highbank/Midway boards (src/sys/arm/vexpress/):
# vexpress-a9, vexpress-a15, highbank, and midway as :role :machine hardware revisions.
set(XSPE_MACHINE_NAME "ARM Versatile Express")
set(XSPE_MACHINE_MAKER "ARM")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(vexpress ${CMAKE_CURRENT_LIST_DIR} vexpa9)
set(XSPE_GUESTS arm)
set(XSPE_ARM_MODES a32)
set(XSPE_A32_BUS ON)
xspe_machine_models(a32 a9sys)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU a9sys)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/irq/gic dev/io/pl011 dev/timer/sp804 dev/timer/pl031
    dev/video/fb dev/video/pl110 dev/storage/pflash dev/storage/blk dev/storage/sdcard dev/storage/sdhci)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
