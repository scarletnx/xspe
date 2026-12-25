# SPDX-License-Identifier: GPL-3.0-or-later
# Allwinner ARM SoC boards (src/sys/arm/allwin/):
# cubieboard (A10), orangepi-pc (H3), and bpim2u (R40) as :role :machine revisions.
set(XSPE_MACHINE_NAME "Allwinner Boards")
set(XSPE_MACHINE_MAKER "Allwinner")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(allwin ${CMAKE_CURRENT_LIST_DIR} orangepi)
set(XSPE_GUESTS arm)
set(XSPE_ARM_MODES a32)
set(XSPE_A32_BUS ON)
xspe_machine_models(a32 a9sys)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU a9sys)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/irq/gic dev/io/uart dev/storage/blk dev/storage/sdcard dev/storage/sdhci)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
