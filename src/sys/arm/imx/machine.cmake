# SPDX-License-Identifier: GPL-3.0-or-later
# NXP/Freescale i.MX board family (src/sys/arm/imx/):
# sabrelite (i.MX6Q), mcimx6ul-evk (i.MX6UL), mcimx7d-sabre (i.MX7D),
# imx25-pdk (i.MX25), and kzm (i.MX31) as :role :machine revisions.
set(XSPE_MACHINE_NAME "NXP i.MX Boards")
set(XSPE_MACHINE_MAKER "NXP")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(imx ${CMAKE_CURRENT_LIST_DIR} sabrelt)
set(XSPE_GUESTS arm)
set(XSPE_ARM_MODES a32)
set(XSPE_A32_BUS ON)
xspe_machine_models(a32 a9sys)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU a9sys)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/irq/gic dev/storage/blk dev/storage/sdcard dev/storage/sdhci)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
