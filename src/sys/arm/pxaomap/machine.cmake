# SPDX-License-Identifier: GPL-3.0-or-later
# ARM handheld and legacy SoC boards (src/sys/arm/pxaomap/):
# PXA255/270 (mainstone, spitz, akita, borzoi, terrier, tosa, connex, verdex, z2),
# OMAP1/2 (sx1, cheetah, n800, n810), SA-1110 (collie), and Marvell MV88W8618 (musicpal)
# as :role :machine hardware revisions.
set(XSPE_MACHINE_NAME "ARM Handheld & Legacy SoCs")
set(XSPE_MACHINE_KIND handheld)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(pxaomap ${CMAKE_CURRENT_LIST_DIR} mainst)
set(XSPE_GUESTS arm)
set(XSPE_ARM_MODES a32)
set(XSPE_A32_BUS ON)
xspe_machine_models(a32 a9sys)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU a9sys)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/io/uart dev/io/gpio dev/storage/pflash)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
