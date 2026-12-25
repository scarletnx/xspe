# SPDX-License-Identifier: GPL-3.0-or-later
# ARM Versatile, RealView, and Integrator/CP boards (src/sys/arm/versatil/):
# versatilepb, versatileab, realview-eb, realview-pb-a8, realview-pbx-a9, and integratorcp
# as :role :machine hardware revisions (cmake/models.cmake, xspe_machine_revisions).
set(XSPE_MACHINE_NAME "ARM Versatile")
set(XSPE_MACHINE_MAKER "ARM")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(versatil ${CMAKE_CURRENT_LIST_DIR} verspb)
set(XSPE_GUESTS arm)
set(XSPE_ARM_MODES a32)
set(XSPE_A32_BUS ON)
xspe_machine_models(a32 a9sys)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU a9sys)
set(XSPE_MACHINE_GPUS vk sw)
# dev/irq/pl190 and dev/irq/gic pull XSPE_CORE_DEVREG before pl011, pl061, and pl110
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/irq/pl190 dev/irq/gic dev/io/pl011 dev/io/pl061
    dev/timer/sp804 dev/timer/pl031 dev/video/fb dev/video/pl110 dev/bus/pci)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
