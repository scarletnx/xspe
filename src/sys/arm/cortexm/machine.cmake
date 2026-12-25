# SPDX-License-Identifier: GPL-3.0-or-later
# ARM Cortex-M microcontroller and FPGA board family (src/sys/arm/cortexm/):
# Stellaris LM3S, ARM MPS2/MPS3, BBC micro:bit (nRF51), Netduino, and STM32 boards
# as :role :machine hardware revisions.
set(XSPE_MACHINE_NAME "ARM Cortex-M Boards")
set(XSPE_MACHINE_MAKER "ARM")
set(XSPE_MACHINE_KIND chip)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(cortexm ${CMAKE_CURRENT_LIST_DIR} mps2an385)
set(XSPE_GUESTS arm)
set(XSPE_ARM_MODES a32)
set(XSPE_A32_BUS ON)
xspe_machine_models(a32 a9sys)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU a9sys)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/irq/nvic dev/io/pl011 dev/io/pl061 dev/timer/sp804 dev/timer/pl031)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
