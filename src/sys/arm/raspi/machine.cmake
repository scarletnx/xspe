# SPDX-License-Identifier: GPL-3.0-or-later
# Raspberry Pi board family (src/sys/arm/raspi/):
# raspi0, raspi1ap, raspi2b, raspi3ap, raspi3b, and raspi4b as :role :machine revisions.
set(XSPE_MACHINE_NAME "Raspberry Pi")
set(XSPE_MACHINE_MAKER "Raspberry Pi")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(raspi ${CMAKE_CURRENT_LIST_DIR} raspi3b)
set(XSPE_GUESTS arm)
set(XSPE_ARM_MODES a32 a64)
set(XSPE_A32_BUS ON)
xspe_machine_models(a32 a9sys)
if(NOT DEFINED CACHE{XSPE_A64_MODEL})
    set(XSPE_A64_MODEL a57 CACHE STRING "AArch64 CPU model: src/isa/arm/a64/model/<model>.lisp (el0, a78c, a57, g4)")
endif()
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU a57)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/irq/gic dev/io/pl011 dev/io/gpio dev/video/fb
    dev/storage/blk dev/storage/sdcard dev/storage/sdhci)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
