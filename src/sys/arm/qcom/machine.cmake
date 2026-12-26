# SPDX-License-Identifier: GPL-3.0-or-later
# Qualcomm Snapdragon ARM64 mobile SoC family (src/sys/arm/qcom/):
# sm8975 (Snapdragon 8 Elite Extreme Gen 6 / Hawi) as a :role :machine revision.
set(XSPE_MACHINE_NAME "Qualcomm Snapdragon (SM8975)")
set(XSPE_MACHINE_MAKER "Qualcomm")
set(XSPE_MACHINE_KIND phone)
set(XSPE_MACHINE_QUALIFIED ON)

xspe_machine_revisions(qcom ${CMAKE_CURRENT_LIST_DIR} sm8975)

set(XSPE_GUESTS arm)
set(XSPE_ARM_MODES a64)
if(NOT DEFINED CACHE{XSPE_A64_MODEL})
    set(XSPE_A64_MODEL oryon3 CACHE STRING "AArch64 CPU model: src/isa/arm/a64/model/<model>.lisp (el0, a78c, a57, g4, oryon3)")
endif()
if(NOT DEFINED CACHE{XSPE_ADRENO_MODEL})
    set(XSPE_ADRENO_MODEL a850 CACHE STRING "Adreno model: src/isa/adreno/model/<model>.lisp")
endif()

set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_A64_MODEL})
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev dev/irq/gic dev/io/serial dev/io/gpio dev/bus/pci dev/storage/blk dev/soc/qcom)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
