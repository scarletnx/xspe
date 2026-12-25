# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for STMicroelectronics STM8 (SDCC medium, large 24-bit, and legacy __sdcccall(0)).
xspe_cabi_target(stm8-sdcc
    ABI stm8-sdcc
    ENDIAN big
    PREDEF __SDCC_stm8 1 __STM8__ 1)

xspe_cabi_target(stm8-sdcc-large
    ABI stm8-sdcc-large
    ENDIAN big
    PREDEF __SDCC_stm8 1 __STM8__ 1 __SDCC_MODEL_LARGE 1)

xspe_cabi_target(stm8-sdcc0
    ABI stm8-sdcc0
    ENDIAN big
    PREDEF __SDCC_stm8 1 __STM8__ 1 __SDCC_CALL0__ 1)
