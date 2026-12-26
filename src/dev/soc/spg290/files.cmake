# SPDX-License-Identifier: GPL-3.0-or-later
# Sunplus SPG290 (S+core7) SoC peripheral blocks (:dev.soc.spg290):
# System clock/PLL/MIU/WDT, 64-source INTC, 6 programmable timers, GPIO + dual
# serial controller interface, UART/SPI/I2C (spg290_i2c), 4-channel APBDMA,
# CD-ROM/IDE/ATAPI controller, PPU/TVE/LCD display, 16-channel SPU + DAC FIFO,
# and composed spg290-soc container.
list(APPEND XSPE_LISP
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sysclk.lisp
    ${CMAKE_CURRENT_LIST_DIR}/intc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/timer.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpio.lisp
    ${CMAKE_CURRENT_LIST_DIR}/serial.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dma.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cdide.lisp
    ${CMAKE_CURRENT_LIST_DIR}/ppu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/spu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/soc.lisp)
