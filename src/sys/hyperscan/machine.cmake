# SPDX-License-Identifier: GPL-3.0-or-later
# Mattel HyperScan (src/sys/hyperscan/README.md): Sunplus SPG290 SoC with S+core7 CPU
# at 108 MHz (src/isa/score model score7 + XSPE_SCORE_BUS), 16 MiB SDRAM, 8 MiB NOR Flash,
# 32 KiB internal SRAM, SPG290 PPU/TVE/LCD display (320x240 / 640x480 RGB555/RGB565/YUV422
# + tile/sprite layers), 16-channel PCM/ADPCM SPU + DAC FIFO, INTC, 6 timers, WDT, DMA,
# GPIO/dual 14-button controllers, UART/SPI/I2C, ISO-15693 RFID card reader (--card),
# and CD-ROM/IDE/ATAPI controller (ISO9660 / HYPER.EXE).
set(XSPE_MACHINE_NAME "Mattel HyperScan")
set(XSPE_MACHINE_MAKER "Mattel")
set(XSPE_MACHINE_KIND home)
xspe_machine_revisions(hyperscanhw ${CMAKE_CURRENT_LIST_DIR} ntsc)
set(XSPE_GUESTS score)
if(NOT DEFINED CACHE{XSPE_SCORE_MODEL})
    set(XSPE_SCORE_MODEL score7 CACHE STRING "S+core model: src/isa/score/model/<model>.lisp")
endif()
set(XSPE_SCORE_BUS ON)
set(XSPE_MACHINE_BASE dev/dev dev/soc/spg290)
set(XSPE_MACHINE_MODES hle lle)
set(XSPE_MACHINE_CPU score7)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
