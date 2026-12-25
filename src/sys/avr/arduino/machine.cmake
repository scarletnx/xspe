# SPDX-License-Identifier: GPL-3.0-or-later
# Arduino (AVR) boards (src/sys/avr/arduino/README.md): ATmega328P (Uno,
# Duemilanove) and ATmega1280/2560 (Mega, Mega 2560) with Flash/SRAM/EEPROM,
# USART0..3, Timer0..5 and GPIO ports over src/isa/avr.
set(XSPE_MACHINE_NAME "Arduino (AVR)")
set(XSPE_MACHINE_MAKER "Arduino")
set(XSPE_MACHINE_KIND chip)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(arduino ${CMAKE_CURRENT_LIST_DIR} uno)
set(XSPE_GUESTS avr)
if(NOT DEFINED CACHE{XSPE_AVR_MODEL})
    set(XSPE_AVR_MODEL avrxmegau CACHE STRING "AVR model: src/isa/avr/model/<model>.lisp")
endif()
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU avrxmegau)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/io/gpio)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
