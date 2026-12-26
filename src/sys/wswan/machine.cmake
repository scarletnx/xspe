# SPDX-License-Identifier: GPL-3.0-or-later
# Bandai WonderSwan / WonderSwan Color / SwanCrystal (src/sys/wswan/README.md):
# NEC V30MZ 16-bit x86 at 3.072 MHz (src/isa/x86 IA-32 real mode), 16/64 KiB
# internal RAM, 1/2 KiB internal EEPROM, ASWAN/SPHINX 224x144 mono & 4096-colour
# PPU (SCR1/SCR2 + 128 sprites + windows + GDMA/SDMA), 4-ch wavetable/voice/sweep/
# noise + HyperVoice audio, and Bandai 2001/2003 cart/SRAM/EEPROM/RTC mapper.
set(XSPE_MACHINE_NAME "WonderSwan")
set(XSPE_MACHINE_MAKER "Bandai")
set(XSPE_MACHINE_KIND handheld)
# Hardware revisions (:role :machine): wswan, wscolor (default), swancrystal
xspe_machine_revisions(wswan ${CMAKE_CURRENT_LIST_DIR} wscolor)
set(XSPE_GUESTS x86)
set(XSPE_I386_BUS ON)
set(XSPE_I386_SYSTEM ON)
if(NOT DEFINED CACHE{XSPE_I386_MODELS})
    set(XSPE_I386_MODELS i486 CACHE STRING
        "i386 CPU models: src/isa/x86/ia32/model/<model>.lisp, a list, in load order")
endif()
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_I386_MODELS})
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
