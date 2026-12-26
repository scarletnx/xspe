# SPDX-License-Identifier: GPL-3.0-or-later
# Mattel HyperScan machine files (src/sys/hyperscan/README.md):
# package & NTSC/PAL models, clocks & event slots, ISO-15693 RFID reader,
# dual 14-button+joystick HID pads, 29-bit KSEG0/KSEG1 bus map, PPU renderer,
# 16-ch SPU 48 kHz audio mixer, display hashing, ISO/ELF/Flash loader, and run loop.
if(NOT DEFINED XSPE_HYPERSCANHW_MODEL_FILES)
    xspe_machine_revisions(hyperscanhw ${CMAKE_CURRENT_LIST_DIR} ntsc)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_HYPERSCANHW_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/rfid.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pad.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/render.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audio.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
