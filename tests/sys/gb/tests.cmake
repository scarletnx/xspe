# SPDX-License-Identifier: GPL-3.0-or-later
# The Game Boy machine (src/sys/gb), in a build of it (XSPE_MACHINE=gb): the hardware on hand-made cases, its bus
# driven from the test with no CPU (gb_dev: the boot ROM's end state, the timer, the controllers, the PPU, the OAM
# DMA, the buttons, the serial port, the APU, against Pan Docs' values).
if(XSPE_MACHINE STREQUAL "gb")
    set(gb_t ${CMAKE_CURRENT_LIST_DIR})
    set(gb_lisp ${XSPE_CORE} ${XSPE_LIB} ${XSPE_GBSM83} ${XSPE_PSG} ${XSPE_GB})
    xspe_eval_test(gb_dev ${gb_lisp} ${gb_t}/dev.lisp)
    # the pad's solve onto the abstract HID state, its transform proved (hidpad.lisp)
    xspe_eval_test(gb_hidpad ${gb_lisp} ${XSPE_HID_PROVE} ${gb_t}/hidpad.lisp)
    # the APU's frames through the audio state to the reference host: their hash, and today's stream from them
    xspe_eval_test(gb_audio ${gb_lisp} ${gb_t}/audio.lisp)
endif()
