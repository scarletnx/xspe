# SPDX-License-Identifier: GPL-3.0-or-later
# Mattel Intellivision hardware around its GI CP1610 CPU (src/sys/intv/README.md):
# hardware revisions (model/*.lisp), NTSC/PAL clocks & state (sched.lisp),
# dual AY-3-8914 PSG 48 kHz audio (audio.lisp), AY-3-8900 STIC 160x192 video &
# collision engine (stic.lisp), 16-bit word memory map & hand controllers (mem.lisp),
# .int/.bin/.rom cartridge & EXEC/GROM loaders (cart.lisp), picture hashing
# (present.lisp), and VBlank INTRM frame loop (loop.lisp).
if(NOT DEFINED XSPE_INTV_MODEL_FILES)
    xspe_machine_revisions(intv ${CMAKE_CURRENT_LIST_DIR} intv)
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../core/soundchip.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_INTV_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audio.lisp
    ${CMAKE_CURRENT_LIST_DIR}/stic.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cart.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
