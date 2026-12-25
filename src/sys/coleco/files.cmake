# SPDX-License-Identifier: GPL-3.0-or-later
# ColecoVision hardware around its Zilog Z80 CPU (src/sys/coleco/README.md):
# SGM AY-3-8910 PSG (dev/audio/ay8910), hardware revisions (model/*.lisp),
# NTSC/PAL clocks & memory regions (sched.lisp), SN76489 + AY-3-8910 48 kHz audio
# (audio.lisp), memory map, SGM/MegaCart/controller/spinner & Z80 bus hooks
# (mem.lisp), cartridge & BIOS loader (cart.lisp), 256x192 picture hashing
# (present.lisp), and cycle-accurate scanline / VBlank NMI / spinner IRQ loop (loop.lisp).
if(NOT DEFINED XSPE_COLECO_MODEL_FILES)
    xspe_machine_revisions(coleco ${CMAKE_CURRENT_LIST_DIR} coleco-ntsc)
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../dev/audio/ay8910/files.cmake)
list(REMOVE_DUPLICATES XSPE_LISP)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_COLECO_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audio.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cart.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
