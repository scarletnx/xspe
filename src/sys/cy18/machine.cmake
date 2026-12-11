# SPDX-License-Identifier: GPL-3.0-or-later
# The Cyber 18 (src/sys/cy18/README.md): its processor (src/isa/cdc16, the model cy18; cdc1700
# for a 1700) running a core image, the 1711/1713 teletypewriter on the A/Q channel
# (XSPE_CDC16_IO OFF: main.lisp defines the channel). No GPU, no display, no HLE, no
# recompiler: the interpreter runs it, and lle is the only mode.
set(XSPE_GUESTS cdc16)
xspe_machine_models(cdc16 cy18)
set(XSPE_CDC16_IO OFF)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
