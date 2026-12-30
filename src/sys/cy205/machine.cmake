# SPDX-License-Identifier: GPL-3.0-or-later
# CDC Cyber 200 Model 205 (src/sys/cy205/README.md): the STAR-100 lineage 64-bit
# scalar and memory-to-memory vector processor (src/isa/cy200, model cy205,
# XSPE_CY200_BUS ON), 256 x 64-bit register file, bit-addressed 64-bit word memory
# with 4 KiB page tables, station processor channel / console I/O (virtual page 240)
# and monitor EXJ interface, and hex parcel/word loader.
# No GPU, no display: runs in the interpreter; lle is the only mode.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "CDC Cyber 205")
set(XSPE_MACHINE_MAKER "Control Data")
set(XSPE_MACHINE_KIND computer)
xspe_machine_revisions(cy205hw ${CMAKE_CURRENT_LIST_DIR} cy205_2p)
set(XSPE_GUESTS cy200)
set(XSPE_CY200_MODEL cy205)
set(XSPE_CY200_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU cy205)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
