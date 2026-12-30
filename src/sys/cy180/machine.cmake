# SPDX-License-Identifier: GPL-3.0-or-later
# CDC Cyber 180 Virtual State (src/sys/cy180/README.md): the 64-bit Cyber 180
# virtual-state central processor (src/isa/cy180, model cy180, XSPE_CY180_BUS ON),
# segmented 48-bit Process Virtual Address (PVA: 4-bit ring, 12-bit segment, 32-bit
# byte offset) MMU with ring brackets and 4 KiB page tables, console/maintenance
# channel MMIO (segment 15) and monitor syscall interface, and hex image loader.
# No GPU, no display: runs in the interpreter; lle is the only mode.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "CDC Cyber 180")
set(XSPE_MACHINE_MAKER "Control Data")
set(XSPE_MACHINE_KIND computer)
xspe_machine_revisions(cy180hw ${CMAKE_CURRENT_LIST_DIR} cy860)
set(XSPE_GUESTS cy180)
set(XSPE_CY180_MODEL cy180)
set(XSPE_CY180_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU cy180)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
