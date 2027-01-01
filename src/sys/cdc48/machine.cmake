# SPDX-License-Identifier: GPL-3.0-or-later
# CDC 1604 and 3000 series (src/sys/cdc48/README.md): multi-model mainframe
# covering the 48-bit CDC 1604 (32K core), 24-bit paged CDC 3300 (262K core,
# 16x2K Page Index File), and 48-bit banked CDC 3600 (262K 8-bank core, OB/IB,
# storage-protect bounds), with six concurrent buffered channels (XSPE_CDC48_IO
# OFF: src/sys/cdc48/io.lisp defines them), console typewriter, paper tape,
# card reader, OpenSIMH CDC peripherals, and octal core image loader.
# No GPU, no display: runs in the interpreter; lle is the only mode.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "CDC 1604 / 3000")
set(XSPE_MACHINE_MAKER "Control Data")
set(XSPE_MACHINE_KIND computer)
xspe_machine_revisions(cdc48hw ${CMAKE_CURRENT_LIST_DIR} m1604 m3300 m3600)
set(XSPE_GUESTS cdc48)
xspe_machine_models(cdc48 cdc1604 cdc3300 cdc3600 REQUIRE cdc1604 cdc3300 cdc3600)
set(XSPE_CDC48_IO OFF)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU cdc1604)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
