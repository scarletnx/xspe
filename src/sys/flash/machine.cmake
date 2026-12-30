# SPDX-License-Identifier: GPL-3.0-or-later
# Flash Player (src/sys/flash/README.md): supports both AVM1 (SWF 3..8+)
# and AVM2 (ABC v46.16, SWF 9+). Headless script VM; no vector GPU/display
# list yet.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "Adobe Flash Player")
set(XSPE_MACHINE_MAKER "Adobe")
set(XSPE_MACHINE_KIND program)
set(XSPE_GUESTS avm1 avm2)
set(XSPE_MACHINE_INTERP ON)
set(XSPE_MACHINE_MODES hle lle)
set(XSPE_MACHINE_AREAS sys/flash/hle)
set(XSPE_MACHINE_HLE_AREAS sys/flash/hle)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
