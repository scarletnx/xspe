# SPDX-License-Identifier: GPL-3.0-or-later
# CDC 6000 and Cyber 170 series (src/sys/cyber/README.md): multi-model mainframe
# covering the Cyber 175 (20 PPs, cyber175 CP, SCR, 679 tape), CDC 6600 (10 PPs,
# cdc6600 CP, 669 tape), and Cyber 170-865 (20 PPs, cyber865 CP, 865 SCR + ch 17
# maintenance channel, 679 tape). The PPs' channel functions are the machine's
# (XSPE_CDC12_IO OFF). The machine has no firmware: the deadstart panel's words
# and the deadstart tape are the program, and hle, mle and lle are the same
# machine. Both processors run in their interpreters.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "CDC 6000 / Cyber 170")
set(XSPE_MACHINE_MAKER "Control Data")
set(XSPE_MACHINE_KIND computer)
xspe_machine_revisions(cyberhw ${CMAKE_CURRENT_LIST_DIR} cy175 m6600 cy865)
set(XSPE_GUESTS cdc12 cdc60)
xspe_machine_models(cdc12 pp170 pp6000 REQUIRE pp170 pp6000)
xspe_machine_models(cdc60 cyber175 cdc6600 cyber865 REQUIRE cyber175 cdc6600 cyber865)
set(XSPE_CDC12_IO OFF)
set(XSPE_MACHINE_MODES hle mle lle)
set(XSPE_MACHINE_CPU cyber175)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
