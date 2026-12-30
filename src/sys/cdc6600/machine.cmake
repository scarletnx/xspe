# SPDX-License-Identifier: GPL-3.0-or-later
# The CDC 6600 (src/sys/cyber/README.md): ten PPs (src/isa/cdc12, pp6000) and the
# central processor (src/isa/cdc60, cdc6600) around central memory, on the shared
# mainframe of src/sys/cyber (XSPE_MACHINE_BASE) with the 6600's model
# (model.lisp). The PPs' channel functions are the machine's (XSPE_CDC12_IO OFF).
# The machine has no firmware: the deadstart panel's words and the deadstart tape
# are the program, and hle, mle and lle are the same machine. Both processors run
# in their interpreters.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "CDC 6600")
set(XSPE_MACHINE_MAKER "Control Data")
set(XSPE_MACHINE_KIND computer)
xspe_machine_revisions(cyberhw ${CMAKE_CURRENT_LIST_DIR}/../cyber m6600)
set(XSPE_GUESTS cdc12 cdc60)
xspe_machine_models(cdc12 pp6000 REQUIRE pp6000)
xspe_machine_models(cdc60 cdc6600 REQUIRE cdc6600)
set(XSPE_CDC12_IO OFF)
set(XSPE_MACHINE_MODES hle mle lle)
set(XSPE_MACHINE_BASE sys/cyber)
set(XSPE_CYBER_MODEL ${CMAKE_CURRENT_LIST_DIR}/model.lisp)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/../cyber/show.lisp ${CMAKE_CURRENT_LIST_DIR}/../cyber/main.lisp)
