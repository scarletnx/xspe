# SPDX-License-Identifier: GPL-3.0-or-later
# The CDC Cyber 170-865 / 875 in 170 state (src/sys/cy865/README.md): twenty PPs
# (src/isa/cdc12, pp170) and the 865 central processor (src/isa/cdc60, cyber865:
# 21-bit RA/FL, RX/WX, microsecond clock 016, nowrap) on the shared mainframe of
# src/sys/cyber (XSPE_MACHINE_BASE) with the 865's model (model.lisp), SCR model
# bits on channels 16/36, and the 800-series maintenance channel on channel 17.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "CDC Cyber 170-865")
set(XSPE_MACHINE_MAKER "Control Data")
set(XSPE_MACHINE_KIND computer)
xspe_machine_revisions(cyberhw ${CMAKE_CURRENT_LIST_DIR}/../cyber cy865)
set(XSPE_GUESTS cdc12 cdc60)
xspe_machine_models(cdc12 pp170 REQUIRE pp170)
xspe_machine_models(cdc60 cyber865 REQUIRE cyber865)
set(XSPE_CDC12_IO OFF)
set(XSPE_MACHINE_MODES hle mle lle)
set(XSPE_MACHINE_CPU cyber865)
set(XSPE_MACHINE_BASE sys/cyber)
set(XSPE_CYBER_MODEL ${CMAKE_CURRENT_LIST_DIR}/model.lisp)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/../cyber/show.lisp ${CMAKE_CURRENT_LIST_DIR}/../cyber/main.lisp)
