# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_KIT_CC (cmake/kitcc.cmake, docs/run.md "The kit's compiler"): each value it refuses, refused with the
# value given and what it takes (kitcc_refuse.cmake), each with a value that is not the default; and xcc taken
# where it builds. Script runs: no build of the kit, no xcc needed.
set(kitcc_run ${CMAKE_COMMAND} -DSCRIPT=${PROJECT_SOURCE_DIR}/cmake/kitcc.cmake)
set(kitcc_check -P ${CMAKE_CURRENT_LIST_DIR}/kitcc_refuse.cmake)
set(kitcc_x86 "-DPROCESSOR=x86_64|-DXSPE_PLATFORM=unix|-DCOMPILER=/usr/bin/cc")
string(CONCAT kitcc_said "XSPE_KIT_CC=gcc is not one of: cc (the build's C compiler, /usr/bin/cc), "
    "xcc (tools/xcc and tools/cbcaot)")
add_test(NAME kit_cc_unknown
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=gcc|${kitcc_x86}" "-DEXPECT=${kitcc_said}" ${kitcc_check})
add_test(NAME kit_cc_no_xcc
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DXSPE_BUILD_XCC=OFF|${kitcc_x86}"
        "-DEXPECT=XSPE_KIT_CC=xcc needs -DXSPE_BUILD_XCC=ON (given OFF)" ${kitcc_check})
string(CONCAT kitcc_said "XSPE_KIT_CC=xcc needs tools/cbcaot, which builds on x86-64 with the unix resolute"
    "|this build is aarch64, XSPE_PLATFORM=unix")
add_test(NAME kit_cc_no_cbcaot
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DXSPE_BUILD_XCC=ON|-DPROCESSOR=aarch64|-DXSPE_PLATFORM=unix"
        "-DEXPECT=${kitcc_said}" ${kitcc_check})
add_test(NAME kit_cc_taken
    COMMAND ${kitcc_run} "-DARGS=-DXSPE_KIT_CC=xcc|-DXSPE_BUILD_XCC=ON|${kitcc_x86}" ${kitcc_check})
