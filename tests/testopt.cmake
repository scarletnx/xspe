# SPDX-License-Identifier: GPL-3.0-or-later
# xspe_test_opt: the optimisation level of the C that ctil writes for a test program (tests/lowcmp.cmake,
# tests/present/gpu.cmake). Such a program is large and runs for a moment, so its compile is nearly all of its test's
# time, and -O2 takes two to three times as long as -O1 there. The tree's option names another level:
#   cmake -B build -DXSPE_TEST_OPT=-O2
# for the run that looks for what the full optimiser alone shows; tests/CMakeLists.txt hands it to each script with
# xspe_test_caches. A kept pass is kept for its level.
set(xspe_test_opt -O1)
if(XSPE_TEST_OPT)
    set(xspe_test_opt "${XSPE_TEST_OPT}")
endif()
if(NOT xspe_test_opt MATCHES "^-O[0-3sgz]$")
    message(FATAL_ERROR "XSPE_TEST_OPT=${xspe_test_opt} is no optimisation level (-O0, -O1, -O2, ...)")
endif()
