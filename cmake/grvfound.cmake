# SPDX-License-Identifier: GPL-3.0-or-later
# grvfound.cmake: <build>/gen/grvfound.lisp (XSPE_GRV_FOUND, src/files.cmake), the rules of grv.lisp's switch that the build
# finds and proves (src/core/grvfind.lisp, cmake/grvfind.lisp; docs/isel.md, "The rules of grv, found"). Every list of grv's
# files has it before grv.lisp; this step alone reads grv.lisp without it.
#
# A step of its own, before ctil: ctil's kernel planner is lowered from grv too (tools/ctil/CMakeLists.txt), so ctil2 runs it,
# and a cross build, which makes no ctil, has it from the ctil that it is given (tools/ctil/host.cmake).
if(NOT DEFINED XSPE_GEN_DIR)
    set(XSPE_GEN_DIR ${CMAKE_BINARY_DIR}/gen) # tools/ctil/host, a project without cmake/vklimits.cmake
endif()
file(MAKE_DIRECTORY ${XSPE_GEN_DIR})
set(XSPE_GRV_FOUND ${XSPE_GEN_DIR}/grvfound.lisp)
include(${CMAKE_CURRENT_LIST_DIR}/grvlisp.cmake)
set(grvfound_opts ${xspe_isplans_cache})
if(DEFINED xspe_ctil_rsp)
    list(APPEND grvfound_opts -DCTIL_OPTS=@${xspe_ctil_rsp}) # the search cache: the next tree with these kinds and rules has them
endif()
add_custom_command(OUTPUT ${XSPE_GRV_FOUND}
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil2> "-DINPUT=${XSPE_GRV_FOUND_IN}"
        -DSCRIPT=${PROJECT_SOURCE_DIR}/cmake/grvfind.lisp -DOUT=${XSPE_GRV_FOUND} ${grvfound_opts}
        -P ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
    DEPENDS ctil2 ${XSPE_GRV_FOUND_IN} ${xspe_ctil_rsp} ${PROJECT_SOURCE_DIR}/cmake/grvfind.lisp ${PROJECT_SOURCE_DIR}/cmake/isplans.cmake
        ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
    COMMENT "ctil: the rules that grv finds, each proved"
    VERBATIM)
add_custom_target(grv_found DEPENDS ${XSPE_GRV_FOUND})
