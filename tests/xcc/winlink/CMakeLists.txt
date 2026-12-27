# SPDX-License-Identifier: GPL-3.0-or-later
cmake_minimum_required(VERSION 3.28)
include("${SRC}/cmake/xccid.cmake")
project(winlink C)
if(NOT CMAKE_C_COMPILER_ID STREQUAL "XCC")
    message(FATAL_ERROR "Expected XCC, got ${CMAKE_C_COMPILER_ID}")
endif()
include("${SRC}/cmake/xcc-win.cmake")
add_executable(winlink ${OBJECTS})
set_target_properties(winlink PROPERTIES LINKER_LANGUAGE C OUTPUT_NAME "${NAME}"
    RUNTIME_OUTPUT_DIRECTORY "${CMAKE_BINARY_DIR}/..")
target_link_libraries(winlink PRIVATE ${xspe_win_${PROFILE}})
