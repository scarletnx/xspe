# SPDX-License-Identifier: GPL-3.0-or-later
# The checkout's commit, short, as the accessor xspe_commit_string() in OUT_C (a C file), which a window's
# title says (tools/ctil/resolute/vulkan/present.c's host_vkp_title_fact). Run at each build of the binary,
# since a commit needs no configure. The commit bytes live in the C file alone: OUT (the header) keeps the one
# prototype and has no commit in it, so a new commit recompiles that one C file and relinks, nothing else.
# Each file is written only when its bytes change. A tree with changes not committed says so with a + after
# it; no git, or no checkout: "no commit".
# cmake -DSRC=<checkout> -DOUT=<header.h> [-DOUT_C=<file.c>] -P commit.cmake
# Without OUT_C it is OUT with its .h suffix changed to .c.
cmake_minimum_required(VERSION 3.28)
find_package(Git QUIET)
set(commit "no commit")
if(GIT_FOUND)
    execute_process(COMMAND ${GIT_EXECUTABLE} -C ${SRC} rev-parse --short=7 HEAD
        OUTPUT_VARIABLE hash OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET RESULT_VARIABLE rc)
    if(rc EQUAL 0 AND hash MATCHES "^[0-9a-f]+$")
        set(commit ${hash})
        execute_process(COMMAND ${GIT_EXECUTABLE} -C ${SRC} status --porcelain --untracked-files=no
            OUTPUT_VARIABLE dirty OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET)
        if(NOT dirty STREQUAL "")
            string(APPEND commit "+")
        endif()
    endif()
endif()

if(NOT DEFINED OUT_C)
    if(OUT MATCHES "\\.h$")
        string(REGEX REPLACE "\\.h$" ".c" OUT_C "${OUT}")
    else()
        set(OUT_C "${OUT}.c")
    endif()
endif()
get_filename_component(_commit_header "${OUT}" NAME)

# the header never names the commit: its bytes are the same at every commit, so the TUs that include it stay
set(header_text "/* made by cmake/commit.cmake at each build: do not edit.
 * The commit string is in the .c file beside this header, so a new commit recompiles that one file. */
#ifndef XSPE_COMMIT_H
#define XSPE_COMMIT_H

const char *xspe_commit_string(void);

#endif
")
# a bracket template keeps the C quotes literal; the two @...@ fields are substituted after
set(c_text [==[/* made by cmake/commit.cmake at each build: do not edit */
#include "@COMMIT_HEADER@"

const char *xspe_commit_string(void)
{
    return "@COMMIT_VALUE@";
}
]==])
string(REPLACE "@COMMIT_HEADER@" "${_commit_header}" c_text "${c_text}")
string(REPLACE "@COMMIT_VALUE@" "${commit}" c_text "${c_text}")

function(xspe_commit_write path text)
    set(old "")
    if(EXISTS "${path}")
        file(READ "${path}" old)
    endif()
    if(NOT old STREQUAL text)
        file(WRITE "${path}" "${text}")
    endif()
endfunction()
xspe_commit_write("${OUT}" "${header_text}")
xspe_commit_write("${OUT_C}" "${c_text}")
