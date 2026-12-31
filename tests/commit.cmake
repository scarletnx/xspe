# SPDX-License-Identifier: GPL-3.0-or-later
# cmake_commit: cmake/commit.cmake keeps the checkout's commit in a small C accessor (xspe_commit_string in
# xspe_commit.c) beside a stable header (xspe_commit.h). The header has no commit in it, so a new commit
# changes the C file alone: this test makes two commits in a temp git checkout and checks the header bytes
# stay the same while the C file follows the SHA and the dirty (+) marker, and that the accessor compiles.
# cmake -DSRC=<xspe> -DBIN=<dir> [-DCC=<cc> -DCC_ID=<id>] -P commit.cmake
cmake_minimum_required(VERSION 3.28)
if(NOT DEFINED SRC OR NOT DEFINED BIN)
    message(FATAL_ERROR "commit test: -DSRC=<xspe source> -DBIN=<work dir> is required")
endif()
set(COMMIT_SCRIPT ${SRC}/cmake/commit.cmake)
if(NOT EXISTS "${COMMIT_SCRIPT}")
    message(FATAL_ERROR "commit test: no ${COMMIT_SCRIPT}")
endif()
file(REMOVE_RECURSE "${BIN}")
file(MAKE_DIRECTORY "${BIN}")

find_package(Git QUIET)
if(NOT GIT_FOUND)
    message(FATAL_ERROR "commit test needs git")
endif()

# a git checkout with one commit; its short SHA is in sha
function(make_repo dir)
    file(REMOVE_RECURSE "${dir}")
    file(MAKE_DIRECTORY "${dir}")
    execute_process(COMMAND ${GIT_EXECUTABLE} init -q WORKING_DIRECTORY "${dir}" RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "git init failed in ${dir}")
    endif()
    execute_process(COMMAND ${GIT_EXECUTABLE} config user.email commit-test@example.com WORKING_DIRECTORY "${dir}")
    execute_process(COMMAND ${GIT_EXECUTABLE} config user.name "commit test" WORKING_DIRECTORY "${dir}")
    execute_process(COMMAND ${GIT_EXECUTABLE} config commit.gpgsign false WORKING_DIRECTORY "${dir}")
    file(WRITE "${dir}/f.txt" "one\n")
    execute_process(COMMAND ${GIT_EXECUTABLE} add f.txt WORKING_DIRECTORY "${dir}")
    execute_process(COMMAND ${GIT_EXECUTABLE} commit -q -m one WORKING_DIRECTORY "${dir}")
    execute_process(COMMAND ${GIT_EXECUTABLE} rev-parse --short=7 HEAD WORKING_DIRECTORY "${dir}"
        OUTPUT_VARIABLE sha OUTPUT_STRIP_TRAILING_WHITESPACE)
    set(sha "${sha}" PARENT_SCOPE)
endfunction()

# run commit.cmake for REPO into DIR, leaving DIR/xspe_commit.{h,c}
function(run_commit dir repo)
    file(MAKE_DIRECTORY "${dir}")
    execute_process(COMMAND ${CMAKE_COMMAND} -DSRC=${repo} -DOUT=${dir}/xspe_commit.h
            -DOUT_C=${dir}/xspe_commit.c -P ${COMMIT_SCRIPT}
        RESULT_VARIABLE rc ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "commit.cmake failed for ${repo}: ${err}")
    endif()
    if(NOT EXISTS "${dir}/xspe_commit.h" OR NOT EXISTS "${dir}/xspe_commit.c")
        message(FATAL_ERROR "commit.cmake did not write the header and the C file in ${dir}")
    endif()
endfunction()

set(repo "${BIN}/repo")
make_repo("${repo}")
set(sha1 "${sha}")

# first commit: the header names the accessor but not the SHA; the C file carries both
set(out1 "${BIN}/out1")
run_commit("${out1}" "${repo}")
file(READ "${out1}/xspe_commit.h" h1)
file(READ "${out1}/xspe_commit.c" c1)
if(NOT h1 MATCHES "xspe_commit_string")
    message(FATAL_ERROR "the header declares no xspe_commit_string: ${h1}")
endif()
if(h1 MATCHES "${sha1}")
    message(FATAL_ERROR "the header carries the commit ${sha1}; it must stay commit-free so present.c does not rebuild")
endif()
if(NOT c1 MATCHES "xspe_commit_string" OR NOT c1 MATCHES "return \"${sha1}\";")
    message(FATAL_ERROR "the C file does not return ${sha1}: ${c1}")
endif()

# a second run with nothing changed writes the same bytes
run_commit("${out1}" "${repo}")
file(READ "${out1}/xspe_commit.h" h1b)
file(READ "${out1}/xspe_commit.c" c1b)
if(NOT h1b STREQUAL h1 OR NOT c1b STREQUAL c1)
    message(FATAL_ERROR "a commit run with no change rewrote its files")
endif()

# a second commit: the C follows the new SHA, the header is byte-identical
file(WRITE "${repo}/f.txt" "two\n")
execute_process(COMMAND ${GIT_EXECUTABLE} add f.txt WORKING_DIRECTORY "${repo}")
execute_process(COMMAND ${GIT_EXECUTABLE} commit -q -m two WORKING_DIRECTORY "${repo}")
execute_process(COMMAND ${GIT_EXECUTABLE} rev-parse --short=7 HEAD WORKING_DIRECTORY "${repo}"
    OUTPUT_VARIABLE sha2 OUTPUT_STRIP_TRAILING_WHITESPACE)
set(out2 "${BIN}/out2")
run_commit("${out2}" "${repo}")
file(READ "${out2}/xspe_commit.h" h2)
file(READ "${out2}/xspe_commit.c" c2)
if(NOT h2 STREQUAL h1)
    message(FATAL_ERROR "the header changed with the commit; only xspe_commit.c may change")
endif()
if(NOT c2 MATCHES "return \"${sha2}\";")
    message(FATAL_ERROR "the C file does not return the new commit ${sha2}: ${c2}")
endif()

# a dirty tracked tree adds + to the C string, still with the same header
file(APPEND "${repo}/f.txt" "dirty\n")
set(out3 "${BIN}/out3")
run_commit("${out3}" "${repo}")
file(READ "${out3}/xspe_commit.c" c3)
file(READ "${out3}/xspe_commit.h" h3)
if(NOT c3 MATCHES "return \"${sha2}\\+\";")
    message(FATAL_ERROR "a dirty tree's C string is not ${sha2}+: ${c3}")
endif()
if(NOT h3 STREQUAL h1)
    message(FATAL_ERROR "the header changed for a dirty marker")
endif()

# a presenter asks for the accessor where the build says that it links it, not where the header is found: a test
# that compiles one with the kit's gen folder in reach has no xspe_commit.c
foreach(_p vulkan/present.c dx12/present.c metal/present.m)
    file(READ "${SRC}/tools/ctil/resolute/${_p}" _t)
    if(_t MATCHES "__has_include[^\n]*xspe_commit" OR NOT _t MATCHES "#ifdef XSPE_HAVE_COMMIT_C\n#include \"xspe_commit.h\"\n#endif")
        message(FATAL_ERROR "${_p} includes xspe_commit.h without XSPE_HAVE_COMMIT_C")
    endif()
endforeach()

# the accessor C compiles and links with a tiny caller (GCC/Clang only; the kit build covers the rest)
if(CC AND CC_ID MATCHES "GNU|Clang")
    file(WRITE "${BIN}/main.c"
        "const char *xspe_commit_string(void);\n#include <stdio.h>\nint main(void){const char *s=xspe_commit_string(); if(!s||!*s) return 2; fputs(s,stdout); return 0;}\n")
    execute_process(COMMAND ${CC} -I"${out2}" "${out2}/xspe_commit.c" "${BIN}/main.c" -o "${BIN}/commit-probe"
        RESULT_VARIABLE crc ERROR_VARIABLE cerr)
    if(NOT crc EQUAL 0)
        message(FATAL_ERROR "the accessor C did not compile/link: ${cerr}")
    endif()
    execute_process(COMMAND "${BIN}/commit-probe" OUTPUT_VARIABLE probe RESULT_VARIABLE prc)
    if(NOT prc EQUAL 0 OR NOT probe MATCHES "^${sha2}")
        message(FATAL_ERROR "the accessor probe printed '${probe}', expected ${sha2}(+)")
    endif()
endif()

message("cmake_commit: stable header, commit in xspe_commit.c, dirty +, accessor links")
