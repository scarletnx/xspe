# SPDX-License-Identifier: GPL-3.0-or-later
# Exercise the installed driver, away from the SDK and from the build directory.
cmake_minimum_required(VERSION 3.28)
set(bundle "${OUT}/installed tools")
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${bundle}")
file(COPY "${XCC}" DESTINATION "${bundle}")
get_filename_component(name "${XCC}" NAME)
set(cc "${bundle}/${name}")
set(source "${OUT}/test input.c")
set(obj "${OUT}/test output.o")

function(compile)
    file(REMOVE "${obj}")
    execute_process(COMMAND "${cc}" ${ARGN} -c "${source}" -o "${obj}" WORKING_DIRECTORY "${OUT}"
        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0 OR NOT EXISTS "${obj}")
        message(FATAL_ERROR "${ARGN} failed (${rc}): ${out}${err}")
    endif()
endfunction()

if(DEFINED PIN)
    if(CMAKE_HOST_UNIX)
        execute_process(COMMAND sh "${SRC}/tools/dist/win-sdk.sh" "${PIN}" "${ARCH}-w64-mingw32"
            "${bundle}/sdk" COMMAND_ERROR_IS_FATAL ANY)
    else()
        # The distribution helper is a shell script. Native Windows tests need no shell.
        set(root "${PIN}/${ARCH}-w64-mingw32")
        file(REAL_PATH "${root}/include" headers)
        file(COPY "${headers}/" DESTINATION "${bundle}/sdk/include" PATTERN "c++" EXCLUDE)
        file(COPY "${root}/lib/libkernel32.a" "${root}/lib/libws2_32.a" DESTINATION "${bundle}/sdk/lib")
    endif()
    file(WRITE "${source}" [=[
#include <winsock2.h>
#include <windows.h>
int main(void) { WSADATA data; return WSAStartup(0x202, &data) || !GetCurrentProcessId(); }
]=])
    set(hot "${OUT}/ctilrt_hot.c")
    file(WRITE "${hot}" [=[
#include "ctilrt.h"
CTIL_HOT_SECTION int xcc_hot_ok(void) { return 0; }
]=])
    set(rt "${SRC}/tools/ctil/resolute")
    set(flags -t ${ARCH}-win64 --os windows)
    foreach(input IN ITEMS "${source}" "${hot}" "${rt}/win32/win32.c")
        if(input STREQUAL "${hot}")
            list(APPEND flags -I "${rt}/common")
        elseif(input STREQUAL "${rt}/win32/win32.c")
            list(APPEND flags -I "${rt}/win32" -I "${rt}/unix" -I "${rt}")
        endif()
        file(REMOVE "${obj}")
        execute_process(COMMAND "${cc}" ${flags} -c "${input}" -o "${obj}" WORKING_DIRECTORY "${OUT}"
            RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
        if(NOT rc EQUAL 0 OR NOT EXISTS "${obj}")
            if(ARCH STREQUAL "aarch64" AND "${out}${err}" MATCHES "_mingw[.]h:.*a register variable with an asm label is not kept")
                list(APPEND fixed_register "${input}")
            else()
                message(FATAL_ERROR "${input} failed (${rc}): ${out}${err}")
            endif()
        endif()
    endforeach()
    if(fixed_register)
        message(STATUS "SKIP: ARM64 __fastfail needs a fixed w0 register in ${fixed_register}")
    endif()
    return()
endif()

file(MAKE_DIRECTORY "${bundle}/sdk/include" "${bundle}/sdk/lib" "${OUT}/user path")
file(WRITE "${bundle}/sdk/include/profile.h" "#define PROFILE 1\n")
file(WRITE "${OUT}/user path/profile.h" "#define PROFILE 2\n")
file(WRITE "${source}" [=[
#include <profile.h>
#if PROFILE != 1 || !defined(_WIN32) || !defined(_WIN64) || !defined(__xspe_cc__) || __GNUC__ != 13 || !defined(__GNUC_MINOR__)
#error missing Windows profile
#endif
#if !defined(__USE_MINGW_ANSI_STDIO) || __USE_MINGW_ANSI_STDIO
#error wrong stdio mode
#endif
int main(void) { return 0; }
]=])
compile(-t x86_64-win64)
compile(-t aarch64-win64)
compile(-t aarch64-aapcs --os windows)
file(WRITE "${source}" [=[
#include <profile.h>
#if !defined(_WIN32) || defined(_WIN64) || !defined(__GNUC__)
#error wrong 32-bit profile
#endif
int main(void) { return 0; }
]=])
compile(-t i386-win32)
file(WRITE "${source}" [=[
#include <profile.h>
#if PROFILE != 2 || __GNUC__ != 9 || defined(__GNUC_MINOR__)
#error driver defaults overrode user choices
#endif
int main(void) { return 0; }
]=])
compile(-t x86_64-win64 -isystem "${OUT}/user path" -D__GNUC__=9 -U__GNUC_MINOR__)
file(WRITE "${source}" [=[
#if __has_include(<profile.h>)
#error unexpected SDK
#endif
#if !defined(EXPECT_WIN) && (defined(_WIN32) || defined(__GNUC__) || defined(__USE_MINGW_ANSI_STDIO))
#error unexpected Windows profile
#endif
int main(void) { return 0; }
]=])
compile(-t x86_64-win64 -nostdinc -DEXPECT_WIN)
compile(-t x86_64-sysv --os linux)
compile(-t aarch64-darwin)
compile(-t i386-sysv --os none)

# An invalid archive exposes the exact path selected before cbcaot is needed.
function(library expected)
    execute_process(COMMAND "${cc}" ${ARGN} -lprofile "${source}" -o "${obj}" WORKING_DIRECTORY "${OUT}"
        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
    string(REPLACE "\\" "/" text "${out}${err}")
    string(FIND "${text}" "${expected}" found)
    if(rc EQUAL 0 OR found EQUAL -1)
        message(FATAL_ERROR "${ARGN}: expected ${expected}, got ${rc}: ${text}")
    endif()
endfunction()
file(WRITE "${bundle}/sdk/lib/libprofile.a" "sdk")
file(WRITE "${OUT}/user path/libprofile.a" "user")
library("sdk/lib/libprofile.a is not an archive" -t x86_64-win64)
library("user path/libprofile.a is not an archive" -t x86_64-win64 -L "${OUT}/user path")
library("cannot find libprofile" -t x86_64-win64 -nostdlib)
library("user path/libprofile.a is not an archive" -t x86_64-win64 -nostdlib -L "${OUT}/user path")
library("cannot find libprofile" -t x86_64-sysv --os linux)
