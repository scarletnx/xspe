# SPDX-License-Identifier: GPL-3.0-or-later
# Verifies the zero-SDL native macOS Lisp menu release row (macos) in tools/gui/src/release.cmake:
#   1. Emits C and .rsp files via xspe_xmb_release_macos
#   2. Checks menu.rsp names wincocoa.m, hidcoc.c, iokit.c, Cocoa/IOKit defines and frameworks, and zero SDL3/FreeType
#   3. Checks builder.rsp embeds the tools/gui git SHA and zero SDL3/FreeType
#   4. On macOS hosts (DARWIN=1), compiles xspe and xmbtools from the .rsp files and checks otool -L
# cmake -DSRC=... -DBIN=... -DCC=... -DOUT=... -DDARWIN=0|1 -P macos_release.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})

execute_process(COMMAND ${CMAKE_COMMAND} --build ${BIN} --target xspe_xmb_release_macos
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xspe_xmb_release_macos failed (${rc}):\n${out}${err}")
endif()

file(READ ${BIN}/xmb-macos/menu.rsp menu_rsp)
foreach(need "wincocoa\\.m" "hidcoc\\.c" "iokit\\.c" "-DCTIL_WINDOW_COCOA" "-DCTIL_COCOA_INPUT"
        "-DCTIL_IOKIT_PADS_ONLY" "-fno-objc-arc" "-fblocks" "-framework\nAppKit" "-framework\nIOKit")
    if(NOT menu_rsp MATCHES "${need}")
        message(FATAL_ERROR "xmb-macos/menu.rsp missing ${need}:\n${menu_rsp}")
    endif()
endforeach()
if(menu_rsp MATCHES "SDL3|freetype")
    message(FATAL_ERROR "xmb-macos/menu.rsp must not reference SDL3 or FreeType:\n${menu_rsp}")
endif()

file(READ ${BIN}/xmb-macos/builder.rsp builder_rsp)
if(builder_rsp MATCHES "SDL3|freetype")
    message(FATAL_ERROR "xmb-macos/builder.rsp must not reference SDL3 or FreeType:\n${builder_rsp}")
endif()
find_program(GIT_BIN git)
if(GIT_BIN)
    execute_process(COMMAND ${GIT_BIN} -C ${SRC} log -1 --format=%h -- tools/gui
        OUTPUT_VARIABLE gui_sha OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET RESULT_VARIABLE gui_sha_rc)
    if(gui_sha_rc EQUAL 0 AND gui_sha MATCHES "^[0-9a-f]+$")
        if(NOT builder_rsp MATCHES "-DGUI_VERSION=\\\\\"(r[0-9]+-)?${gui_sha}\\\\\"")
            message(FATAL_ERROR "xmb-macos/builder.rsp did not embed tools/gui git SHA ${gui_sha}:\n${builder_rsp}")
        endif()
    endif()
endif()

if(DARWIN)
    foreach(pair "xspe|menu.rsp" "xmbtools|builder.rsp")
        string(REPLACE "|" ";" p "${pair}")
        list(GET p 0 name)
        list(GET p 1 rsp)
        execute_process(COMMAND ${CC} -O1 "@${BIN}/xmb-macos/${rsp}" -o ${OUT}/${name}
            OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "compile ${OUT}/${name} from xmb-macos/${rsp} failed (${rc}):\n${out}${err}")
        endif()
    endforeach()
    find_program(OTOOL otool)
    if(OTOOL)
        execute_process(COMMAND ${OTOOL} -L ${OUT}/xspe ${OUT}/xmbtools
            OUTPUT_VARIABLE ot_out ERROR_VARIABLE ot_err RESULT_VARIABLE ot_rc)
        if(ot_rc EQUAL 0 AND ot_out MATCHES "SDL3|freetype")
            message(FATAL_ERROR "macOS release binaries must have zero SDL3/FreeType deps:\n${ot_out}")
        endif()
    endif()
endif()
