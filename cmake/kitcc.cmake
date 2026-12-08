# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_KIT_CC: the compiler of the kit's C (kit.c), docs/run.md "The kit's compiler". cc is the build's own
# C compiler (CMAKE_C_COMPILER). xcc is tools/xcc --native --exe, the kit's C to an image of the C bitcode, then
# tools/cbcaot, the image to an ELF object of its blocks, which links in kit.c's place with the runtime's
# library (cbcaot_lib) and the resolutes, which the build's C compiler still compiles (cmake/kitcc-aot.cmake).
# The binary keeps its name, so every test of the tree runs on it.
#
# xspe_kit_cc_check(CC BUILD_XCC PROCESSOR PLATFORM WIN32 COMPILER) stops the configure, naming the value given
# and what is accepted, where CC cannot build the kit. Run as a script it checks its -D values the same way
# (tests/xcc/kitcc.cmake):
#   cmake -DXSPE_KIT_CC=... [-DXSPE_BUILD_XCC=ON] -DPROCESSOR=x86_64 -DXSPE_PLATFORM=unix [-DWIN32=1]
#         -DCOMPILER=<path> -P cmake/kitcc.cmake
# xspe_kit_cc_aot(OUT PROCESSOR PLATFORM WIN32): OUT true where tools/cbcaot/CMakeLists.txt builds it, x86-64
# with the unix resolute (its object calls the host by SysV)
function(xspe_kit_cc_aot out processor platform win32)
    if(processor MATCHES "^(x86_64|AMD64|amd64)$" AND platform STREQUAL "unix" AND NOT win32)
        set(${out} ON PARENT_SCOPE)
    else()
        set(${out} OFF PARENT_SCOPE)
    endif()
endfunction()

function(xspe_kit_cc_check cc build_xcc processor platform win32 compiler)
    if(NOT cc STREQUAL "cc" AND NOT cc STREQUAL "xcc")
        message(FATAL_ERROR "XSPE_KIT_CC=${cc} is not one of: cc (the build's C compiler, ${compiler}), "
            "xcc (tools/xcc and tools/cbcaot)")
    endif()
    if(NOT cc STREQUAL "xcc")
        return()
    endif()
    if(NOT build_xcc)
        if(build_xcc STREQUAL "")
            set(given "XSPE_BUILD_XCC is OFF, its default")
        else()
            set(given "given ${build_xcc}")
        endif()
        message(FATAL_ERROR "XSPE_KIT_CC=xcc needs -DXSPE_BUILD_XCC=ON (${given})")
    endif()
    xspe_kit_cc_aot(aot "${processor}" "${platform}" "${win32}")
    if(NOT aot)
        set(on "")
        if(win32)
            set(on ", on Windows")
        endif()
        message(FATAL_ERROR "XSPE_KIT_CC=xcc needs tools/cbcaot, which builds on x86-64 with the unix resolute; "
            "this build is ${processor}, XSPE_PLATFORM=${platform}${on}")
    endif()
endfunction()

if(CMAKE_SCRIPT_MODE_FILE STREQUAL CMAKE_CURRENT_LIST_FILE)
    xspe_kit_cc_check("${XSPE_KIT_CC}" "${XSPE_BUILD_XCC}" "${PROCESSOR}" "${XSPE_PLATFORM}" "${WIN32}"
        "${COMPILER}")
    message(STATUS "XSPE_KIT_CC=${XSPE_KIT_CC}: taken")
    return()
endif()

set(XSPE_KIT_CC cc CACHE STRING "the compiler of the kit's C: cc (the build's C compiler) or xcc (tools/xcc and tools/cbcaot)")
set_property(CACHE XSPE_KIT_CC PROPERTY STRINGS cc xcc)
xspe_kit_cc_check("${XSPE_KIT_CC}" "${XSPE_BUILD_XCC}" "${CMAKE_SYSTEM_PROCESSOR}" "${XSPE_PLATFORM}" "${WIN32}"
    "${CMAKE_C_COMPILER}")
xspe_kit_cc_aot(xspe_kit_cc_aot_here "${CMAKE_SYSTEM_PROCESSOR}" "${XSPE_PLATFORM}" "${WIN32}")
