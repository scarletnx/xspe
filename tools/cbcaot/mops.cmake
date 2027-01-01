# SPDX-License-Identifier: GPL-3.0-or-later
# Shared helper resolving a MOP-SOLVE ISA's flat, bus-free Lisp files (used by tools/cbcaot/CMakeLists.txt
# and tests/xcc/mop/tests.cmake). Independent of XSPE_MACHINE so a machine's bus/system/guest overlays
# never leak into build-time MOP-SOLVE or mop_table_/mop_run_ tests.

function(mop_isa_files out dir model)
    get_filename_component(b ${dir} NAME)
    string(TOUPPER ${b} u)
    # Suppress any machine-specific bus/system toggles in local function scope
    set(XSPE_${u}_BUS OFF)
    set(XSPE_${u}_SYSTEM OFF)
    if(b STREQUAL "ppc" OR b STREQUAL "mips" OR b STREQUAL "sh" OR b STREQUAL "m68k"
            OR b STREQUAL "hexagon" OR b STREQUAL "cris" OR b STREQUAL "cy180" OR b STREQUAL "microblaze"
            OR b STREQUAL "lm32" OR b STREQUAL "nios2" OR b STREQUAL "rx" OR b STREQUAL "score"
            OR b STREQUAL "tricore" OR b STREQUAL "v810")
        cmake_language(CALL xspe_${b}_files l ${model} OFF)
    elseif(b STREQUAL "ia32")
        # Bus- and system-free IA-32 description (mirrors tools/cbcaot/CMakeLists.txt xspe_cbcaot_x86_files)
        set(XSPE_X86_BUS OFF)
        set(XSPE_X86_SYSTEM OFF)
        set(XSPE_I386_BUS OFF)
        set(XSPE_I386_SYSTEM OFF)
        set(XSPE_GUESTS)
        set(XSPE_LISP)
        include(${PROJECT_SOURCE_DIR}/src/isa/x86/files.cmake)
        list(REMOVE_ITEM XSPE_I386 ${XSPE_I386_FEAT_LISP})
        list(TRANSFORM XSPE_I386 REPLACE "/ia32/model/[^/]+\\.lisp$" "/ia32/model/i686.lisp")
        set(l ${XSPE_I386} ${PROJECT_SOURCE_DIR}/src/isa/${dir}/guest.lisp)
    elseif(b STREQUAL "a32")
        # Bus- and wide-free AArch32 description using a57 model (independent of gba/3ds/vita/nx models)
        set(l ${XSPE_A32_FLAT})
        list(TRANSFORM l REPLACE "/a32/model/[^/]+\\.lisp$" "/a32/model/a57.lisp")
        list(REMOVE_DUPLICATES l)
    elseif(model AND COMMAND xspe_${b}_files)
        cmake_language(CALL xspe_${b}_files l ${model})
    else()
        set(l ${XSPE_${u}})
    endif()
    set(${out} "${l}" PARENT_SCOPE)
endfunction()
