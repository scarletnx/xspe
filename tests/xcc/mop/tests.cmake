# SPDX-License-Identifier: GPL-3.0-or-later
# cbcaot_mop (docs/guides/executables.md).
# mop_table_NAME: each entry of tools/cbcaot/mops/NAME.lisp run on the ISA's own step function, as solve/NAME.lisp says.
# mop_solve_NAME: a target, not in `all`: the search again, into mops/NAME.lisp (some minutes to half an hour).
# mop_run_NAME: all.c and prog.c linked by xcc for the machine, then run where a runner is installed: uc.py with Python's
# `unicorn` module, qr.py with the machine's qemu-system; own.lisp, on the ISA's own step function, where neither has it.
set(mop_t ${CMAKE_CURRENT_LIST_DIR})
set(mop_d ${PROJECT_SOURCE_DIR}/tools/cbcaot)

# the files of the ISA in src/isa/DIR for MODEL, with no machine's bus
function(mop_isa_files out dir model)
    get_filename_component(b ${dir} NAME)
    if(b STREQUAL "ppc" OR b STREQUAL "mips")
        cmake_language(CALL xspe_${b}_files l ${model} OFF)
    elseif(b STREQUAL "ia32") # the build's one model, i386 or a later one that has i386's instructions
        set(l ${XSPE_I386} ${PROJECT_SOURCE_DIR}/src/isa/${dir}/guest.lisp)
    elseif(model AND COMMAND xspe_${b}_files)
        cmake_language(CALL xspe_${b}_files l ${model})
    else()
        string(TOUPPER ${b} u)
        set(l ${XSPE_${u}})
    endif()
    set(${out} "${l}" PARENT_SCOPE)
endfunction()

file(GLOB mop_solves CONFIGURE_DEPENDS ${mop_d}/solve/*.lisp)
foreach(f ${mop_solves})
    get_filename_component(n ${f} NAME_WE)
    file(READ ${f} text LIMIT 500)
    if(NOT text MATCHES "; isa: ([^ \n]+) ?([^\n]*)\n")
        message(FATAL_ERROR "${f}: no line with isa: DIR MODEL")
    endif()
    set(dir ${CMAKE_MATCH_1})
    set(model ${CMAKE_MATCH_2})
    mop_isa_files(files ${dir} "${model}")
    set(in ${XSPE_CORE} ${files} ${PROJECT_SOURCE_DIR}/src/rec/mopsolv.lisp)
    if(EXISTS ${mop_d}/mops/${n}.lisp)
        set(l ${in} ${PROJECT_SOURCE_DIR}/src/rec/mopcomp.lisp ${mop_d}/mops/${n}.lisp ${f})
        list(REMOVE_DUPLICATES l)
        add_test(NAME mop_table_${n} COMMAND ctil --eval ${l})
        set_tests_properties(mop_table_${n} PROPERTIES TIMEOUT 300)
    endif()
    set(mop_own_${n} ${in} ${PROJECT_SOURCE_DIR}/src/rec/mopcomp.lisp ${mop_d}/machs.lisp)
    list(REMOVE_DUPLICATES mop_own_${n})
    list(APPEND in ${f})
    list(REMOVE_DUPLICATES in)
    add_custom_target(mop_solve_${n}
        COMMAND ${CMAKE_COMMAND} "-DCMD=$<TARGET_FILE:ctil>;--eval;${in}" -DOUT=${mop_d}/mops/${n}.lisp -P ${mop_t}/solve.cmake
        DEPENDS ctil COMMENT "MOP-SOLVE: ${n}" VERBATIM)
endforeach()

# machine, target of xcc, runner: "uc", "own", or the qemu-system
set(mop_machines
    "tilepro|tilepro-sysv|own"
    "hppa64|hppa64-sysv|own"
    "s390|s390-sysv|uc"
    "mips64|mips-n64|uc"
    "ia64|ia64-sysv|own"
    "cy180|cy180-nosve|own|alone"
    "c6x|tic6x-eabi|own"
    "clipper|clipper-elf|own"
    "videocore|vc4-elf|own"
    "tilegx|tilegx-sysv|own"
    "epiphany|epiphany-elf|own"
    "h8300|h8300h-elf|own"
    "vax|vax-bsd|own"
    "bfin|bfin-elf|own"
    "la32|loongarch32-ilp32s|own"
    "ns32k|ns32k-elf|own"
    "amd29k|amd29k-elf|own"
    "i386|i386-sysv|uc"
    "mn10300|mn10300-elf|own"
    "score|score-elf|own"
    "crx|crx-elf|own"
    "nds32|nds32le-elf|own"
    "frv|frv-elf|own"
    "mep|mep-elf|own"
    "v810|v810-elf|own"
    "ft32|ft32-elf|own"
    "cris|cris-elf|own"
    "fr|fr-elf|own"
    "arc|arc-elf|own"
    "csky|csky-abiv2|own"
    "m32r|m32r-elf|own"
    "iq2000|iq2000-elf|own"
    "lm32|lm32-elf|own"
    "mipsel|mipsel-o32|uc" "m68k|m68k-sysv|uc" "ppc32|ppc32-sysv|uc" "arm|arm-aapcs|uc" "rv32|riscv32-ilp32|uc"
    "rv64|riscv64-lp64|uc" "sparc32|sparc-sysv|uc" "sh4|sh-elf|sh4" "la64|loongarch64-lp64d|loongarch64"
    "or1k|or1k-elf|or1k" "alpha|alpha-sysv|alpha" "microblaze|microblaze-elf|microblaze" "hppa32|hppa32-sysv|hppa"
    "s390x|s390x-sysv|uc" "nios2|nios2-elf|own" "sparc64|sparc64-sysv|uc"
    "microblazeel|microblazeel-elf|microblaze" "ppc64|ppc64-elfv2|ppc64" "xtensa|xtensa-call0|xtensa" "hexagon|hexagon-sysv|hexagon"
    "rx|rx-elf|own" "tricore|tricore-eabi|own")
if(TARGET cbcaot_mop)
    find_package(Python3 COMPONENTS Interpreter)
    if(Python3_Interpreter_FOUND AND NOT DEFINED XSPE_PY_UNICORN)
        execute_process(COMMAND ${Python3_EXECUTABLE} -c "import unicorn" RESULT_VARIABLE r OUTPUT_QUIET ERROR_QUIET)
        if(r EQUAL 0)
            set(r ON)
        else()
            set(r OFF)
        endif()
        set(XSPE_PY_UNICORN ${r} CACHE BOOL "Python has the module unicorn (tests/xcc/mop/uc.py)")
    endif()
    foreach(m ${mop_machines})
        string(REPLACE "|" ";" m "${m}")
        list(GET m 0 n)
        if(NOT EXISTS ${mop_d}/mops/${n}.lisp)
            continue() # not solved yet
        endif()
        list(GET m 1 target)
        list(GET m 2 how)
        list(LENGTH m alone) # a fourth word: all.c only
        math(EXPR alone "${alone} / 4")
        set(run)
        set(own)
        if(how STREQUAL "own")
            set(own ${mop_own_${n}})
        elseif(how STREQUAL "uc")
            if(XSPE_PY_UNICORN)
                set(run ${Python3_EXECUTABLE} ${mop_t}/uc.py)
            endif()
        elseif(Python3_Interpreter_FOUND)
            find_program(XSPE_QEMU_SYSTEM_${how} qemu-system-${how})
            if(XSPE_QEMU_SYSTEM_${how})
                set(run ${Python3_EXECUTABLE} ${mop_t}/qr.py ${n})
            endif()
        endif()
        add_test(NAME mop_run_${n}
            COMMAND ${CMAKE_COMMAND} -DXCC=$<TARGET_FILE:xcc> -DMOP=$<TARGET_FILE:cbcaot_mop> -DTARGET=${target} "-DRUN=${run}"
                -DCTIL=$<TARGET_FILE:ctil> -DNAME=${n} -DALONE=${alone} "-DOWN=${own}" -DSOLVE=${mop_d}/solve/${n}.lisp
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/mop_run_${n} -P ${mop_t}/run.cmake)
        set_tests_properties(mop_run_${n} PROPERTIES TIMEOUT 300)
    endforeach()
endif()
