# SPDX-License-Identifier: GPL-3.0-or-later
# The PCs (src/sys/pc), in a build of them (XSPE_MACHINE=pc):
# - pc_list: the build's rows; pc_refuse: a PC without firmware says so;
# - pc_xt: a ROM of this project's own on the generic XT, where the build has it: the 8086 or 80186 by what the ROM
#   finds, the CGA's text;
# - pc_boards: every PC of the build whose firmware XSPE_PC_ROMS has (86Box's ROM set, the user's): the level it
#   reaches against docs/systems/pcs.md's. Without XSPE_PC_ROMS there is no such test.
set(XSPE_PC_ROMS "" CACHE PATH "86Box's ROM set, for the tests of real PCs' firmware (default: none, no such test)")
if(XSPE_MACHINE STREQUAL "pc" AND TARGET ${XSPE_PREFIX} AND XSPE_KIT_RUNS)
    list(GET XSPE_PC_MODELS 0 pc_first)
    list(GET XSPE_I386_MODELS 0 pc_cpu)
    add_test(NAME pc_list COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --list-models)
    set_tests_properties(pc_list PROPERTIES PASS_REGULAR_EXPRESSION "[a-z0-9_]+\\|[^|]+\\|" TIMEOUT 60)
    add_test(NAME pc_refuse COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --board 0)
    set_tests_properties(pc_refuse PROPERTIES PASS_REGULAR_EXPRESSION "no firmware|does not go|does not have" TIMEOUT 60)
    find_package(Python3 COMPONENTS Interpreter QUIET)
    if(Python3_Interpreter_FOUND)
        set(pc_out ${CMAKE_CURRENT_BINARY_DIR}/pc)
        add_test(NAME pc_mkrom COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/mkrom.py ${pc_out})
        set_tests_properties(pc_mkrom PROPERTIES FIXTURES_SETUP pc_rom)
        if((XSPE_PC_MODELS STREQUAL "all" OR "genxt" IN_LIST XSPE_PC_MODELS) AND pc_cpu MATCHES "^i80(8|18)6$")
            set(pc_want "FSPOK")
            if(pc_cpu STREQUAL "i80186")
                set(pc_want "F-POK")
            endif()
            add_test(NAME pc_xt COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 10
                --model genxt --roms ${pc_out} --text)
            set_tests_properties(pc_xt PROPERTIES FIXTURES_REQUIRED pc_rom PASS_REGULAR_EXPRESSION "\\| ${pc_want}"
                TIMEOUT 60)
        endif()
        if(XSPE_PC_ROMS)
            add_test(NAME pc_boards COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_LIST_DIR}/boards.py
                --kit $<TARGET_FILE:${XSPE_PREFIX}> --cpu ${pc_cpu} --roms ${XSPE_PC_ROMS} --work ${pc_out}
                --check ${PROJECT_SOURCE_DIR}/docs/systems/pcs.md)
            set_tests_properties(pc_boards PROPERTIES FIXTURES_REQUIRED pc_rom TIMEOUT 300)
        endif()
    endif()
endif()
