# SPDX-License-Identifier: GPL-3.0-or-later
# ctil built by xcc (#967) lowers this tree's machine (ARGS, the kit.c command's own, with XSPE_SEARCH_CACHE=SEARCH) to
# OUT/kit.c, which must be KITC, the build's kit.c that the build's ctil wrote, byte for byte; on a difference the
# sizes and the first lines that differ are said. One worker and no run cache: a cached run would give the stored C
# without lowering, and the workers' fork is the unix path that ctil by xcc leaves out (#967 item 8).
# cmake -DCTIL=... -DKITC=... -DOUT=dir -DSEARCH=dir "-DARGS=..." -P ctilkit.cmake
file(MAKE_DIRECTORY ${OUT})
set(ENV{XSPE_SEARCH_CACHE} "${SEARCH}")
unset(ENV{CTIL_WORKERS})
execute_process(COMMAND ${CTIL} --emit ${OUT}/kit.c ${ARGS}
    RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil by xcc ended with ${rc}:\n${out}${err}")
endif()
file(SIZE ${KITC} want)
file(SIZE ${OUT}/kit.c got)
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${KITC} ${OUT}/kit.c RESULT_VARIABLE same)
if(NOT same EQUAL 0)
    file(STRINGS ${KITC} a)
    file(STRINGS ${OUT}/kit.c b)
    list(LENGTH a na)
    list(LENGTH b nb)
    set(i 0)
    set(where "")
    while(i LESS na AND i LESS nb)
        list(GET a ${i} la)
        list(GET b ${i} lb)
        if(NOT la STREQUAL lb)
            math(EXPR n "${i} + 1")
            set(where "first difference at line ${n}:\n  build's: ${la}\n  xcc's:   ${lb}")
            break()
        endif()
        math(EXPR i "${i} + 1")
    endwhile()
    message(FATAL_ERROR "${OUT}/kit.c (${got} bytes) differs from ${KITC} (${want} bytes); ${where}")
endif()
message(STATUS "ctil by xcc: ${got} bytes of kit C, the build's own")
