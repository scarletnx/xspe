# SPDX-License-Identifier: GPL-3.0-or-later
# A PS3's window, its pad and its sound (show.c over tools/ctil/resolute), run headless in the PS3 kit of
# this build with the pad of show.pad: each picture it shows is a frame of the kit, all different, and the last is the
# one kept here, the box where the pad took it.
# cmake -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> -DLLD=<ld.lld> -DSRC=<source> -DOUT=<dir> -DKIT=<PS3 kit>
#       [-DFLASH=<a PS3's dev_flash>] [-DQUIET=<periods> -DPACE=<periods>] -P show.cmake
# QUIET: the program shows a picture in every PACE periods of the display, then nothing for QUIET of them. The window has to
# learn that pace from two gaps and then show no picture twice, but for the last: that one comes again in nearly each period
# once twice the pace has gone by, to the end, whether the system's menu is opened, closed or neither. A PACE of more than 32
# periods is none (winlv2.c, LW_LATE_SHARE): each picture comes again from two periods on
cmake_minimum_required(VERSION 3.28)
include(${SRC}/tools/lv2/lv2prog.cmake)
set(pictures 24)
set(rare FALSE)
set(wait 2) # periods with no picture of the program, before the last one comes again
if(PACE GREATER 32)
    set(rare TRUE)
    set(pictures 4)
elseif(PACE)
    math(EXPR wait "2 * ${PACE}")
endif()
set(last cf54bd56f68d468d841123039482d9155c37b336c02a69264824447344621a9c)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT}/fs ${OUT}/frames)
set(rt ${SRC}/tools/ctil/resolute)
file(WRITE ${OUT}/lv2parts.h "#define CTIL_LV2_PARTS {0u,1u}\n")
set(quiet)
if(QUIET)
    set(quiet -DSHOW_QUIET=${QUIET} -DSHOW_PERIODS=${PACE})
endif()
xspe_lv2_program(${OUT}/show.elf ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC}
    -DCTIL_PREFIX=kit -DCTIL_ONE_THREAD -DCTIL_WINDOW_LV2 -DCTIL_WINDOW_NO_VULKAN
    -DCTIL_AUDIO_LV2_AUDIO
    -DCTIL_MEM_WINDOW=0x100000u -DSHOW_PICTURES=${pictures} ${quiet} -fno-builtin -I${rt}/console -I${rt}/common -I${rt}/unix
    -- ${rt}/lv2/lv2.c ${rt}/lv2/lv2rt.c ${rt}/lv2/scrlv2.c ${rt}/lv2/padlv2.c ${rt}/lv2/audlv2.c
    ${rt}/window/winlv2.c ${rt}/window/lv2rsx.c
    ${CMAKE_CURRENT_LIST_DIR}/show.c)
set(flash)
if(FLASH)
    set(flash --flash ${FLASH})
endif()
execute_process(COMMAND ${CMAKE_COMMAND} -E env --unset=DISPLAY --unset=WAYLAND_DISPLAY XDG_DATA_HOME=${OUT}/data
        ${KIT} --headless --deterministic --audio none --input-dev none --pad-script ${CMAKE_CURRENT_LIST_DIR}/show.pad
        --fs-root ${OUT}/fs ${flash} --tty ${OUT}/tty.log
        --dump-frames ${OUT}/frames ${OUT}/show.elf
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 100)
file(WRITE ${OUT}/log.txt "${out}${err}")
set(tty "")
if(EXISTS ${OUT}/tty.log)
    file(READ ${OUT}/tty.log tty)
endif()
if(NOT rc EQUAL 0 OR NOT "${out}${err}" MATCHES "process exit 0\n" OR NOT tty MATCHES "show: PASS\n")
    message(FATAL_ERROR "the program did not end well (${rc}); see ${OUT}/log.txt\n${tty}")
endif()
file(GLOB frames ${OUT}/frames/*.ppm)
set(sums)
foreach(f ${frames})
    file(SHA256 ${f} s)
    list(APPEND sums ${s})
endforeach()
list(LENGTH frames n)
list(REMOVE_DUPLICATES sums)
list(LENGTH sums d)
# one more than asked for comes before the window is closed and opened again. A console does not show the first flip
# (src/isa/rsx/README.md, "When a flip is shown"), which is that one
set(shown ${pictures})
if(tty MATCHES "a flip was not done")
    message(FATAL_ERROR "a flip was not done:\n${tty}")
endif()
if(QUIET)
    # how often each picture came, one after the other
    set(times)
    set(before)
    set(t 0)
    foreach(f ${frames})
        file(SHA256 ${f} now)
        if(before AND NOT now STREQUAL before)
            list(APPEND times ${t})
            set(t 0)
        endif()
        math(EXPR t "${t} + 1")
        set(before ${now})
    endforeach()
    list(LENGTH times n)
    math(EXPR n "${n} + 1")
    math(EXPR again "${t} - 1")
    math(EXPR most "${QUIET} - ${wait} + 1")
    math(EXPR least "(${QUIET} - ${wait}) * 9 / 10")
    message("${n} pictures, one in ${PACE} periods, came ${times} times, and the last ${again} times more in ${QUIET} periods")
    if(NOT n EQUAL shown OR NOT d EQUAL shown)
        message(FATAL_ERROR "${shown} pictures to be shown gave ${n}, ${d} of them different (${OUT}/frames)")
    endif()
    # each but the last: once, when the pace is known, which takes two gaps of a pace that is not the display's
    set(from 1)
    set(to 1)
    if(rare)
        math(EXPR from "(${PACE} - ${wait}) * 9 / 10")
        set(to ${PACE})
    elseif(PACE GREATER 1)
        list(SUBLIST times 2 -1 times)
    endif()
    foreach(t ${times})
        if(t LESS from OR t GREATER to)
            message(FATAL_ERROR "a picture came ${t} times, ${from} to ${to} awaited (${OUT}/frames)")
        endif()
    endforeach()
    if(again LESS least OR again GREATER most)
        message(FATAL_ERROR "in ${QUIET} periods with no picture of the program the last one came again ${again} times, ${least} to ${most} awaited (${OUT}/frames)")
    endif()
elseif(NOT n EQUAL shown OR NOT d EQUAL shown)
    message(FATAL_ERROR "${pictures} pictures, ${shown} of them to be shown, gave ${n} frames, ${d} of them different (${OUT}/frames)")
endif()
list(GET sums -1 s)
# (the pads' script goes by the frames, and a slow program has some of the same picture before its pace is known)
if(NOT s STREQUAL last AND NOT PACE GREATER 1)
    message(FATAL_ERROR "the last frame is not the one kept: ${s}, awaited ${last} (${OUT}/frames)")
endif()
message("${tty}PASS")
