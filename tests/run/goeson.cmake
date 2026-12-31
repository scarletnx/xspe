# SPDX-License-Identifier: GPL-3.0-or-later
# A machine whose guest goes on after each run (src/run/machine.lisp: machine-rest, machine-window-ask,
# machine-clock-host-p; goeson.lisp, --goes-on): the run loop never bounds a run in time, gives the window to the
# drawing thread while the guest runs, and brings the machine to rest once, before what reads it as a whole (the
# end of a run, each answer of the control mode). Without the option nothing changes for the machine.
# cmake -DCTIL=... -DCC=... -DRT=<resolute dir> -DVKINC=... -DVKLIB=... -DINPUT="files" -DOUT=dir -P goeson.cmake
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --emit ${OUT}/goeson.c ${ctil_cache_args} -R ${host_res},vulkan ${ctil_prefix} ${INPUT}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed: ${err}")
endif()
set(flags -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter
    -Wno-unused-function -Wno-unused-but-set-variable ${cc_prefix} -include ${CMAKE_CURRENT_LIST_DIR}/pausewin.h)
xspe_cc_build(${OUT}/goeson${host_exe}
    FLAGS ${flags} ${host_inc} -I${RT}/vulkan -I${VKINC}
    SOURCES ${OUT}/goeson.c ${CMAKE_CURRENT_LIST_DIR}/pausewin.c ${host_src} ${RT}/vulkan/vulkan.c ${RT}/vulkan/present.c
    LINK ${VKLIB} ${host_libs})
# the same over a window that gives its events to the thread that opened it alone (CTIL_WIN_TAKER_OPENER: SDL, AppKit)
xspe_cc_build(${OUT}/goeson-opener${host_exe}
    FLAGS ${flags} -DCTIL_WIN_TAKER=1 ${host_inc} -I${RT}/vulkan -I${VKINC}
    SOURCES ${OUT}/goeson.c ${CMAKE_CURRENT_LIST_DIR}/pausewin.c ${host_src} ${RT}/vulkan/vulkan.c ${RT}/vulkan/present.c
    LINK ${VKLIB} ${host_libs})
# CASE: name | arguments | the control mode's commands, "" for none | the summary's line
#   goes-on: 20 runs; the first turn finds the machine at rest, the 20 after it do not; one rest, at the end
#   stands: every turn at rest, every run bounded by the pacer
#   limit: the second run comes to rest first, which counts past --insns: nothing is left, and the run ends there
#   control: two runs, so two rests, and the status between them sees the machine at rest
#   close: the window is asked to close beside a run that goes on. The drawing thread takes the event with its look and
#   the turn hears of it; where the events come to the opener alone (close-opener), the run loop's thread takes it, and
#   the drawing thread's next look sees it
#   pause: the user leaves the game and is back before the machine has come to rest: the run goes on, to its limit
foreach(case
        "goes-on|--goes-on;--frames;20||frames 20 insns 2007 rests 1 asked 20 limited 0 wrong 0"
        "stands|--frames;20||frames 20 insns 2000 rests 0 asked 0 limited 20 wrong 0"
        "limit|--goes-on;--rest-in-run;--insns;103||frames 2 insns 114 rests 2 asked 2 limited 0 wrong 0"
        "control|--goes-on;--control|run 3\nstatus\nrun 2\nstatus\nquit\n|frames 5 insns 514 rests 2 asked 5 limited 0 wrong 0"
        "close|--goes-on;--close-at;5;--frames;20||frames 5 insns 507 rests 1 asked 5 limited 0 wrong 0"
        "close-opener|--goes-on;--close-at;5;--frames;20||frames 6 insns 607 rests 1 asked 6 limited 0 wrong 0"
        "pause|--goes-on;--pause-at;5;--frames;20||frames 20 insns 2014 rests 2 asked 20 limited 0 wrong 0")
    string(REPLACE ";" "," case "${case}")
    string(REPLACE "|" ";" parts "${case}")
    list(GET parts 0 name)
    list(GET parts 1 args)
    list(GET parts 2 commands)
    list(GET parts 3 want)
    string(REPLACE "," ";" args "${args}")
    file(WRITE ${OUT}/commands.txt "${commands}")
    set(binary goeson)
    if(name MATCHES "-opener$")
        set(binary goeson-opener)
    endif()
    execute_process(COMMAND ${OUT}/${binary}${host_exe} --no-gpu ${args} image INPUT_FILE ${OUT}/commands.txt
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    message("${name}: exit ${rc}\n${out}${err}")
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${name}: the binary ended with status ${rc}")
    endif()
    if(NOT out MATCHES "goeson: ${want}\n")
        message(FATAL_ERROR "${name}: no line \"goeson: ${want}\"")
    endif()
endforeach()
