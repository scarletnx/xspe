# SPDX-License-Identifier: GPL-3.0-or-later
# Build the whole native Lisp Console OS GUI (tools/gui/src/) for LV2 with XSPE_GPU=rsx and run it
# headless on this build's PS3 kit for 3 frames: verifies exit 0, RSX hardware draws, zero CPU frame
# writes, zero TODO/unknown calls, and at least 2 rendered frames.
# cmake -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> -DLLD=<ld.lld> -DSRC=<source>
#       -DOUT=<dir> -DKIT=<PS3 kit> -DLISP_RSP=<template rsp> [-DFLASH=<dev_flash>] -P xmb_rsx.cmake
cmake_minimum_required(VERSION 3.28)
include(${SRC}/tools/lv2/lv2prog.cmake)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT}/fs/app_home ${OUT}/frames ${OUT}/data)
set(rt ${SRC}/tools/ctil/resolute)

# Minimal LV2 RSX build model matching XSPE_PLATFORM=lv2 XSPE_GPU=rsx XSPE_HOST_MEM_WINDOW=0x10000000.
file(WRITE ${OUT}/build.lisp
    ";;;; build.lisp - LV2 RSX test build model for lv2_xmb_rsx\n"
    "(in-package :core)\n"
    "(defmodel build :family build :role :build :machine :gba :cpu :arm7tdmi :mode :hle :modes (:hle)\n"
    "  :host-map :flat :mem-size 268435456 :mem-regions #x1 :host-space :wide :host-ram (:mib 200 :kit 36 :free 32)\n"
    "  :platform :lv2 :picture-pixels 38400 :sw-raster 0 :os :lv2 :input-host :lv2_pad :hid-paths ()\n"
    "  :features (:gpu-rsx))\n")

execute_process(COMMAND ${CMAKE_COMMAND} -DSRC=${SRC} -DGPU=rsx -DPLATFORM=lv2 -DWINDOW=lv2_rsx
        -DRSVG= -DOUT=${OUT} -P ${SRC}/tools/gui/src/program.cmake
    RESULT_VARIABLE rc ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "lv2_xmb_rsx: program.cmake failed (${rc}): ${err}")
endif()

file(READ ${LISP_RSP} rsp_text)
string(REPLACE "@XMB_OUT@" "${OUT}" rsp_text "${rsp_text}")
file(WRITE ${OUT}/xmb.rsp "${rsp_text}")

execute_process(COMMAND ${CTIL} ${CTIL_OPTS} --emit ${OUT}/xmb.c -R lv2,screen,rsx --prefix xmb @${OUT}/xmb.rsp
    RESULT_VARIABLE rc OUTPUT_VARIABLE ctil_out ERROR_VARIABLE ctil_err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "lv2_xmb_rsx: ctil --emit failed (${rc}):\n${ctil_out}${ctil_err}")
endif()

# Staging is the window's top sixteenth (0xF000000..0x10000000, matching tools/gui/src/CMakeLists.txt).
file(WRITE ${OUT}/lv2parts.h "#define CTIL_LV2_PARTS {0u,1u},{0xF000000u,16u}\n")
xspe_lv2_program(${OUT}/xmb.elf ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC}
    -DCTIL_PREFIX=xmb -DCTIL_ONE_THREAD -DCTIL_LV2_LISP_HOST -DCTIL_RSX_LV2 -DCTIL_WINDOW_LV2 -DCTIL_WINDOW_LV2_RSX
    -DCTIL_WINDOW_NO_VULKAN -DCTIL_AUDIO_NONE -DCTIL_MEM_WINDOW=0x10000000u -fno-builtin
    -I${OUT} -I${rt}/console -I${rt}/common -I${rt}/unix -I${rt}/screen -I${rt}/window -I${rt}/rsx
    -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable
    -- ${rt}/lv2/lv2.c ${rt}/lv2/lv2rt.c ${rt}/lv2/mathlv2.c ${rt}/lv2/scrlv2.c ${rt}/lv2/padlv2.c
    ${rt}/rsx/rsx.c ${rt}/window/winlv2.c ${rt}/window/lv2rsx.c ${OUT}/xmb.c)

set(flash)
if(FLASH)
    set(flash --flash ${FLASH})
endif()
execute_process(COMMAND ${CMAKE_COMMAND} -E env --unset=DISPLAY --unset=WAYLAND_DISPLAY XDG_DATA_HOME=${OUT}/data
        ${KIT} --headless --deterministic --audio none --input-dev none
        --fs-root ${OUT}/fs ${flash} --tty ${OUT}/tty.log --dump-frames ${OUT}/frames
        --frames 3 ${OUT}/xmb.elf
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 180)
file(WRITE ${OUT}/log.txt "${out}${err}")
set(tty "")
if(EXISTS ${OUT}/tty.log)
    file(READ ${OUT}/tty.log tty)
endif()
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "lv2_xmb_rsx: kit exited with ${rc}; see ${OUT}/log.txt\n${tty}")
endif()
set(combined "${out}${err}")
if(NOT combined MATCHES "draws [1-9][0-9]*")
    message(FATAL_ERROR "lv2_xmb_rsx: expected RSX draws > 0; see ${OUT}/log.txt\n${tty}")
endif()
if(NOT combined MATCHES "frames the CPU wrote 0")
    message(FATAL_ERROR "lv2_xmb_rsx: expected zero CPU-written frames; see ${OUT}/log.txt\n${tty}")
endif()
if(NOT combined MATCHES "todo calls 0, unknown calls 0")
    message(FATAL_ERROR "lv2_xmb_rsx: unexpected TODO or unknown calls; see ${OUT}/log.txt\n${tty}")
endif()
if(tty MATCHES "out of bounds|trap")
    message(FATAL_ERROR "lv2_xmb_rsx: guest fault in tty.log:\n${tty}")
endif()
file(GLOB frames "${OUT}/frames/*.ppm")
list(LENGTH frames nframes)
if(nframes LESS 2)
    message(FATAL_ERROR "lv2_xmb_rsx: expected at least 2 rendered frames, got ${nframes}; see ${OUT}/log.txt")
endif()
message("lv2_xmb_rsx: PASS (${nframes} frames)")
