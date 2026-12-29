# SPDX-License-Identifier: GPL-3.0-or-later
# A raw back end's connection between the thread that shows and one that pumps (oneconn.c), without a display.
# cmake -DCC=... -DRT=<resolute dir> -DT=<tests/window> -DOUT=dir
#       -DHOST=x11_raw|x11_raw_iouring|wayland_raw|wayland_raw_iouring -P oneconn.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT}/oneconn)
if(HOST MATCHES "^x11_raw")
    set(defs -DCTIL_WINDOW_X11 -DKIT_MODEL_WINDOW_DYNAMIC=1)
else()
    set(defs -DCTIL_WINDOW_WAYLAND)
endif()
string(TOUPPER ${HOST} name)
execute_process(COMMAND ${CC} -std=c99 -O2 -Wall -Wextra -Werror -DCTIL_PREFIX=t_ -DCTIL_WINDOW_HOST="${HOST}"
        ${defs} -DCTIL_WINDOW_${name} -DCTIL_WINDOW_NO_VULKAN -DCTIL_WIN_N=1 -I${RT}/common -I${RT}/window
        ${T}/oneconn.c ${RT}/window/window.c -pthread -o ${OUT}/oneconn/${HOST}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "oneconn.c (${HOST}): ${err}")
endif()
execute_process(COMMAND ${OUT}/oneconn/${HOST} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
message("${out}${err}")
if(NOT rc EQUAL 0 AND NOT rc EQUAL 77)
    message(FATAL_ERROR "oneconn (${HOST}): exit ${rc}")
endif()
