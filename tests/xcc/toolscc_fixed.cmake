# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_TOOLS_CC=xcc (cmake/toolscc.cmake): SECOND, the xcc that FIRST made, compiles a part of xcc's own C (GEN/xcc_p0.c), the
# unix resolute and the C library to the same bytes as FIRST, which the build's C compiler made.
# cmake -DFIRST=<xcc_cc> -DSECOND=<xcc> -DSRC=<tree> -DGEN=<build>/tools/xcc -DOUT=<dir> -P toolscc_fixed.cmake
cmake_minimum_required(VERSION 3.28)
file(GLOB libc ${SRC}/tools/xcc/libc/*.c ${SRC}/src/os/*/libc/*.c)
list(SORT libc)
set(res ${SRC}/tools/ctil/resolute)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
foreach(which FIRST SECOND)
    execute_process(COMMAND ${${which}} --native --exe ${OUT}/${which}.img -DCTIL_PREFIX=xcc "-DCTIL_ENV_PREFIX=\"XCC_\""
            -I${GEN} -I${res}/common -I${res}/unix -include ${SRC}/tools/xcc/xcc_paths.h
            ${GEN}/xcc_p0.c ${res}/unix/unix.c ${res}/unix/media.c ${libc}
        RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${${which}} --native --exe ended with ${rc}:\n${text}")
    endif()
    file(SIZE ${OUT}/${which}.img size_${which})
    file(SHA256 ${OUT}/${which}.img sum_${which})
endforeach()
if(NOT sum_FIRST STREQUAL sum_SECOND)
    message(FATAL_ERROR "two images of one program:\n  ${size_FIRST} bytes by ${FIRST}\n  ${size_SECOND} bytes by ${SECOND}")
endif()
message(STATUS "${size_FIRST} bytes, the same by both")
