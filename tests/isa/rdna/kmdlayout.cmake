# SPDX-License-Identifier: GPL-3.0-or-later
# Checks src/isa/rdna/kmd.lisp's structs, ioctl numbers and constants against system <drm/amdgpu_drm.h>.
# cmake -DCTIL=... -DCC=... "-DINPUT=..." -DOUT=dir -P kmdlayout.cmake
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../../caches.cmake)
if(NOT EXISTS /usr/include/drm/amdgpu_drm.h)
    message("SKIP: /usr/include/drm/amdgpu_drm.h is not installed")
    return()
endif()
file(MAKE_DIRECTORY ${OUT})
# the described header is Linux 6.16's or later: an older one has no userq_ip_mask, and the checks do not compile
file(WRITE ${OUT}/probe.c "#include <drm/drm.h>\n#include <drm/amdgpu_drm.h>\n"
    "int main(void) { return (int)sizeof(((struct drm_amdgpu_info_device *)0)->userq_ip_mask); }\n")
execute_process(COMMAND ${CC} -std=gnu11 -fsyntax-only ${OUT}/probe.c ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 AND err MATCHES "userq_ip_mask")   # any other fault of the probe fails below
    message("SKIP: <drm/amdgpu_drm.h> is older than kmd.lisp describes: it needs drm_amdgpu_info_device.userq_ip_mask "
        "(Linux 6.16): ${err}")
    return()
endif()
execute_process(COMMAND ${CTIL} --eval ${ctil_cache_args} ${INPUT} OUTPUT_FILE ${OUT}/kmdlayout.c ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil failed (${rc}): ${err}")
endif()
xspe_cc_build(${OUT}/kmdlayout
    FLAGS -std=gnu11 -Wall -Wextra -Werror
    SOURCES ${OUT}/kmdlayout.c)
execute_process(COMMAND ${OUT}/kmdlayout OUTPUT_VARIABLE out RESULT_VARIABLE rc)
message(STATUS "${out}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "src/isa/rdna/kmd.lisp differs from <drm/amdgpu_drm.h>:\n${out}")
endif()
