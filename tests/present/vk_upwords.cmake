# SPDX-License-Identifier: GPL-3.0-or-later
# Compile vk_upwords.c with the Vulkan resolute's present.c in it, as vk_compute_pool.cmake does, and run it. No device
# is opened.
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(plat_inc -I${RT}/unix -I${RT}/win32)
    set(plat_src ${RT}/win32/win32.c)
    set(plat_libs ${VKLIB} -lpthread)
    set(test_bin ${OUT}/vk_upwords.exe)
else()
    set(plat_inc -I${RT}/unix)
    set(plat_src ${RT}/unix/unix.c ${RT}/unix/media.c ${RT}/unix/oss.c)
    set(plat_libs ${VKLIB} -lm -pthread)
    set(test_bin ${OUT}/vk_upwords)
endif()
set(flags -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-parameter -Wno-unused-function ${cc_prefix})
execute_process(COMMAND ${CC} ${flags} -I${GEN} -I${RT}/common ${plat_inc} -I${RT}/vulkan -I${VKINC}
        ${T}/vk_upwords.c ${plat_src} ${RT}/vulkan/vulkan.c ${plat_libs} -o ${test_bin}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling vk_upwords failed: ${err}")
endif()
execute_process(COMMAND ${test_bin} WORKING_DIRECTORY ${OUT}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("${out}${err}")
if(NOT rc EQUAL 0 OR NOT out MATCHES "vk_upwords ok")
    message(FATAL_ERROR "vk_upwords failed (${rc})")
endif()
