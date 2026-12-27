# SPDX-License-Identifier: GPL-3.0-or-later
# Identify xcc by --version. On most targets the compiler ID source names no
# vendor, so CMake falls back to this probe itself.
list(APPEND CMAKE_C_COMPILER_ID_VENDORS XCC)
set(CMAKE_C_COMPILER_ID_VENDOR_FLAGS_XCC --version)
set(CMAKE_C_COMPILER_ID_VENDOR_REGEX_XCC "^xcc \\(xspe\\)")
list(APPEND CMAKE_MODULE_PATH ${CMAKE_CURRENT_LIST_DIR})

# The Windows SDK profile defines __GNUC__ for the headers. CMake would select
# Windows-GNU and pass GNU ld options before trying the vendor probe.
if(NOT CMAKE_C_COMPILER_ID AND (CMAKE_HOST_WIN32 OR CMAKE_SYSTEM_NAME STREQUAL "Windows")
        AND CMAKE_C_COMPILER)
    get_filename_component(_xcc_name "${CMAKE_C_COMPILER}" NAME)
    if(_xcc_name MATCHES "^xcc([.]exe)?$")
        execute_process(COMMAND "${CMAKE_C_COMPILER}" --version OUTPUT_VARIABLE xcc_version
            ERROR_QUIET RESULT_VARIABLE xcc_status)
        if(xcc_status EQUAL 0 AND xcc_version MATCHES "${CMAKE_C_COMPILER_ID_VENDOR_REGEX_XCC}")
            set(CMAKE_C_COMPILER_ID XCC)
            set(CMAKE_C_COMPILER_ID_RUN TRUE)
        endif()
    endif()
    unset(_xcc_name)
endif()
