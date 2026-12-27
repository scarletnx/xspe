# SPDX-License-Identifier: GPL-3.0-or-later
# CTest's skip expression takes precedence over a nonzero exit. Emit it only
# after the generator, golden comparisons and all available validators succeed.
cmake_minimum_required(VERSION 3.28)
foreach(tool IN LISTS VALIDATION_TOOLS)
    if(IS_ABSOLUTE "${${tool}}" AND NOT EXISTS "${${tool}}")
        set(${tool} "")
    endif()
endforeach()
include("${VALIDATION_SCRIPT}")
foreach(tool IN LISTS VALIDATION_TOOLS)
    if(NOT ${tool})
        if(tool STREQUAL "VAL")
            set(tool "spirv-val")
        endif()
        message("SKIP: missing validation tool: ${tool}")
    endif()
endforeach()
