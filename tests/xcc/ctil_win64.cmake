# SPDX-License-Identifier: GPL-3.0-or-later
# End-to-end Windows x86-64 verification of building and running ctil by xcc + cbcaot alone (#4410 Step 3):
# 1. Compile the C sources of ctil0, a ctil with no engine (xspe_ctil_sources + engines0.c + paths.c), solely with ${XCC} -t x86_64-win64.
# 2. Link standalone ctil0.xcc.exe with ${XCC} -t x86_64-win64 against kernel32 + ucrt import libs.
# 3. Run ctil0.xcc.exe under a System32-only PATH:
#    - Multi-round WORKER-MAP with --workers 2 (exercising Win32 worker processes, pipes, job object, and replay).
#    - --cache cold (saved) and warm (replayed) runs with --workers 2.
#    - --emit with --workers 2 compared line-for-line against Clang-built ${CTIL1}.
cmake_minimum_required(VERSION 3.28)

if(LIVE)
    if(NOT WIN32)
        message(STATUS "SKIP: live execution requires Windows")
    elseif(NOT EXISTS "${OUT}/ctil0.xcc.exe")
        message(STATUS "SKIP: no linked PE fixture")
    else()
        set(ctil_bin "${OUT}/ctil0.xcc.exe")
        include("${CMAKE_CURRENT_LIST_DIR}/ctil_live.cmake")
    endif()
    return()
endif()

file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")
include("${CMAKE_CURRENT_LIST_DIR}/winlink.cmake")
if(NOT winlink_ready)
    return()
endif()

# 1. Compile all ctil0 sources solely with xcc -t x86_64-win64 (no clang/gcc/msvc)
set(btil "${SRC}/tools/btil/src")
set(ctil_c "${SRC}/tools/ctil/c")
set(defs
    "-DCTIL_PRELUDE=\"${SRC}/tools/ctil/lisp/prelude.lisp\""
    "-DCTIL_CLSYMS=\"${SRC}/tools/ctil/lisp/clsyms.lisp\""
    -DCTIL_HAVE_ID
    -DCTIL_NO_POOL
    -DCTIL_NO_GPU
    "-DCTIL_GPU_BACKENDS=\"none\"")
set(incs
    -I${btil}
    -I${ctil_c}
    -I${SRC}/tools/ctil/resolute/common
    -I${SRC}/tools/ctil/resolute/vulkan
    -I${CTIL_BIN})

set(srcs ${CTIL_SRCS} ${ctil_c}/engines0.c ${btil}/paths.c)


# 2. Link standalone Win64 PE32+ ctil0 via xcc + cbcaot
winlink(ctil0.xcc tools KERNEL32.dll:CreateJobObjectA KERNEL32.dll:AssignProcessToJobObject
    api-ms-win-crt-stdio-l1-1-0.dll:_open_osfhandle)
