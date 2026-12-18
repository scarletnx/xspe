# SPDX-License-Identifier: GPL-3.0-or-later
# The PlayStation 4 machine (README.md), after the Orbis family's shared
# area (src/os/orbis): the package, the display, the GPU's submissions.
# The entry (main.lisp) is XSPE_MACHINE_MAIN.
if(XSPE_GPU_HAS_VK)
    list(APPEND XSPE_LISP
        ${CMAKE_CURRENT_LIST_DIR}/gpudraw.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gputex.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gpucomp.lisp)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/display.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpu.lisp)
