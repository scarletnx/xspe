# SPDX-License-Identifier: GPL-3.0-or-later
# The GPU's channels as a driver in the guest runs them (gpuchan.lisp): the
# registers of src/dev/soc/tegra/gm20b.lisp, the puller and the engines of
# src/dev/gpu/nvgpu, and the bus of sys/nx/soc, whose hooks it defines. A
# device area: in the lle mode only.
include(${CMAKE_CURRENT_LIST_DIR}/../../../core/sched/files.cmake)
list(APPEND XSPE_LISP
    ${XSPE_CORE_UNIT}
    ${XSPE_CORE_UNIT_WINDOWS}
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpuchan.lisp)
