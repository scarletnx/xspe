# SPDX-License-Identifier: GPL-3.0-or-later
# Horizon, the Switch's operating system (README.md), in load order: what its
# machines share. The machine's parameters (XSPE_HORIZON_PARAMS, its
# machine.cmake; params.lisp here by default) come right after the package.
if(NOT XSPE_HORIZON_PARAMS)
    set(XSPE_HORIZON_PARAMS ${CMAKE_CURRENT_LIST_DIR}/params.lisp)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_HORIZON_PARAMS})
# XSPE_HORIZON_PARAMS_ONLY (src/sys/nx/machine.cmake sets it in lle): the package and the parameters alone, for a build
# that loads no Horizon program and answers none of its SVCs. The tests of the loader and of the kernel turn it off
if(NOT XSPE_HORIZON_PARAMS_ONLY)
    list(APPEND XSPE_LISP
        ${CMAKE_CURRENT_LIST_DIR}/loader/lz4.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/nso.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/patch.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/nro.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/npdm.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/mod0.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/relocate.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/rtti.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/pfs.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/keys.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/nca.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/dump.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/firmware.lisp
        ${CMAKE_CURRENT_LIST_DIR}/loader/program.lisp)
    # the SVC table, made from ScarletNX's hos.svc and committed (gen/svc.lisp, cmake/horizon.cmake)
    list(APPEND XSPE_LISP
        ${CMAKE_CURRENT_LIST_DIR}/../svcdef.lisp
        ${CMAKE_CURRENT_LIST_DIR}/svcdef.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gen/svc.lisp
        ${CMAKE_CURRENT_LIST_DIR}/svc.lisp)
endif()
