# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_PC_MODELS: the PCs a build has, by their ids in models.lisp; written for table.lisp's *PC-SELECT* to
# <build>/gen/pcsel.lisp (XSPE_PC_SELECT).
set(XSPE_PC_MODELS i440fx CACHE STRING
    "PCs of the build: ids of src/sys/pc/models.lisp, a list (one: no choice at run time), or all")
if(XSPE_PC_MODELS STREQUAL "all")
    set(xspe_pc_ids ":all")
else()
    list(REMOVE_DUPLICATES XSPE_PC_MODELS)
    foreach(m IN LISTS XSPE_PC_MODELS)
        if(NOT m MATCHES "^[A-Za-z0-9_-]+$")
            message(FATAL_ERROR "XSPE_PC_MODELS: ${m} is no PC's id")
        endif()
    endforeach()
    list(JOIN XSPE_PC_MODELS "\" \"" xspe_pc_ids)
    set(xspe_pc_ids "'(\"${xspe_pc_ids}\")")
endif()
set(XSPE_PC_SELECT ${CMAKE_BINARY_DIR}/gen/pcsel.lisp)
file(CONFIGURE OUTPUT ${XSPE_PC_SELECT} CONTENT
"(in-package :sys.pc)
(eval-when (:compile-toplevel :load-toplevel :execute) (setq *pc-select* ${xspe_pc_ids}))
" @ONLY)
