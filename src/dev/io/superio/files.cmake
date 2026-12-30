# SPDX-License-Identifier: GPL-3.0-or-later
# The super I/Os' tables: src/dev/bus/chipset/files.cmake includes this between its form and its engine.
list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/package.lisp)
foreach(v smc winbond nsc umc intel misc)
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${v}.lisp)
endforeach()
