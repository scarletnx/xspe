# SPDX-License-Identifier: GPL-3.0-or-later
# HP 2100 / 2116 / 1000 / 3000 13037 MAC, 13210, CS/80 disk and 13181/13183 tape controllers.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/hpdisk.lisp)
