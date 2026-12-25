# SPDX-License-Identifier: GPL-3.0-or-later
# Atari MARIA (GCC1702B) display-list GPU (src/dev/video/maria, package DEV.VIDEO.MARIA).
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/maria.lisp)
