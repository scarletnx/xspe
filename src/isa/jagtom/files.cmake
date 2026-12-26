# SPDX-License-Identifier: GPL-3.0-or-later
# The Jaguar's Tom (src/isa/jagtom/README.md): the object processor's phrases, a pixel of its bitmaps and a
# pixel of the screen as instructions.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/object.lisp
    ${CMAKE_CURRENT_LIST_DIR}/screen.lisp
    ${CMAKE_CURRENT_LIST_DIR}/blit.lisp)
