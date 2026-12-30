# SPDX-License-Identifier: GPL-3.0-or-later
# srcid.cmake: what an xcc was made from, so that the GUI's build makes it again only where a tree differs
# (tools/gui/build.c, xcc.srcid). One line a source: "<sha256>  <path in the tree>".
#   cmake -DSRC=<the source tree> -DOUT=<xcc.srcid> -P srcid.cmake
# The sources are srcs.cmake's Lisp and what generates the rest of it (cpumodel.cmake, targets.cmake). xcc's host
# runtime (tools/ctil/resolute) is not in: it moves with the kits and does not change what xcc compiles.
foreach(v SRC OUT)
    if(NOT DEFINED ${v})
        message(FATAL_ERROR "srcid.cmake: -D${v}=... is missing")
    endif()
endforeach()
# srcs.cmake's list, with no generated file
set(XCC_TARGETS_LISP)
set(XCC_CPUMODEL_LISP)
set(OUT_ID_FILE ${OUT})
set(OUT ${OUT}.list)
set(OUT_LIST ${OUT})
include(${CMAKE_CURRENT_LIST_DIR}/srcs.cmake)
file(REMOVE ${OUT_LIST})
file(GLOB files RELATIVE ${SRC}
    ${SRC}/src/isa/*/cost/*.lisp ${SRC}/src/isa/*/cost.lisp ${SRC}/src/isa/*/*/cost.lisp ${SRC}/src/isa/*/cpuhost.cmake)
list(APPEND files cmake/costauto.cmake src/core/cost/generic.lisp tools/xcc/CMakeLists.txt tools/xcc/srcs.cmake
    tools/xcc/cpumodel.cmake tools/xcc/targets.cmake tools/xcc/xcc_paths.c tools/xcc/xcc_paths.h)
foreach(f IN LISTS xcc_lisp)
    file(RELATIVE_PATH rel ${SRC} ${f})
    list(APPEND files ${rel})
endforeach()
list(SORT files)
list(REMOVE_DUPLICATES files)
set(lines "")
foreach(f IN LISTS files)
    file(SHA256 ${SRC}/${f} sum)
    string(APPEND lines "${sum}  ${f}\n")
endforeach()
file(WRITE ${OUT_ID_FILE} "${lines}")
