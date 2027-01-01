# SPDX-License-Identifier: GPL-3.0-or-later
# launch.cmake: launch.c, the EBOOT.BIN of a folder with more programs than one, as an ELF for LV2.
# cmake -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> -DLLD=<ld.lld> -DSRC=<source> -DOUT=<launch.elf> -P launch.cmake
cmake_minimum_required(VERSION 3.28)
include(${SRC}/tools/lv2/lv2prog.cmake)
get_filename_component(dir ${OUT} DIRECTORY)
file(MAKE_DIRECTORY ${dir})
xspe_lv2_program(${OUT} ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC} -fno-builtin -- ${SRC}/tools/lv2/launch.c)
