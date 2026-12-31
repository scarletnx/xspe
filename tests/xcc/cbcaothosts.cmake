# SPDX-License-Identifier: GPL-3.0-or-later
# The hosts that cbcaot has a translator for (-DHOSTS, sorted): every recompiler host with an isel table, so that a
# host lost in the reading of src/rec/regmap.lisp or a DEFABI shows, and no ISA without a host layer.
cmake_minimum_required(VERSION 3.28)
foreach(host a32 a64 i386 m68k mips ppc ppc32 rv64 sh x86)
    if(NOT host IN_LIST HOSTS)
        message(FATAL_ERROR "no cbcaot translator for ${host}; there are: ${HOSTS}")
    endif()
endforeach()
foreach(host agc alpha avr spu)
    if(host IN_LIST HOSTS)
        message(FATAL_ERROR "a cbcaot translator for ${host}, which is no host of one")
    endif()
endforeach()
