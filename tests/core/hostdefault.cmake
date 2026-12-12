# SPDX-License-Identifier: GPL-3.0-or-later
# Default XSPE_HOST from CMAKE_SYSTEM_PROCESSOR (cmake/hostdefault.cmake).
# cmake -DSRC=<source tree> -P hostdefault.cmake
cmake_minimum_required(VERSION 3.28)
include(${SRC}/cmake/hostdefault.cmake)
set(failed "")
foreach(c "x86_64;x86" "amd64;x86" "AMD64;x86" "sparc64;x86" ";x86"
          "arm64;a64" "ARM64;a64" "aarch64;a64" "AARCH64;a64"
          "riscv64;rv64" "RISCV64;rv64"
          "ppc64;ppc" "powerpc64;ppc" "ppc64le;ppc"
          "i386;i386" "i686;i386" "x86;i386")
    list(GET c 0 proc)
    list(GET c 1 want)
    xspe_default_host(got "${proc}")
    message(STATUS "${proc}: ${got}")
    if(NOT got STREQUAL want)
        string(APPEND failed "\n  ${proc}: ${got}, not ${want}")
    endif()
endforeach()
if(failed)
    message(FATAL_ERROR "hostdefault:${failed}")
endif()
