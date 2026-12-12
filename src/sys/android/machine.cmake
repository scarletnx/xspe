# SPDX-License-Identifier: GPL-3.0-or-later
# Android arm64 phone (src/sys/android/README.md): AArch64 EL0 (src/isa/a64, model el0),
# 39-bit guest virtual address space with bionic TLS (TPIDR_EL0), ELF64 / ET_DYN shared-library
# (DT_RELA R_AARCH64_RELATIVE/GLOB_DAT/JUMP_SLOT) and PIE/static loader, Linux AArch64 SVC
# syscall dispatch, minimal bionic HLE hooks (libc/liblog), and linear framebuffer scan-out.
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "Android phone")
set(XSPE_MACHINE_KIND phone)
set(XSPE_GUESTS a64)
if(NOT DEFINED CACHE{XSPE_A64_MODEL})
    set(XSPE_A64_MODEL el0 CACHE STRING "AArch64 CPU model: src/isa/a64/model/<model>.lisp")
endif()
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU ${XSPE_A64_MODEL})
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI aapcs64)
