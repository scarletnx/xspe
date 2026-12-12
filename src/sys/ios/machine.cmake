# SPDX-License-Identifier: GPL-3.0-or-later
# Apple iOS (src/sys/ios/README.md): AArch64 EL0 HLE (src/isa/a64, model el0, 24 MHz counter),
# 64-bit guest address space (39-bit wide space) with Darwin TLS (TPIDRRO_EL0 & x18),
# Mach-O 64-bit loader (LC_SEGMENT_64, LC_MAIN, LC_UNIXTHREAD, LC_SYMTAB, LC_DYLD_CHAINED_FIXUPS),
# Darwin/XNU ARM64 svc #0x80 BSD/Mach syscall dispatch, and minimal libSystem HLE stubs.
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "iOS")
set(XSPE_MACHINE_MAKER "Apple")
set(XSPE_MACHINE_KIND phone)
set(XSPE_GUESTS a64)
if(NOT DEFINED CACHE{XSPE_A64_MODEL})
    set(XSPE_A64_MODEL el0 CACHE STRING "AArch64 CPU model: src/isa/a64/model/<model>.lisp (el0, a78c, a57)")
endif()
set(XSPE_A64_CNTFRQ 24000000)
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU el0)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI aapcs64)
