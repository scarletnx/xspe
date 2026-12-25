# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for x86-64 and IA-32 (tools/xcc/targets.cmake derives sizes/align/char from defabi,
# endianness from defisa, and host detection from cpuhost.cmake).
xspe_cabi_target(x86_64-sysv
    ABI sysv-x86-64
    DEFISA state.lisp
    X86 64
    HOST_MACRO __x86_64__
    HOST_NAME x86
    ORDER 1
    PREDEF __x86_64__ 1 __x86_64 1 __amd64__ 1)

xspe_cabi_target(i386-sysv
    ABI sysv-i386
    DEFISA ia32/state.lisp
    X86 32
    HOST_MACRO __i386__
    HOST_NAME i386
    ORDER 5
    PREDEF __i386__ 1 __i386 1)

xspe_cabi_target(x86_64-win64
    ABI win64
    DEFISA state.lisp
    X86 64
    ELF OFF
    PREDEF __x86_64__ 1 __x86_64 1 __amd64__ 1 _WIN64 1 _WIN32 1)

xspe_cabi_target(x86_64-darwin
    ABI sysv-x86-64
    DEFISA state.lisp
    X86 64
    ELF OFF
    PREDEF __x86_64__ 1 __x86_64 1 __amd64__ 1 __APPLE__ 1 __MACH__ 1)

xspe_cabi_target(x86_64-x32
    ABI x86-64-x32
    DEFISA state.lisp
    X86 64
    PREDEF __x86_64__ 1 __x86_64 1 __amd64__ 1 __ILP32__ 1 _ILP32 1)

xspe_cabi_target(i386-win32
    ABI i386-win32
    DEFISA ia32/state.lisp
    X86 32
    ELF OFF
    PREDEF _M_IX86 600 __i386__ 1 _WIN32 1)

xspe_cabi_target(i386-darwin
    ABI i386-darwin
    DEFISA ia32/state.lisp
    X86 32
    ELF OFF
    PREDEF __i386__ 1 __i386 1 __APPLE__ 1 __MACH__ 1)

xspe_cabi_target(i386-dos
    ABI i386-dos
    DEFISA ia32/state.lisp
    X86 32
    ELF OFF
    PREDEF __i386__ 1 __DJGPP__ 2 __MSDOS__ 1 MSDOS 1)

xspe_cabi_target(x86_16-dos
    ABI x86-16-dos
    DEFISA ia32/state.lisp
    ELF OFF
    PREDEF __ia16__ 1 __MSDOS__ 1 MSDOS 1)
