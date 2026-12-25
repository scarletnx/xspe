# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for little-endian MIPS o32.
xspe_cabi_target(mipsel-o32
    ABI mips-o32
    DEFISA model/r3000a.lisp
    ORDER 3
    PREDEF __mips__ 1 __mips 1 _MIPSEL 1 __MIPSEL__ 1)

xspe_cabi_target(mips-o32
    ABI mips-o32
    ENDIAN big
    PREDEF __mips__ 1 __mips 32 _MIPSEB 1 __MIPSEB__ 1 _ABIO32 1 _MIPS_SIM 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(mips-n32
    ABI mips-n32
    DEFISA model/octeon.lisp
    PREDEF __mips__ 1 __mips 64 __mips64 1 _MIPSEB 1 __MIPSEB__ 1 _ABIN32 2 _MIPS_SIM 2 __BIG_ENDIAN__ 1)

xspe_cabi_target(mipsel-n32
    ABI mips-n32
    DEFISA model/r5900.lisp
    PREDEF __mips__ 1 __mips 64 __mips64 1 _MIPSEL 1 __MIPSEL__ 1 _ABIN32 2 _MIPS_SIM 2 __LITTLE_ENDIAN__ 1)

xspe_cabi_target(mips-n64
    ABI mips-n64
    DEFISA model/octeon.lisp
    PREDEF __mips__ 1 __mips 64 __mips64 1 __LP64__ 1 _LP64 1 _MIPSEB 1 __MIPSEB__ 1 _ABI64 3 _MIPS_SIM 3 __BIG_ENDIAN__ 1)

xspe_cabi_target(mipsel-n64
    ABI mips-n64
    DEFISA model/r5900.lisp
    PREDEF __mips__ 1 __mips 64 __mips64 1 __LP64__ 1 _LP64 1 _MIPSEL 1 __MIPSEL__ 1 _ABI64 3 _MIPS_SIM 3 __LITTLE_ENDIAN__ 1)

xspe_cabi_target(mipsel-eabi32
    ABI mips-eabi32
    DEFISA model/allegrex.lisp
    PREDEF __mips__ 1 __mips 32 _MIPSEL 1 __MIPSEL__ 1 __mips_eabi 1 __LITTLE_ENDIAN__ 1)

xspe_cabi_target(mips-eabi32
    ABI mips-eabi32
    ENDIAN big
    PREDEF __mips__ 1 __mips 32 _MIPSEB 1 __MIPSEB__ 1 __mips_eabi 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(mipsel-eabi64
    ABI mips-eabi64
    DEFISA model/r5900.lisp
    PREDEF __mips__ 1 __mips 64 __mips64 1 _MIPSEL 1 __MIPSEL__ 1 __mips_eabi 1 __LITTLE_ENDIAN__ 1)

xspe_cabi_target(mips-eabi64
    ABI mips-eabi64
    DEFISA model/octeon.lisp
    PREDEF __mips__ 1 __mips 64 __mips64 1 _MIPSEB 1 __MIPSEB__ 1 __mips_eabi 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(mips-o64
    ABI mips-o64
    DEFISA model/octeon.lisp
    PREDEF __mips__ 1 __mips 64 __mips64 1 __LP64__ 1 _MIPSEB 1 __MIPSEB__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(mipsel-o64
    ABI mips-o64
    DEFISA model/r5900.lisp
    PREDEF __mips__ 1 __mips 64 __mips64 1 __LP64__ 1 _MIPSEL 1 __MIPSEL__ 1 __LITTLE_ENDIAN__ 1)
