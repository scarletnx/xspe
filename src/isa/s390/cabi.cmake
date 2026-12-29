# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for IBM z/Architecture (s390x), ESA/390 (s390), and z/OS XPLINK (big-endian).
xspe_cabi_target(s390x-sysv
    ABI s390x-sysv
    ENDIAN big
    PREDEF __s390__ 1 __s390x__ 1 __zarch__ 1 __LONG_DOUBLE_128__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(s390-sysv
    ABI s390-sysv
    ENDIAN big
    PREDEF __s390__ 1 __LONG_DOUBLE_128__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(s390-zos
    ABI s390-zos
    ENDIAN big
    ELF OFF
    PREDEF __s390__ 1 __s390x__ 1 __zarch__ 1 __LONG_DOUBLE_128__ 1 __MVS__ 1 __TOS_MVS__ 1 __TOS_390__ 1
           __XPLINK__ 1 __64BIT__ 1 __BIG_ENDIAN__ 1)
