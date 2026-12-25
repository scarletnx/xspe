# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for the Java Virtual Machine (big-endian bytecode).
xspe_cabi_target(jvm-bytecode
    ABI jvm-bytecode
    ENDIAN big
    ELF OFF
    PREDEF __jvm__ 1 __JVM__ 1 __BIG_ENDIAN__ 1)
