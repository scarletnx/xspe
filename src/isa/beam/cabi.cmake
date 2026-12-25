# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler target for the Erlang/OTP BEAM virtual machine.
xspe_cabi_target(beam-otp
    ABI beam-otp
    ENDIAN little
    ELF OFF
    PREDEF __beam__ 1 __ERLANG__ 1)
