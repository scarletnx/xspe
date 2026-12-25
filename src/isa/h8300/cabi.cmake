# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for Hitachi / Renesas H8/300, H8/300H, H8S, and H8SX.
xspe_cabi_target(h8300-elf
    ABI h8300-elf
    DEFISA model/h8300.lisp
    PREDEF __H8300__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(h8300h-elf
    ABI h8300h-elf
    DEFISA model/h8300h.lisp
    PREDEF __H8300H__ 1 __INT32__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(h8300h-int16
    ABI h8300h-int16
    DEFISA model/h8300h.lisp
    PREDEF __H8300H__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(h8s-elf
    ABI h8300h-elf
    DEFISA model/h8s.lisp
    PREDEF __H8300S__ 1 __INT32__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(h8sx-elf
    ABI h8300h-elf
    DEFISA model/h8sx.lisp
    PREDEF __H8300SX__ 1 __INT32__ 1 __BIG_ENDIAN__ 1)
