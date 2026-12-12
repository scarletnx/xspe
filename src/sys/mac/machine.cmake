# SPDX-License-Identifier: GPL-3.0-or-later
# Apple Macintosh (68k Quadra 800 through PowerPC, Intel x86-64 and Apple Silicon M1-M5): a skeleton
# (README.md), future planning work. Nothing of the machine is written yet, so a build of it stops
# here and names what is missing first. Replace this file with the machine's own when its first area
# exists (src/sys/ps5/machine.cmake is a small one to follow). tests/sys/skeleton.cmake checks that it stops.
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "Macintosh")
set(XSPE_MACHINE_MAKER "Apple")
set(XSPE_MACHINE_KIND computer)
message(FATAL_ERROR "XSPE_MACHINE=mac (Apple Macintosh) is a skeleton, not buildable yet "
    "(the CPU is in xspe). First missing: Classic 68k (Quadra 800: MC68040, DAFB, VIA1/VIA2) and modern Mach-O / Darwin / Metal layers. "
    "See src/sys/mac/README.md.")
