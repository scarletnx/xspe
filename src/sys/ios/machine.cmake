# SPDX-License-Identifier: GPL-3.0-or-later
# Apple iOS: a skeleton (README.md), future planning work. Nothing of the machine
# is written yet, so a build of it stops here and names what is missing first. Replace
# this file with the machine's own when its first area exists (src/sys/ps5/machine.cmake
# is a small one to follow). tests/sys/skeleton.cmake checks that it stops.
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "iOS")
set(XSPE_MACHINE_MAKER "Apple")
set(XSPE_MACHINE_KIND phone)
message(FATAL_ERROR "XSPE_MACHINE=ios (Apple iOS) is a skeleton, not buildable yet "
    "(the CPU is in xspe). First missing: Mach-O / dyld loader and Darwin / Objective-C / Metal HLE. "
    "See src/sys/ios/README.md.")
