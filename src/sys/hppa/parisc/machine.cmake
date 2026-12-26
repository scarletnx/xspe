# SPDX-License-Identifier: GPL-3.0-or-later
# HP PA-RISC workstation family (B160L PA-1.1 and C3700 PA-2.0, README.md).
set(XSPE_MACHINE_NAME "HP PA-RISC")
set(XSPE_MACHINE_MAKER "HP")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
# hardware revisions (:role :machine): b160l (default, 32-bit PA-1.1), c3700 (64-bit PA-2.0)
xspe_machine_revisions(parisc ${CMAKE_CURRENT_LIST_DIR} b160l)
set(XSPE_GUESTS hppa vga)
set(XSPE_MACHINE_PIXELS vga:screen)
xspe_machine_models(hppa hppa32 hppa64 REQUIRE hppa32 hppa64)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_CPU hppa32)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev dev/bus/pci dev/irq/i8259 dev/io/uart dev/input/ps2 dev/video/vga)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
