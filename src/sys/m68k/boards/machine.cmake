# SPDX-License-Identifier: GPL-3.0-or-later
# m68k ColdFire & NeXT boards (src/sys/m68k/boards/README.md): Freescale
# M5208EVB (mcf5208), Arnewsh 5206 (an5206), and NeXTcube MC68040 (nextcube)
# over src/isa/m68k with XSPE_M68K_BUS and shared Z8530 SCC, NCR 53C9x SCSI
# and framebuffer scanout devices.
set(XSPE_MACHINE_NAME "m68k ColdFire & NeXT")
set(XSPE_MACHINE_MAKER "Freescale/NeXT")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(m68kb ${CMAKE_CURRENT_LIST_DIR} mcf5208)
set(XSPE_GUESTS m68k)
xspe_machine_models(m68k m68040 REQUIRE m68040)
set(XSPE_M68K_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU m68040)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/io/z8530 dev/io/mc6850 dev/bus/pci dev/storage/blk dev/storage/scsi dev/video/fb)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
