# SPDX-License-Identifier: GPL-3.0-or-later
# NeXTcube / NeXTstation (src/sys/next/README.md): MC68040 (25/33 MHz) and
# MC68030 (25 MHz), 8-64 MiB DRAM, 128 KiB Boot ROM, NeXT System ASIC (INT,
# 12-ch DMA, SCR1/SCR2, Hardclock, Event Counter, MC68HC68T1/MCS1850 RTC),
# Z8530 SCC, NCR 53C90 SCSI, MB8795 Ethernet, 82077AA Floppy / Canon MO,
# DSP56001 Host Interface, Soundbox/KMS 44.1 kHz audio, and MegaPixel Mono /
# NeXTstation Color 1120x832 displays.
set(XSPE_MACHINE_NAME "NeXTcube / NeXTstation")
set(XSPE_MACHINE_MAKER "NeXT")
set(XSPE_MACHINE_KIND computer)
xspe_machine_revisions(next ${CMAKE_CURRENT_LIST_DIR} next-cube040)
set(XSPE_GUESTS m68k)
xspe_machine_models(m68k m68040 m68030 REQUIRE m68040 m68030)
set(XSPE_M68K_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU m68040)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/bus/pci dev/io/z8530 dev/storage/blk dev/storage/scsi dev/storage/fdc)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
