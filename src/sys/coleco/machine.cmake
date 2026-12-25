# SPDX-License-Identifier: GPL-3.0-or-later
# ColecoVision console (src/sys/coleco/README.md): Zilog Z80 (src/isa/z80,
# 3.579545 MHz NTSC / 3.546895 MHz PAL), TI TMS9918A/TMS9928A/TMS9929A VDP
# (src/dev/video/tms9918, ports A0h-BFh, VBlank -> Z80 NMI), TI SN76489 PSG
# (src/dev/audio/sn76489, ports E0h-FFh), Opcode Super Game Module (32 KiB RAM +
# AY-3-8910 PSG at ports 50h-53h/7Fh), MegaCart 16 KiB bankswitching (FFC0h-FFFFh),
# dual-mode + Roller/Super Action quadrature spinner controllers (Z80 IRQ),
# optional 8 KiB BIOS ROM, and cartridge loader up to 1 MiB.
set(XSPE_MACHINE_NAME "ColecoVision")
set(XSPE_MACHINE_MAKER "Coleco")
set(XSPE_MACHINE_KIND home)
xspe_machine_revisions(coleco ${CMAKE_CURRENT_LIST_DIR} coleco-ntsc)
set(XSPE_GUESTS z80 tms9918a)
set(XSPE_MACHINE_REC z80)
# block-table cap for 64 KiB Z80 space (2^13 slots, 2^12 blocks; host limit stays upper bound)
set(XSPE_MACHINE_REC_SLOT_BITS 13)
set(XSPE_MACHINE_BASE dev/video/tms9918 dev/audio/sn76489)
set(XSPE_MACHINE_MODES hle lle)
set(XSPE_MACHINE_CPU z80)
set(XSPE_MACHINE_PIXELS tms9918a:picture)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
