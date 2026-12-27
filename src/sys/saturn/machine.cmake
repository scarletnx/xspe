# SPDX-License-Identifier: GPL-3.0-or-later
# Saturn (src/sys/saturn/README.md): dual Hitachi SH-2 (SH7604) at 28.6 MHz (src/isa/sh, model sh2,
# big-endian, accesses routed through the machine's memory map via XSPE_SH_BUS), SH7604 DIVU/FRT
# on-chip peripherals, 2 MiB Work RAM (WRAM-L + WRAM-H), SCU DMA/interrupts/timers, SMPC
# (SSHON/SSHOFF/INTBACK), VDP1 command processor & framebuffer, VDP2 CRAM/NBG0/back-screen
# compositor, and raw binary / IP.BIN / ELF32 loader.
# the machine's short name, its maker and its kind, for the front ends (docs/machines.md, "The names")
set(XSPE_MACHINE_NAME "Sega Saturn")
set(XSPE_MACHINE_MAKER "Sega")
set(XSPE_MACHINE_KIND home)
# Saturn hardware revisions (src/core/model.lisp, :role :machine): ntsc_u by default
xspe_machine_revisions(saturnhw ${CMAKE_CURRENT_LIST_DIR} ntsc_u)
set(XSPE_GUESTS sh m68k satvdp)
xspe_machine_models(sh sh2 REQUIRE sh2)
xspe_machine_models(m68k m68000 REQUIRE m68000)
set(XSPE_MACHINE_REC sh)
# block-table cap for 1 MiB High Work RAM (2^16 slots, 2^15 blocks; host limit stays upper bound)
set(XSPE_MACHINE_REC_SLOT_BITS 16)
set(XSPE_SH_BUS ON)
set(XSPE_M68K_BUS ON)
set(XSPE_MACHINE_MODES hle)
set(XSPE_MACHINE_CPU sh2)
set(XSPE_MACHINE_PIXELS satvdp:vdp2)
# the VDP1's pixels in lines, by the loops that the kit's build writes
set(XSPE_MACHINE_LOOPS satvdp:vdp1-loops:src/isa/satvdp/loops.lisp)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/../../isa/satvdp/line.lisp ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI sh-elf)
# for a host that gives guest memory a window of addresses and puts RAM behind the parts the machine uses alone
# (cmake/lv2plat.cmake): Boot+BUP 2 MiB, WRAM-L 1 MiB, SCSP 1 MiB, VDP1 1 MiB, VDP2+CRAM 2 MiB,
# WRAM-H 1 MiB, cache+CDB 1 MiB, loader staging 2 MiB, lib/util staging 8 MiB (19 MiB total)
set(XSPE_MACHINE_MEM_WINDOW 1073741824)
set(XSPE_MACHINE_MEM_PARTS 0x00000000+2 0x00200000+1 0x05A00000+1 0x05C00000+1 0x05E00000+2 0x06000000+1 0x07000000+1 0x08000000+2 0x20000000+8)
set(XSPE_MACHINE_PICTURE_PIXELS 168960)
