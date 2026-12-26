# SPDX-License-Identifier: GPL-3.0-or-later
# Sega Dreamcast (src/sys/dreamcast/README.md): SH-4 + Holly + PowerVR2 TA + AICA ARM7DI + Maple + GD-ROM.
# SPDX-License-Identifier: GPL-3.0-or-later
set(XSPE_MACHINE_NAME "Sega Dreamcast")
set(XSPE_MACHINE_MAKER "Sega")
set(XSPE_MACHINE_KIND home)
# Dreamcast hardware revisions (src/core/model.lisp, :role :machine): va1 by default
xspe_machine_revisions(dreamcast ${CMAKE_CURRENT_LIST_DIR} va1)
set(XSPE_GUESTS sh arm pvr2 scanout)
set(XSPE_ARM_MODES a32)
xspe_machine_models(sh sh4 REQUIRE sh4)
xspe_machine_models(a32 arm7di REQUIRE arm7di)
set(XSPE_MACHINE_REC sh)
# block-table cap for 16 MiB main RAM (2^17 slots, 2^16 blocks; host limit stays upper bound)
set(XSPE_MACHINE_REC_SLOT_BITS 17)
set(XSPE_SH_BUS ON)
set(XSPE_A32_BUS ON)
set(XSPE_MACHINE_MODES hle mle lle)
set(XSPE_MACHINE_CPU sh4)
set(XSPE_MACHINE_BASE dev/video/fbpicture)
set(XSPE_MACHINE_PIXELS scanout:scan)
set(XSPE_MACHINE_GPUS vk dx12 mtl sw)
# the PowerVR2's pixels in lines, by the loops that the kit's build writes
set(XSPE_MACHINE_LOOPS pvr2:pv-loops:src/isa/pvr2/loops.lisp)
if(XSPE_GPU_HAS_VK)
    set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/../../isa/pvr2/line.lisp ${CMAKE_CURRENT_LIST_DIR}/pvrpres.lisp ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
else()
    set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/../../isa/pvr2/line.lisp ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
endif()
set(XSPE_MACHINE_ABI sh-elf)
# for a host that gives guest memory a window of addresses and puts RAM behind the parts the machine uses alone
# (cmake/lv2plat.cmake): BIOS+Flash 3 MiB, AICA RAM 2 MiB, VRAM 8 MiB, Main RAM 16 MiB, GD buffer 8 MiB, staging 16 MiB
set(XSPE_MACHINE_MEM_WINDOW 1073741824)
set(XSPE_MACHINE_MEM_PARTS 0x00000000+3 0x00800000+2 0x04000000+8 0x0C000000+16 0x11000000+8 0x20000000+16)
set(XSPE_MACHINE_PICTURE_PIXELS 307200)
