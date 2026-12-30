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
# PVR2 software rasterizer and AICA sound/ARM7DI run as :STREAM units planned by CORE:CONCPLAN
set(XSPE_THREADS_HOST ON)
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
# the window of addresses for a host that puts RAM behind the parts the machine uses alone. The parts are what the bus maps,
# OWN-MEMORY and OWN-STAGING say (src/core/guestram.lisp)
set(XSPE_MACHINE_MEM_WINDOW 1073741824)
set(XSPE_MACHINE_PICTURE_PIXELS 307200)
