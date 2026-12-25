# SPDX-License-Identifier: GPL-3.0-or-later
# MicroBlaze Boards (src/sys/mblaze/boards/README.md): PetaLogix Spartan-3A
# DSP 1800A (s3adsp), Virtex-6 ML605 (ml605), and ZynqMP PMU (zynqpmu) over
# src/isa/microblaze with XSPE_MICROBLAZE_BUS, dev/io/uart and dev/storage/pflash.
set(XSPE_MACHINE_NAME "MicroBlaze Boards")
set(XSPE_MACHINE_MAKER "AMD/Xilinx")
set(XSPE_MACHINE_KIND chip)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(mblaze ${CMAKE_CURRENT_LIST_DIR} s3adsp)
set(XSPE_GUESTS microblaze)
set(XSPE_MICROBLAZE_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU mbeb)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/io/uart dev/storage/pflash)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
