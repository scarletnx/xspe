# SPDX-License-Identifier: GPL-3.0-or-later
# Sun SPARC sun4m workstations/servers and Aeroflex Gaisler LEON3 (README.md):
# SPARC v8 (src/isa/sparc, model sparcv8), Slavio IOMMU/intctl/timer/misc, M48T08 NVRAM,
# dual Z8530 ESCC, NCR 53C9x ESP SCSI, TCX/CG3 framebuffer, and GRLIB APBUART/IRQMP/GPTIMER.
set(XSPE_MACHINE_NAME "SPARC sun4m / LEON3")
set(XSPE_MACHINE_MAKER "Sun")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(sun4m ${CMAKE_CURRENT_LIST_DIR} ss5)
set(XSPE_GUESTS sparc)
if(NOT DEFINED CACHE{XSPE_SPARC_MODEL})
    set(XSPE_SPARC_MODEL sparcv8 CACHE STRING "SPARC model: src/isa/sparc/model/<model>.lisp")
endif()
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_SPARC_MODEL})
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/bus/pci dev/io/z8530 dev/storage/blk dev/storage/scsi dev/video/fb)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
