# SPDX-License-Identifier: GPL-3.0-or-later
# IBM PowerPC pSeries (sPAPR/LoPAPR) and PowerNV (POWER8/9/10) server boards (README.md):
# 64-bit Book III PowerPC (src/isa/ppc, model cellhv with XSPE_PPC_BUS), sPAPR hypercalls,
# VIO VTY, RTAS, XICS/XIVE, and PowerNV XSCOM/PSI/LPC UART/PNOR/PHB hardware.
set(XSPE_MACHINE_NAME "PowerPC pSeries/PowerNV")
set(XSPE_MACHINE_MAKER "IBM")
set(XSPE_MACHINE_KIND computer)
set(XSPE_MACHINE_QUALIFIED ON)
xspe_machine_revisions(pseries ${CMAKE_CURRENT_LIST_DIR} pseries)
set(XSPE_GUESTS ppc)
if(NOT DEFINED CACHE{XSPE_PPC_MODEL})
    set(XSPE_PPC_MODEL cellhv CACHE STRING "PowerPC CPU model: src/isa/ppc/model/<model>.lisp")
endif()
set(XSPE_PPC_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU ${XSPE_PPC_MODEL})
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/bus/pci dev/io/uart dev/storage/blk dev/storage/ata dev/storage/pflash)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI ppc64-elfv2)
