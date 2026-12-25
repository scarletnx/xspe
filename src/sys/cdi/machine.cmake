# SPDX-License-Identifier: GPL-3.0-or-later
# Philips CD-i (src/sys/cdi/README.md): SCC68070 at 15.5 MHz with on-chip
# peripherals (LIR/PICR, I2C, UART, T0/T1/T2, 2-ch DMA, MMU), MCD212 VDSC dual
# display planes, CDIC Mode 2 Form 1/2 + ADPCM Level A/B/C, SLAVE MCU, MK48T08
# Timekeeper NVRAM/RTC, and optional DVC register hooks.
set(XSPE_MACHINE_NAME "Philips CD-i")
set(XSPE_MACHINE_MAKER "Philips")
set(XSPE_MACHINE_KIND home)
xspe_machine_revisions(cdi ${CMAKE_CURRENT_LIST_DIR} cdi220)
set(XSPE_GUESTS m68k)
xspe_machine_models(m68k scc68070 REQUIRE scc68070)
set(XSPE_M68K_BUS ON)
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_CPU scc68070)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI none)
