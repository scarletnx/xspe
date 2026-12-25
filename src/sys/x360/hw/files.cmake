# SPDX-License-Identifier: GPL-3.0-or-later
# Xbox 360 full-system hardware (src/sys/x360/hw/README.md), in load order:
# package & motherboard revision models (x360hw), clocks/params, SoC security/eFuses/BIU,
# Xenon Interrupt Controller (IIC), PCIe root complex & IRQ router, Xenos GPU & ANA/HANA,
# SMC/UART/RTC, SFCX NAND flash, SATA ODD/HDD, dual OHCI+EHCI USB, Fast Ethernet, Audio/XMA,
# 64-bit physical bus map, 6-thread Xenon CPU over :oea64, and 1BL/ELF boot loader.
# The entry (main.lisp) is XSPE_MACHINE_MAIN.
if(NOT DEFINED XSPE_X360HW_MODEL_FILES)
    xspe_machine_revisions(x360hw ${CMAKE_CURRENT_LIST_DIR} xenon)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_X360HW_MODEL_FILES}
    ${CMAKE_CURRENT_LIST_DIR}/params.lisp
    ${XSPE_CORE_DEVREG}
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/sec.lisp
    ${CMAKE_CURRENT_LIST_DIR}/iic.lisp
    ${CMAKE_CURRENT_LIST_DIR}/pci.lisp
    ${CMAKE_CURRENT_LIST_DIR}/xgpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/smc.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sfcx.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sata.lisp
    ${CMAKE_CURRENT_LIST_DIR}/usb.lisp
    ${CMAKE_CURRENT_LIST_DIR}/enet.lisp
    ${CMAKE_CURRENT_LIST_DIR}/audio.lisp
    ${CMAKE_CURRENT_LIST_DIR}/mem.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp)
