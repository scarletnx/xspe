# SPDX-License-Identifier: GPL-3.0-or-later
# Xbox 360 (src/sys/x360/README.md): tri-core IBM Xenon at 3.2 GHz (src/isa/ppc, model xenon,
# 64-bit big-endian PowerPC with VMX), 512 MiB unified GDDR3 memory map, XEX2 (uncompressed
# and basic-compressed basefile, ordinal imports; encrypted and LZX/delta sections refused by
# name) + ELF64/flat big-endian PPC64 loader, xboxkrnl.exe / xam.xex ordinal HLE dispatch,
# and VdSwap display framebuffer scan-out.
# the machine's short name, its maker and its kind, for the front ends (docs/systems/machines.md, "The names")
set(XSPE_MACHINE_NAME "Xbox 360")
set(XSPE_MACHINE_MAKER "Microsoft")
set(XSPE_MACHINE_KIND home)
set(XSPE_GUESTS ppc)
if(NOT DEFINED CACHE{XSPE_PPC_MODEL})
    set(XSPE_PPC_MODEL xenon CACHE STRING "PowerPC CPU model: src/isa/ppc/model/<model>.lisp")
endif()
set(XSPE_MACHINE_MODES hle lle)
set(XSPE_MACHINE_OS x360krnl)
set(XSPE_MACHINE_CPU ${XSPE_PPC_MODEL})
set(XSPE_MACHINE_REC ppc)
set(XSPE_MACHINE_GPUS vk sw)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
set(XSPE_MACHINE_ABI ppc64-elf)
# lle (src/sys/x360/hw/README.md): full-system Xbox 360 hardware emulation over PowerISA 2.02 Book III
# (:oea64, currently model cellhv until a dedicated xenonhv model with Xenon's PVR and VMX128 is added
# to src/isa/ppc): 6 Xenon hardware threads, IIC, 1BL ROM/SRAM/eFuses/BIU, PCIe root complex/bridge,
# SMC/UART/RTC, SFCX NAND, SATA ODD/HDD, dual OHCI+EHCI USB, Fast Ethernet, Audio/XMA, Xenos R500
# MMIO/CP/eDRAM/ANA-HANA, and motherboard revisions (xenon/zephyr/falcon/jasper/trinity/corona).
set(XSPE_MACHINE_DEVICE_AREAS dev/dev dev/usb/ohci dev/usb/ehci sys/x360/hw)
if(XSPE_MODE STREQUAL "lle")
    xspe_machine_revisions(x360hw ${CMAKE_CURRENT_LIST_DIR}/hw xenon)
    if(NOT DEFINED CACHE{XSPE_PPC_MODEL} OR "$CACHE{XSPE_PPC_MODEL}" STREQUAL "xenon")
        set(XSPE_PPC_MODEL cellhv CACHE STRING "PowerPC CPU model: src/isa/ppc/model/<model>.lisp" FORCE)
    endif()
    set(XSPE_MACHINE_OS)
    set(XSPE_MACHINE_REC)
    set(XSPE_MACHINE_NO_REC_WHY "Xbox 360 LLE runs 6 Xenon hardware threads over :oea64 in the PowerPC interpreter")
    set(XSPE_PPC_BUS ON)
    set(XSPE_BOOT_DIRECT ON)
    set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
    set(XSPE_MACHINE_CPU ${XSPE_PPC_MODEL})
    set(XSPE_MACHINE_GPUS vk sw)
    set(XSPE_MACHINE_AUTO_GPUS sw)
    set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/hw/main.lisp)
endif()
