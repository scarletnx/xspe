# SPDX-License-Identifier: GPL-3.0-or-later
# The PCs (README.md): every PC of models.lisp, one x86 CPU in system mode, firmware of the user's
# (--roms, --bios, --ovmf). LLE only.
set(XSPE_MACHINE_NAME "PC")
set(XSPE_MACHINE_KIND computer)
include(${CMAKE_CURRENT_LIST_DIR}/select.cmake)
set(XSPE_GUESTS x86 vga)
set(XSPE_MACHINE_PIXELS vga:screen)
# the CPU's accesses go through the machine's memory map (cpu.lisp: paging, RAM, BIOS, MMIO)
set(XSPE_I386_BUS ON)
set(XSPE_I386_SYSTEM ON)
if(NOT DEFINED CACHE{XSPE_I386_MODELS})
    set(XSPE_I386_MODELS qemu64 CACHE STRING
        "i386 CPU models: src/isa/i386/model/<model>.lisp, a list, in load order (the first keeps the names)")
endif()
if(NOT DEFINED CACHE{XSPE_I386_FEATURES})
    set(XSPE_I386_FEATURES "" CACHE STRING "IA-32 optional features of the model (a list: mmx, sep, fxsr, sse)")
endif()
# IA-32e mode, and the x86-64 instructions with it, where the CPU model has them
if("qemu64" IN_LIST XSPE_I386_MODELS)
    set(XSPE_X86_BUS ON)
    set(XSPE_X86_SYSTEM ON)
endif()
set(XSPE_MACHINE_MODES lle)
set(XSPE_MACHINE_IMAGE_OPTIONAL ON)
set(XSPE_MACHINE_IMAGE_ARGS --bios no-such-bios.bin)
set(XSPE_MACHINE_CPU ${XSPE_I386_MODELS})
# shared devices of src/dev (dev/dev first, dev/bus/pci before dev/bus/i440fx, dev/storage/blk before dev/storage/ata)
set(XSPE_MACHINE_DEVICE_AREAS
    dev/dev dev/bus/pci dev/bus/i440fx dev/bus/isa dev/bus/s100 dev/bus/chipset
    dev/irq/i8259 dev/irq/ioapic dev/irq/lapic
    dev/timer/i8254 dev/timer/rtc dev/timer/acpipm
    dev/io/uart dev/io/i8251 dev/io/ttysimh dev/misc/fwcfg dev/misc/hwmon dev/timer/biostmr
    dev/storage/blk dev/storage/ata dev/storage/pflash dev/storage/romflash dev/storage/fdc dev/storage/simhdisk
    dev/video/vga dev/video/cga dev/input/ps2)
set(XSPE_MACHINE_MAIN ${CMAKE_CURRENT_LIST_DIR}/show.lisp ${CMAKE_CURRENT_LIST_DIR}/main.lisp)
