/* SPDX-License-Identifier: GPL-3.0-or-later */
/* A bare-metal LoongArch program at 200000h, where Linux's old images started ([QEMU]
   tests/tcg/loongarch64/system/kernel.ld). */
ENTRY(_start)
SECTIONS
{
    . = 0x200000;
    .text : { *(.text) }
    .rodata : { *(.rodata) }
    . = ALIGN(4096);
    .data : { *(.data) }
    .bss : { *(.bss) *(COMMON) }
    /DISCARD/ : { *(.comment) *(.note*) }
}
