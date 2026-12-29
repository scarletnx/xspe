<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/irq/eiointc`: Loongson extended I/O interrupt controller

256 inputs, delivered to one core on 8 lines, from the 3A5000 manual ([LS3A5000] 11.2) and QEMU's `loongarch_extioi.c`
([QEMU]). `eiointc-read` and `eiointc-write` take offsets from IOCSR 1400h, `eiointc-set-irq` an input's level;
`dev-irq` has the output lines, a bit each. The hypervisor's configuration word is kept by `eiointc-virt-configure`.

Not described: other cores (COREMAP and BOUNCE are stored), the numeric routing of IOCSR 420h bit 49.
