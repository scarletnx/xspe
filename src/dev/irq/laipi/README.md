<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/irq/laipi`: Loongson interprocessor interrupts

One core's 32 requests with their enables and its four mailboxes, from the 3A5000 manual ([LS3A5000] ch. 10) and QEMU's
`loongson_ipi_common.c` ([QEMU]). `laipi-read` and `laipi-write` take offsets from IOCSR 1000h; `dev-irq` bit 0 is the
core's interrupt. The machine routes the words sent to other cores with `laipi-send-core`, `laipi-send-vector` and
`laipi-send-merge`.
