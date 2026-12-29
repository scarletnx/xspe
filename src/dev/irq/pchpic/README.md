<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/irq/pchpic`: Loongson LS7A interrupt controller (PCH-PIC)

32 inputs, level or edge, each sent on as a vector of the extended controller, from the LS7A1000 manual ([LS7A1000] ch. 5)
and QEMU's `loongarch_pch_pic.c` ([QEMU]). The registers are 64 bits wide with lanes. After each access and each
`pchpic-set-irq` the machine takes `pchpic-take-lowered` and `pchpic-take-raised` to the extended controller.

Differs from QEMU: a mask write that opens several inputs sends all of them on, and INTIRR (380h) can be read.
Not described: the outputs INTn0 and INTn1, the automatic routing, the polarity.
