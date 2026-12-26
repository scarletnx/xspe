<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# MIPS Boards (`src/sys/mips/malta`)

MIPS system boards built on `src/isa/mips` (`vr4300` MIPS III 64-bit with COP0/TLB and `XSPE_MIPS_BUS`) and xspe's
`:role :machine` hardware revision model (`-DXSPE_MIPSBRD_MODELS=...`).

## Models

| Revision | Board | Chipset & Peripherals |
|---|---|---|
| `malta` (default) | MIPS Malta | GT-64120 system controller, Malta FPGA/CBUS UART, PIIX4 ISA I/O (dual i8259, i8254, MC146818 RTC, NS16550A, ATA), PCI, VGA, 4 MiB flash |
| `mipssim` | MIPSsim simulator | Simple ISA I/O NS16550A UART (`0x1FD003F8`), BIOS ROM (`0x1FC00000`) |
| `magnum` | MIPS Magnum R4000 (Jazz) | R4030 MCT_ADR, Jazz I/O (`0x10000000`), NS16550A, MC146818 RTC, i8259/Jazz IRQ, VGA |
| `pica61` | Acer PICA-61 (Jazz) | R4030 MCT_ADR, Jazz I/O, NS16550A, MC146818 RTC, i8259/Jazz IRQ, VGA |
| `fuloong` | Lemote Fuloong 2E | Bonito64 northbridge (`0x1FE00000`), VIA VT82C686B ISA I/O (dual i8259, i8254, RTC, NS16550A, ATA), PCI, VGA, flash |
| `boston` | Imagination MIPS Boston | CPC/CM/GIC (`0x16100000`), platform regs (`0x17FFD000`), NS16550A (`0x17FFE000`, 4-byte stride), PCIe, flash (`0x18000000`) |
| `loong3v` | Loongson 3-virt | LIOINTC (`0x1FE01400`), NS16550A (`0x1FE001E0`), MC146818 RTC, PCIe ECAM, flash (`0x1FC00000`) |

## Specifications and notes

- Galileo GT-64120 (`[GT64120]`), MIPS Malta User's Manual (`[MALTA-UM]`), Algorithmics Bonito64 (`[BONITO64]`),
  Loongson 3A/3-virt (`[LOONGSON3]`), Intel PIIX4/8259A/8254, MC146818, PC16550D, ATA-6, and PCI VGA.
- QEMU-specific board map addresses, FPGA IDs, and IRQ routing are marked `*(unverified)*` citing `[QEMU]`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | optional YAMON / PMON / flash ROM image at 0x1FC00000 |
| `--entry ADDR` | none | override start address (default: ELF entry or 0xBFC00000) |
| `--frame-hash N` | none | print a hash of the screen every N frames (0: never) |
| `--model-index N` | none | subscribed mipsbrd revision index (0 = default) |
