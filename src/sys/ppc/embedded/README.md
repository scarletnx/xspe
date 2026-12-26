<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# PowerPC Embedded / PReP (`src/sys/ppc/embedded`)

PowerPC embedded, PReP, and CHRP desktop boards built on 32-bit PowerPC (`src/isa/ppc`, `broadway` with `:oea` and
`XSPE_PPC_BUS`) and xspe's `:role :machine` revision system (`-DXSPE_PPCEMB_MODELS=...`).

## Models

| Revision | Board | Interrupt Controller | Peripherals |
|---|---|---|---|
| `ppce500` (default) | Freescale/NXP e500 generic | MPIC (`dev/irq/mpic`) | CCSR, NS16550A (`dev/io/uart`), PCIe (`dev/bus/pci`), CFI flash (`dev/storage/pflash`) |
| `mpc8544` | Freescale MPC8544DS | MPIC (`dev/irq/mpic`) | CCSR, dual NS16550A, PCIe, CFI flash |
| `prep40p` | IBM RS/6000 7248 (40p) PReP | Dual i8259 (`dev/irq/i8259`) | ISA I/O, NS16550A, MC146818 RTC (`dev/timer/rtc`), Raven PCI, ATA (`dev/storage/ata`), flash |
| `bamboo` | AMCC Bamboo (PPC440EP) | UIC | NS16550A, PCI, CFI flash |
| `ref405ep` | AMCC Ref405EP (PPC405EP) | UIC | NS16550A, CFI flash |
| `sam460ex` | ACube Sam460ex (PPC460EX) | UIC | NS16550A, PCI, ATA, CFI flash |
| `ml507` | Xilinx Virtex-5 ML507 (PPC440) | XPS INTC | NS16550A (4-byte stride), XPS Timer, CFI flash |
| `amigaone` | Eyetech AmigaOne | Dual i8259 (`dev/irq/i8259`) | Articia S / VT82C686B ISA I/O, NS16550A, RTC, PCI, ATA, flash |
| `pegasos2` | Genesi Pegasos II | Dual i8259 (`dev/irq/i8259`) | MV64361 / VT8231 ISA I/O, NS16550A, RTC, PCI, ATA, flash |

## Specifications and notes

- Freescale MPC8544 / e500 CCSR & MPIC (`[MPC8544RM]`, `[MPIC]`), IBM PReP (`[PREP]`), AMCC PPC405/440/460 UIC
  (`[PPC440UM]`), Xilinx XPS INTC/Timer, and National Semiconductor PC16550D (`[PC16550D]`).
- QEMU-specific board map addresses and IRQ routing are marked `*(unverified)*` citing `[QEMU]`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | optional U-Boot / OpenFirmware / flash ROM image |
| `--entry ADDR` | none | override start address |
| `--model-index N` | none | subscribed ppcemb revision index (0 = default) |
