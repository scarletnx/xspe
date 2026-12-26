<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# PowerPC pSeries / PowerNV (`src/sys/ppc/pseries`)

IBM 64-bit PowerPC server platforms built on `src/isa/ppc` (`cellhv` 64-bit Book III operating environment with
`XSPE_PPC_BUS`) and xspe's `:role :machine` hardware revision model (`-DXSPE_PSERIES_MODELS=...`).

## Models

| Revision | Platform | Features |
|---|---|---|
| `pseries` (default) | IBM sPAPR / LoPAPR paravirtualised server | `sc 1` hypercalls, VIO VTY console, RTAS tokens, XICS/XIVE, sPAPR PHB PCI |
| `powernv8` | IBM PowerNV POWER8 bare-metal | XSCOM PCB fabric, PSI host bridge, LPC NS16550A UART, XICS ICP, PNOR flash, PHB3 |
| `powernv9` | IBM PowerNV POWER9 bare-metal | XSCOM PCB fabric, PSI host bridge, LPC NS16550A UART, XIVE TIMA, PNOR flash, PHB4 |
| `powernv10` | IBM PowerNV POWER10 bare-metal | XSCOM PCB fabric, PSI host bridge, LPC NS16550A UART, XIVE2 TIMA, PNOR flash, PHB5 |

## Specifications and notes

- LoPAPR / PAPR hypercall ABI (`sc 1`, r3 opcode, r4..r12 args, r3 return status), VIO VTY (`H_PUT_TERM_CHAR` /
  `H_GET_TERM_CHAR`), RTAS, and XICS/XIVE from `[LOPAPR]`.
- PowerNV XSCOM, PSI, LPC, and OPAL boot conventions from `[OPAL-SPEC]` and `[POWER9-UM]`.
- QEMU-specific MMIO windows, default PVR/chip IDs, and PHB/TIMA base addresses are marked `*(unverified)*` citing
  `[QEMU]`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | optional PNOR / SLOF firmware ROM image |
| `--entry ADDR` | none | override start address (default: ELF entry or 0x100) |
| `--model-index N` | none | subscribed pseries revision index (0 = default) |
