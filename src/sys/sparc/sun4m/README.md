<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# SPARC sun4m / LEON3 (`src/sys/sparc/sun4m`)

Sun 32-bit SPARC v8 sun4m workstations/servers and Aeroflex Gaisler LEON3 built on `src/isa/sparc` (`sparcv8` with
SRMMU and TBR trap delivery) and xspe's `:role :machine` revision model (`-DXSPE_SUN4M_MODELS=...`).

## Models

| Revision | System | Hardware |
|---|---|---|
| `ss5` (default) | Sun SPARCstation 5 | sun4m IOMMU, Slavio intctl/timer/misc, M48T08 NVRAM, dual Z8530 ESCC, NCR 53C9x ESP SCSI, TCX framebuffer |
| `ss4` | Sun SPARCstation 4 | sun4m IOMMU, Slavio intctl/timer/misc, M48T08 NVRAM, dual Z8530 ESCC, ESP SCSI, TCX framebuffer |
| `ss10` | Sun SPARCstation 10 | sun4m MBus IOMMU, Slavio intctl/timer/misc, M48T08 NVRAM, dual Z8530 ESCC, ESP SCSI, TCX framebuffer |
| `ss20` | Sun SPARCstation 20 | sun4m MBus IOMMU, Slavio intctl/timer/misc, M48T08 NVRAM, dual Z8530 ESCC, ESP SCSI, TCX framebuffer |
| `ss600mp` | Sun SPARCserver 600MP | sun4m MBus/VME IOMMU, Slavio intctl/timer/misc, M48T02 NVRAM, dual Z8530 ESCC, ESP SCSI, CG3 framebuffer |
| `lx` | Sun SPARCstation LX | sun4m IOMMU, Slavio intctl/timer/misc, M48T08 NVRAM, dual Z8530 ESCC, ESP SCSI, CG3 framebuffer |
| `voyager` | Sun SPARCstation Voyager | sun4m IOMMU, Slavio intctl/timer/misc, M48T08 NVRAM, dual Z8530 ESCC, ESP SCSI, TCX framebuffer |
| `classic` | Sun SPARCclassic | sun4m IOMMU, Slavio intctl/timer/misc, M48T08 NVRAM, dual Z8530 ESCC, ESP SCSI, CG3 framebuffer |
| `book` | Tadpole SPARCbook 3 | sun4m IOMMU, Slavio intctl/timer/misc, M48T08 NVRAM, dual Z8530 ESCC, ESP SCSI, TCX framebuffer |
| `leon3` | Aeroflex Gaisler LEON3 (`leon3_generic`) | GRLIB AMBA Plug&Play (`0xFFFFF000`), APBUART (`0x80000100`), IRQMP (`0x80000200`), GPTIMER (`0x80000300`) |

## Specifications and notes

- SPARC v8 Architecture Manual & Reference MMU (`[SPARC8]`), Sun sun4m Architecture / Slavio (`[SUN4M]`), Aeroflex
  Gaisler GRLIB IP Core User's Manual (`[GRLIB]`), Zilog Z8530 (`[Z8530]`), and NCR 53C9x ESP (`[NCR53C9X]`).
- QEMU-specific sun4m physical map addresses, machine IDPROM bytes, and IRQ bit assignments are marked `*(unverified)*`
  citing `[QEMU]`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | optional OpenBIOS / Sun PROM image (up to 1 MiB) |
| `--entry ADDR` | none | override start address |
| `--frame-hash N` | none | print a hash of the screen every N frames (0: never) |
| `--model-index N` | none | subscribed sun4m revision index (0 = default) |
