<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Xtensa Virt (`src/sys/virt/xtensa`)

Virtual and FPGA reference Xtensa platforms modelled as `:role :machine` revisions of family `virt_xtensa`
(`-DXSPE_MACHINE=virt/xtensa`, revisions selected with `-DXSPE_VIRT_XTENSA_MODELS=...`):

| Revision | Platform | Peripherals |
|---|---|---|
| `virt` (default) | QEMU Xtensa `virt` | NS16550A UART, PCIe ECAM, 4 VirtIO-MMIO slots, SIMCALL semihosting |
| `sim` | Xtensa ISS `sim` | Flat RAM/ROM, SIMCALL semihosting |
| `lx60` | Tensilica XT-AV60 / LX60 | NS16550A UART, FPGA board regs, 4 MiB CFI pflash |
| `lx200` | Tensilica XT-AV200 / LX200 | NS16550A UART, FPGA board regs, 16 MiB CFI pflash |
| `ml605` | Xilinx ML605 / XT-ML605 | NS16550A UART, FPGA board regs, 16 MiB CFI pflash |
| `kc705` | Xilinx KC705 / XT-KC705 | NS16550A UART, FPGA board regs, 128 MiB CFI pflash |

## References

- Cadence Tensilica Xtensa ISA Reference Manual (`[XTISA]`), OASIS VirtIO 1.2 (`[VIRTIO12]`).
- Board memory maps, FPGA register offsets and SIMCALL numbers follow QEMU's `hw/xtensa/virt.c`,
  `hw/xtensa/sim.c` and `hw/xtensa/xtfpga.c` *(unverified)* `[QEMU]`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | pflash ROM image (for lx60/lx200/ml605/kc705) |
| `--drive FILE` | none | raw disk image for VirtIO-blk |
| `--ram MIB` | none | guest RAM size in MiB (default 128) |
| `--model IDX` | none | active machine revision index when multiple revisions are subscribed |
