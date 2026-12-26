<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# OpenRISC Virt (`src/sys/virt/or1k`)

Virtual OpenRISC 1000 platforms modelled as `:role :machine` revisions of family `virt_or1k`
(`-DXSPE_MACHINE=virt/or1k`, revisions selected with `-DXSPE_VIRT_OR1K_MODELS=...`):

| Revision | Platform | Peripherals |
|---|---|---|
| `virt` (default) | QEMU OpenRISC `virt` | OMPIC, NS16550A UART, Goldfish RTC, SiFive Test/syscon reset, PCIe ECAM, 8 VirtIO-MMIO slots |
| `or1ksim` | QEMU `or1k-sim` | OMPIC, NS16550A UART, OpenCores Ethernet stub |

## References

- OpenRISC 1000 Architecture Manual (`[OR1KARCH]`), OASIS VirtIO 1.2 (`[VIRTIO12]`).
- Board memory maps, OMPIC layout and IRQ assignments follow QEMU's `hw/openrisc/virt.c` and
  `hw/openrisc/openrisc_sim.c` *(unverified)* `[QEMU]`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--drive FILE` | none | raw disk image for VirtIO-blk |
| `--ram MIB` | none | guest RAM size in MiB (default 128) |
| `--model IDX` | none | active machine revision index when multiple revisions are subscribed |
