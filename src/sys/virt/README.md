<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# QEMU Virt Machines (`src/sys/virt/`)

Virtual platform boards grouped as 2-level qualified machines (`-DXSPE_MACHINE=virt/<board>`),
each using xspe's `:role :machine` model system (`xspe_machine_revisions`) and shared devices
under `src/dev/`:

| Machine | `XSPE_MACHINE` | Guest ISA | Revisions (`-DXSPE_VIRT_<BOARD>_MODELS`) |
|---|---|---|---|
| ARM Virt | `virt/arm` | `arm` | `virt` (default), `virtgic2`, `virt32`, `sbsaref` |
| RISC-V Virt | `virt/riscv` | `rv64` | `rv64virt` (default), `rv32virt`, `sifiveu`, `sifivee`, `spike`, `shaktic`, `icicle` |
| LoongArch Virt | `virt/loong` | `loongarch` | `virt` (default) |
| m68k Virt | `virt/m68k` | `m68k` | `virt` (default) |
| OpenRISC Virt | `virt/or1k` | `or1k` | `virt` (default), `or1ksim` |
| Xtensa Virt | `virt/xtensa` | `xtensa` | `virt` (default), `sim`, `lx60`, `lx200`, `ml605`, `kc705` |
| s390x CCW Virt | `virt/s390x` | `s390` | `ccwvirt` (default) |
| x86 MicroVM | `virt/microvm` | `x86` | `microvm` (default) |
