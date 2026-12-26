<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# m68k Virt (`src/sys/virt/m68k`)

Virtual Motorola 68040 platform modelled as `:role :machine` revision `virt` of family `virt_m68k`
(`-DXSPE_MACHINE=virt/m68k`, `-DXSPE_VIRT_M68K_MODELS=virt`).

## Hardware Model

- **CPU**: MC68040 (`src/isa/m68k`, model `m68040`, `XSPE_M68K_BUS ON`)
- **Interrupt Controllers**: 6x Goldfish PIC (`0xFF000000..0xFF005FFF`, stride `0x1000`) routed to
  MC68040 autovector IPL levels 1..6
- **Peripherals**: Goldfish RTC (`0xFF006000`), Goldfish TTY (`0xFF008000`), VirtCtrl reset/poweroff
  (`0xFF009000`), 128 VirtIO-MMIO slots (`0xFF010000..0xFF01FFFF`, stride `0x200`: `virtblk` in
  slot 0, `virtrng` in slot 1)
- **Boot**: ELF32 (`EM_68K`) / raw loader with Linux/m68k `bootinfo` record (`BI_MACHTYPE=MACH_VIRT`,
  `BI_VIRT_*` device descriptors).

## References

- Motorola MC68040 User's Manual (`[MC68040UM]`), OASIS VirtIO 1.2 (`[VIRTIO12]`).
- Board memory map, Goldfish PIC/TTY/VirtCtrl registers, and `bootinfo` tags follow QEMU's
  `hw/m68k/virt.c` *(unverified)* `[QEMU]`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--drive FILE` | none | raw disk image for VirtIO-blk |
| `--ram MIB` | none | guest RAM size in MiB (default 128) |
| `--model IDX` | none | active machine revision index |
