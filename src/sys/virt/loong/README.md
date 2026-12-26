<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# LoongArch Virt (`src/sys/virt/loong`)

Virtual LoongArch64 platform modelled as `:role :machine` revision `virt` of family `virt_loong`
(`-DXSPE_MACHINE=virt/loong`, `-DXSPE_VIRT_LOONG_MODELS=virt`).

## Hardware Model

- **CPU**: LoongArch64 (`src/isa/loongarch`, model `la64`)
- **Interrupt Controllers**: PCH-PIC (`0x10000000`, 64 IRQ lines) and EIOINTC (IOCSR `0x1400..0x18FF`)
- **Peripherals**: NS16550A UART (`0x1FE001E0`), Goldfish/LS7A RTC (`0x100D0100`), ACPI GED sleep/reset
  (`0x100E0000`), CFI pflash0/pflash1 (`0x1C000000`/`0x1D000000`), fw_cfg (`0x1E020000`), PCIe ECAM
  (`0x20000000`), and VirtIO-MMIO/PCI (`virtblk`, `virtrng`).

## References

- LoongArch Reference Manual Vol. 1 (`[LAREF]`), OASIS VirtIO 1.2 (`[VIRTIO12]`).
- Board memory map, PCH-PIC/EIOINTC register layout and IRQ routing follow QEMU's
  `hw/loongarch/virt.c` *(unverified)* `[QEMU]`.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | pflash0 firmware image (LoongArch UEFI / ROM) |
| `--drive FILE` | none | raw disk image for VirtIO-blk |
| `--ram MIB` | none | guest RAM size in MiB (default 128) |
| `--model IDX` | none | active machine revision index |
