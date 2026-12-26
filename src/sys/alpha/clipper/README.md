<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Alpha Clipper (DEC/Compaq 21272 Tsunami / Typhoon)

DEC/Compaq AlphaServer DS10 / DP264 / Clipper board (`:role :machine` family `clipper`)
built around the Alpha 21264A (`ev67`) processor and the 21272 Tsunami/Typhoon core logic
chipset (`Cchip`, `Dchip`, `Pchip0`) with PCI bus 0 and Cypress 82C693 ISA peripherals:

* **CPU**: Alpha 21264A (`ev67`, `src/isa/alpha`), 64-bit little-endian, PALcode trap
  dispatch (`alpha-deliver-exception`, `ev67-step-sys`) and 3/4-level MMU.
* **Chipset**: 21272 Cchip (`0x801A0000000`), Dchip (`0x801B0000800`), Pchip0
  (`0x80180000000`) with PCI0 memory (`0x80000000000`), I/O (`0x801FC000000`), config
  (`0x801FE000000`), and IACK (`0x801F8000000`) windows `[21272HRM]` `[QEMU]` *(unverified)*.
* **Devices** (`src/dev/`): PCI bus (`dev/bus/pci`), dual 8259A PICs (`dev/irq/i8259`),
  8254 PIT (`dev/timer/i8254`), MC146818 RTC (`dev/timer/rtc`), NS16550A COM1 UART
  (`dev/io/uart`), primary/secondary ATA IDE (`dev/storage/ata`, `dev/storage/blk`), and
  PCI standard VGA (`dev/video/vga`).
* **Boot**: PALcode/SRM firmware (`--bios`), ELF64 (`EM_ALPHA`, `0x9026`) or raw kernel
  image (`IMAGE`), and SRM HWRPB setup at `0x10000` `[AAH]` `[QEMU]` *(unverified)*.

> **Note on CPU bus hook**: `src/isa/alpha` currently accesses guest RAM via flat
> `mem-read`/`mem-write` (it does not yet declare `XSPE_ALPHA_BUS`). `board.lisp` provides
> the complete 44-bit `clipper-phys-read`/`clipper-phys-write` decode for chipset CSRs,
> PCI, ISA devices, and `machine-peek`, ready to attach directly once `isa.alpha` gains a
> `defbus` hook.

## References

* Alpha Architecture Handbook `[AAH]`
* Compaq Alpha 21264 Hardware Reference Manual `[EV6HRM]`
* Compaq 21272 Core Logic Chipset Technical Reference Manual `[21272HRM]`
* QEMU `hw/alpha/dp264.c` & `hw/alpha/typhoon.c` memory map, IRQ routing, and HWRPB layout `[QEMU]` *(unverified)*

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | PALcode / SRM firmware image (ELF64 or raw binary) |
| `--board N` | none | subscribed board model index when multiplexed |
| `--cdrom VALUE` | none | option `--cdrom` |
| `--commit [NAME]` | none | commit disk overlays into their images before the run |
| `--hda FILE` | none | disk image for hda (writes go to overlay) |
| `--hda-rw FILE` | none | read-write disk image for hda (written in place) |
| `--hdb FILE` | none | disk image for hdb (writes go to overlay) |
| `--hdb-rw FILE` | none | read-write disk image for hdb (written in place) |
| `--hdc FILE` | none | disk image for hdc (writes go to overlay) |
| `--hdc-rw FILE` | none | read-write disk image for hdc (written in place) |
| `--hdd FILE` | none | disk image for hdd (writes go to overlay) |
| `--hdd-rw FILE` | none | read-write disk image for hdd (written in place) |
| `--vgabios VALUE` | none | option `--vgabios` |
| `-m SIZE` | default | guest RAM size |
