<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# NeXTcube / NeXTstation (`src/sys/next`)

Hardware description of the NeXT workstation family (`next-cube040`,
`next-cube030`, `next-station`, `next-station-color`), cross-verified against
MAME (`src/mame/next/next.cpp`, `[MAME]`) and the NeXT Hardware Reference
(`[NEXTHW]`).

## Architecture

- **CPU**: Motorola MC68040 (25 / 33 MHz) or MC68030 + MC68882 FPU (25 MHz)
  via `src/isa/m68k/` (`m68040`, `m68030`), 128 KiB Boot ROM (`01000000h`,
  overlaid at `00000000h` on reset), and 8–64 MiB DRAM (`04000000h`).
- **NeXT System ASIC** (`io.lisp`, `dma.lisp`, `bus.lisp`):
  - `INT_STATUS` (`02007000h`) / `INT_MASK` (`02007800h`) with full 7-level
    68k IPL priority encoder.
  - **12-Channel NeXT DMA Controller** (`dma.lisp`, CSRs `02000010h`–`020001F0h`,
    `NEXT`/`LIMIT`/`START`/`STOP` `02004000h`–`0200421Fh`): SCSI, Sound Out,
    Disk/MO/Floppy, Sound In, Printer, SCC, DSP, Ethernet TX/RX, Video, M2R,
    and R2M with `SUPDATE` chaining.
  - System Control Registers `SCR1` (`0200C000h`) and `SCR2` (`0200D000h`),
    Hardclock 16-bit timer (`02016000h`), Microsecond Event Counter
    (`0201A000h`), and bit-banged serial RTC (**MC68HC68T1** on 68030,
    **MCS1850** on 68040) with 32-byte checksummed NVRAM.
- **Peripherals**:
  - Zilog Z8530 SCC (`02018000h`, reusing `dev.io.z8530`).
  - NCR 53C90 SCSI (`02014000h` + `02014020h` DMA/CSR, reusing `dev.storage.scsi`
    and `dev.storage.blk`).
  - Fujitsu MB8795 Ethernet (`02010000h`).
  - Intel 82077AA Floppy (`02014100h`, reusing `dev.storage.fdc`) and Canon
    Magneto-Optical (MO) drive controller (`02012000h`).
  - **Motorola DSP56001** Host Interface (`dsp56k.lisp`, `02008000h`: `ICR`,
    `CVR`, `ISR`, `IVR`, `TXH/M/L`, `RXH/M/L`).
  - **Soundbox / KMS** (`io.lisp`, `0200E000h`): keyboard/mouse serial bus
    bridged to host HID + 44.1 kHz 16-bit stereo Sound Out DMA resampled to
    48 kHz stereo f32.
  - **MegaPixel Display** (`video.lisp`, `1120x832` 2-bpp greyscale at
    `0B000000h`) and **NeXTstation Color** (`1120x832` 12-bit `RGB444x` / 16-bit
    at `0C000000h` with Bt463 RAMDAC at `0201C000h`) -> `src/present/`.

## Models (`XSPE_NEXT_MODELS`)

| Model | CPU | Clock | DRAM | Display | RTC | Storage |
| --- | --- | --- | --- | --- | --- | --- |
| `next-cube040` | MC68040 | 25 MHz | 64 MiB | 1120x832 2-bpp Mono | MCS1850 | SCSI + Floppy + MO (default) |
| `next-cube030` | MC68030 | 25 MHz | 16 MiB | 1120x832 2-bpp Mono | MC68HC68T1 | SCSI + MO |
| `next-station` | MC68040 | 25 MHz | 32 MiB | 1120x832 2-bpp Mono | MCS1850 | SCSI + Floppy |
| `next-station-color` | MC68040 | 25 MHz | 32 MiB | 1120x832 12-bit Color | MCS1850 | SCSI + Floppy |

## Known Gaps

- Motorola DSP56001 has no ISA description in `src/isa/` yet; the 8-byte Host
  Interface (`02008000h`) handles register/bootstrap/IRQ handshakes cleanly and
  counts/logs a refusal when DSP56001 program execution is invoked.
- MB8795 Ethernet implements register state, MAC address, and internal loopback
  bookkeeping, without host network tap/socket bridge yet.
- Canon Magneto-Optical drive exposes register state and status flags; active
  block storage boots through the NCR 53C90 SCSI (`--disk`) and 82077AA floppy
  (`--floppy`) devices.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--rom FILE` | none | 128 KiB boot ROM (`01000000h`) |
| `--disk FILE` | none | SCSI hard disk image attached to NCR 53C90 ID 0 |
| `--floppy FILE` | none | floppy disk image attached to Intel 82077AA drive 0 |
| `--entry ADDR` | from ROM/ELF | override start address |
| `--model-index N` | `0` | subscribed hardware revision index (`0..15`) |
| `--frame-hash N` | `0` | print a display hash every N frames (`0`: never) |
