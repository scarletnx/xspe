<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Apple Bandai Pippin (`src/sys/pippin`)

Hardware description of the Apple / Bandai Pippin multimedia console
(`pippin-atmark` and `pippin-world`), cross-verified against MAME
(`src/mame/apple/pippin.cpp`, `[MAME]`) and PowerPC 32-bit OEA (`[PPC32PEM]`).

## Architecture

- **CPU**: PowerPC 603 at 66 MHz (using `src/isa/ppc` with 32-bit OEA and 4
  IBAT / 4 DBAT via `gekko` until a dedicated `ppc603` model exists; PVR set to
  `00030201h` PowerPC 603 rev 2.1, timebase at 16.5 MHz = 66 MHz / 4).
- **Memory**: 6 MiB RAM (5 MiB system RAM `00000000h`–`004FFFFFh` + 1 MiB
  video/expansion RAM `00500000h`–`005FFFFFh` also visible at `F1000000h`),
  4 MiB Mac/Pippin Boot ROM (`FFC00000h`–`FFFFFFFFh`), and 128 KiB NVRAM
  (`F2000000h`–`F201FFFFh`).
- **TAOS ASIC** (`taos.lisp`, `F0000000h` / `F3000000h`):
  - Video controller: `640x480` and `512x384`, 8-bit CLUT (256-entry RGB888
    RAMDAC) and 16-bit RGB555 (`xRRRRRGGGGGBBBBB`), NTSC (60 Hz) / PAL (50 Hz)
    timing, and 3-tap vertical flicker filter `(prev + 2*cur + next) / 4` ->
    `src/present/`.
  - 32-bit IRQ controller (VBlank, CD-ROM/SCSI, Audio DMA, SCC, P-ADB, Timer)
    driving PowerPC External Interrupt (`0500h`).
  - 6-channel DMA controller (CD-ROM, Audio Out/In, SCC-A/B, Expansion) and
    TAOS memory controller configuration registers.
- **I/O & Media** (`io.lisp`):
  - 4x CD-ROM via reusable NCR 53C9x SCSI (`dev.storage.scsi`) + IDE/ATAPI
    status bridge and ISO 9660 / Apple HFS Master Directory Block (`4244h`)
    disc probe.
  - AppleJack gamepad ports (P-ADB via `dev.input.adb`, bridging host HID
    gamepad + trackball axes/buttons) and GeoPort Zilog SCC 8530
    (`dev.io.z8530`).
- **Sound** (`audio.lisp`):
  - 16-bit signed big-endian stereo AWACS / Screamer-style PCM DMA audio
    controller (44.1 / 29.4 / 22.05 / 14.7 / 11.025 kHz) resampled to 48 kHz
    stereo f32.

## Models (`XSPE_PIPPIN_MODELS`)

| Model | Region / Timing | RAM | ROM | Notes |
| --- | --- | --- | --- | --- |
| `pippin-atmark` | NTSC 60 Hz | 6 MiB | 4 MiB | Bandai Pippin Atmark (Japan, default) |
| `pippin-world` | NTSC/PAL | 6 MiB | 4 MiB | Bandai Pippin @WORLD (US/Europe) |

## Known Gaps

- `src/isa/ppc/model/` does not yet have a dedicated `ppc603.lisp`; Pippin uses
  `gekko` (same 32-bit OEA and 4 IBAT / 4 DBAT architecture) with PVR overridden
  to PowerPC 603 (`00030201h`) and 66 MHz / 16.5 MHz clock/timebase scaling.
- Pippin's cryptographic ROM authentication signature check for retail CD-ROMs
  requires a valid Pippin Boot ROM (`--rom`); HFS file-system traversal beyond
  MDB validation and ISO 9660 boot is left to the Mac/Pippin OS ROM.
- Exact TAOS ASIC register offsets beyond documented Mac/Pippin I/O windows are
  marked `*(unverified)*` pending full hardware/MAME register cross-check.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--rom FILE` | none | 4 MiB boot ROM (`FFC00000h`) |
| `--cdrom FILE` | none | CD-ROM image (ISO 9660 or HFS) |
| `--entry ADDR` | from ROM/ELF | override start address |
| `--no-flicker-filter` | off | disable TAOS 3-tap vertical TV flicker filter |
| `--model-index N` | `0` | subscribed hardware revision index (`0..15`) |
| `--frame-hash N` | `0` | print a display hash every N frames (`0`: never) |
