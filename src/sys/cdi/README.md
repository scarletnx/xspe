<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Philips CD-i (`src/sys/cdi`)

Hardware description of the Philips Compact Disc Interactive (CD-i) multimedia
player family (`cdi210`, `cdi220`, `cdi450`, `cdi910`), cross-verified against
MAME (`cdi.cpp`, `mcd212.cpp`, `cdicdic.cpp`, `[MAME]`) and the Philips
SCC68070 User Manual (`[SCC68070UM]`).

## Architecture

- **CPU**: Philips SCC68070 at 15.5 MHz (`src/isa/m68k/model/scc68070.lisp`,
  68000-compatible core with 32-bit internal peripheral bus).
- **SCC68070 On-Chip Peripherals** (`scc.lisp`, `80001000h`–`8000807Fh`):
  LIR latched interrupt controller, PICR1/PICR2 interrupt priority registers,
  I2C bus controller, UART, 16-bit timers T0/T1/T2 with reload/match/capture,
  2-channel DMA controller (Channel 1 wired to CDIC, Channel 2 general), and
  8-segment MMU descriptor table.
- **MCD212 VDSC** (`mcd212.lisp`, `004FFFE0h`–`004FFFFFh`):
  Dual 512 KiB video RAM banks (Plane A at `000000h`, Plane B at `200000h`),
  512 KiB System ROM (`400000h`, reset vector overlay at `000000h`), ICA/DCA
  display control program interpreter, 256-entry CLUT (4 banks x 64 RGB888),
  DYUV, CLUT4/CLUT7/CLUT8, RGB555, QHY, RL3/RL7 run-length decoders, matte,
  colour-key/bit/region transparency, backdrop, weight-factor blending, and
  16x16 hardware cursor outputting `384x280` (normal) or `768x560` (high-res)
  via `src/present/`.
- **CDIC** (`cdic.lisp`, `00300000h`–`00303FFFh`):
  16 KiB buffer RAM, Mode 2 Form 1 (2048 B) and Form 2 (2324 B) CD-ROM sector
  reader, XA subheader filtering, DMA handshake with SCC68070 DMA Channel 1,
  and CD-i ADPCM Level A (8-bit 37.8 kHz), Level B (4-bit 37.8 kHz) and
  Level C (4-bit 18.9 kHz) stereo/mono audio decoder resampled to 48 kHz
  stereo f32.
- **SLAVE MCU, NVRAM/RTC & DVC** (`slave.lisp`):
  SLAVE front-panel/IR/pointing MCU (`00310000h`–`0031FFFFh`) bridged to host
  HID/pointer, 8 KiB MK48T08 Timekeeper NVRAM + BCD RTC (`00320000h`), and
  optional Digital Video Cartridge (DVC / MPEG-1) register hooks (`00E00000h`).

## Models (`XSPE_CDI_MODELS`)

| Model | Region / Timing | RAM | ROM | Notes |
| --- | --- | --- | --- | --- |
| `cdi210` | PAL 50 Hz (312 lines) | 1 MiB | 512 KiB | Mono-II/III consumer player |
| `cdi220` | PAL 50 Hz (312 lines) | 1 MiB | 512 KiB | Mono-I/II flagship player (default) |
| `cdi450` | PAL 50 Hz (312 lines) | 1 MiB | 512 KiB | Mono-IV compact player |
| `cdi910` | NTSC 60 Hz (262 lines) | 1 MiB | 512 KiB | North American Mono-I flagship |

## Known Gaps

- `src/isa/m68k/model/scc68070.lisp` currently sets `:addr-bits 24`, which masks
  bit 31 before `m68k-bus-*` receives an address. `bus.lisp` maps the full
  32-bit SCC68070 internal peripheral range `80001000h`–`8000807Fh` as required
  by hardware; updating `scc68070.lisp` to `:addr-bits 32` is needed so CPU
  accesses reach on-chip peripherals without truncation.
- Digital Video Cartridge (DVC / FMV) MPEG-1 bitstream decoding is not
  implemented; DVC command writes count and log a clean refusal rather than
  returning silent corrupt video.
- SCC68070 on-chip MMU segment descriptors are tracked in registers, but
  instruction-level virtual-to-physical translation is not hooked into
  `src/isa/m68k/mmu.lisp` yet.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--rom FILE` | none | 512 KiB CD-i system ROM image (`00400000h`) |
| `--dvc` | off | enable optional Digital Video Cartridge slot presence |
| `--model-index N` | `0` | subscribed CD-i revision index (`0..15`) |
| `--frame-hash N` | `0` | print a display hash every N frames (`0`: never) |
