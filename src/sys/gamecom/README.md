<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Tiger Game.com (`src/sys/gamecom`)

Hardware description of the Tiger Electronics **Game.com** (1997) handheld console in package `SYS.GAMECOM` (`[MAME]` `src/mame/tiger/gamecom.cpp`, `gamecom_v.cpp`, `gamecom_a.cpp`, `src/devices/cpu/sm8500/sm8500.cpp`).

## Hardware Architecture

- **CPU:** Sharp **SM8521** (`src/isa/sm8500`, model `sm8521`) at 5.5296 MHz (11.0592 MHz / 2).
- **Memory & Cartridges (`bus.lisp`, `loader.lisp`):**
  - `0000h–007Fh`: SM8521 SFRs (interrupts, GPIO, MMU, timers, LCD, DMA, sound).
  - `0080h–03FFh`: Internal RAM (1 KiB total with SFR page).
  - `1000h–1FFFh`: 4 KiB internal system ROM (`--bios`, or minimal reset stub).
  - `2000h–9FFFh`: Four 8 KiB banked cartridge windows (`MMU0–MMU3`) across dual cartridge slots (`slot0` / `slot1`, up to 2 MiB each).
  - `A000h–DFFFh`: 16 KiB dual VRAM bank window (or bank 4 ROM).
  - `E000h–FFFFh`: 8 KiB external work RAM.
- **Video (`lcd.lisp`):** 200×160 4-shade STN LCD (`LCC`/`LCH`/`LCV`/`LCX`/`LCY`/`LCP`), 2× 16 KiB VRAM banks, and hardware 2D DMA bit-blitter with H/V flip, transparent skip, 2bpp palette remapping, and DMA completion IRQ.
- **Audio (`sound.lisp`):** 4 channels (2× programmable square PSG + 8-bit PCM DAC + 15-bit LFSR noise) mixed to 48 kHz stereo f32.
- **Input (`bus.lisp`):** 8-way D-pad, A/B/C/D/Pause/Menu buttons, and 13×10 resistive touchscreen grid.

## Revisions (`model/`)

- `gamecom`: Standard Tiger Game.com (`:role :machine`).

## Documented Gaps

- Exact SM8521 custom SFR register offsets for LCD/DMA/Sound (`0030h–0059h`) are marked `*(unverified)*` pending byte-for-byte cross-check against MAME `gamecom.cpp` and Sharp SM8521 documentation.
- Serial modem / Tiger.net link port is not wired yet.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | optional 4 KiB SM8521 internal system ROM |
| `--slot1 FILE` | none | optional secondary cartridge ROM for slot 1 |
| `--frame-hash N` | `0` | print a hash of the screen every N frames (`0`: never) |
