<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Bandai WonderSwan / WonderSwan Color / SwanCrystal (`src/sys/wswan`)

Hardware description of the Bandai **WonderSwan** (1999), **WonderSwan Color** (2000), and **SwanCrystal** (2002) handheld consoles in package `SYS.WSWAN` (`[MAME]` `src/mame/bandai/wswan.cpp`, `wswan_v.cpp`, `wswan_s.cpp`, `src/devices/bus/wswan/rom.cpp`).

## Hardware Architecture

- **CPU:** NEC **V30MZ** 16-bit x86 at 3.072 MHz, executed on `src/isa/x86` (`isa.i386` real-address mode with 20-bit physical wrap and `FFFF:0000` reset vector).
- **Memory & EEPROM (`bus.lisp`, `cart.lisp`):**
  - 16 KiB internal RAM (`wswan`, `90h` open bus above `3FFFh`) or 64 KiB internal RAM (`wscolor`, `swancrystal`).
  - 1 KiB (`wswan`) or 2 KiB (`wscolor`, `swancrystal`) internal 93LCx6 EEPROM (`BAh–BFh`).
  - Bandai 2001/2003 cartridge mapper (`C0h–CFh`): ROM/SRAM banking, cartridge EEPROM (`C4h–C8h`), Seiko S-3511A RTC (`CAh–CBh`), `.ws`/`.wsc` footer loader.
- **PPU (`ppu.lisp`):** ASWAN / SPHINX 224×144 LCD (horizontal and 90° CCW vertical orientation), mono 8-shade LUT and 16×4 palettes, WSC 12-bit 4096-colour 16×16 palette in `FE00h–FFFFh`, 2bpp planar, 4bpp planar, and 4bpp packed modes, dual scrolling tilemaps (`SCR1`/`SCR2`) with `SCR2` window, 128 sprites (`SPR`) with priority & window clipping, HBlank/VBlank/Line-compare IRQs, GDMA/SDMA.
- **Audio (`sound.lisp`):** 4 wavetable channels (ch2 8-bit PCM voice, ch3 hardware sweep, ch4 15-bit LFSR noise) + WSC HyperVoice stereo PCM -> 48 kHz stereo f32.

## Revisions (`model/`)

- `wswan`: Original monochrome WonderSwan (16 KiB RAM, 1 KiB EEPROM, ASWAN).
- `wscolor` *(default)*: WonderSwan Color (64 KiB RAM, 2 KiB EEPROM, SPHINX, GDMA/SDMA, HyperVoice).
- `swancrystal`: SwanCrystal (SPHINX2 TFT active-matrix variant).

## Documented Gaps

- Runs on `src/isa/x86` `i486` in 16-bit real mode; V30MZ-specific cycle timings and NEC-only undocumented opcodes (if any) are not modelled separately from IA-32 real mode.
- Serial link (`B1h`/`B3h`) returns TX-ready loopback status only; external link-cable peer transport is not wired yet.
- Internal WonderSwan boot ROM splash screen is bypassed (`SYS_CTRL1` lockout bit pre-set so cartridges boot directly from `FFFF:0000`).

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | `0` | print a hash of the screen every N frames (`0`: never) |
| `--rotate MODE` | `2` | orientation: `0` horizontal, `1` vertical, `2` auto |
