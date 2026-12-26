<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Atari Lynx / Lynx II (`src/sys/lynx`)

Hardware description of the Atari **Lynx** (1989) and **Lynx II** (1991) handheld consoles in package `SYS.LYNX` (`[MAME]` `src/mame/atari/lynx.cpp`, `src/devices/sound/lynx.cpp`).

## Hardware Architecture

- **CPU:** **65SC02** (`src/isa/m6502`, model `g65sc02`, cycle-by-cycle bus via `XSPE_M6502_BUS`) at 4 MHz (16 MHz / 4).
- **Memory & Banking (`bus.lisp`):** 64 KiB RAM (`0000h–FFFFh`), 512-byte Boot ROM (`FE00h–FFFFh`), `MAPCTL` (`FFF9h`) gating Suzy/Mikey/ROM/Vectors, and cartridge block address shift register (`SYSCTL1`/`IODAT`, `RCART0`/`RCART1`).
- **Suzy (`suzy.lisp`, `FC00h–FCFFh`):**
  - Hardware sprite engine: SCB chain traversal, literal & packed RLE bit-streams, arbitrary 8.8 scaling, per-line horizontal stretching & tilting, 4-quadrant rendering, all 8 sprite types (`Background`, `Bg No-Collide`, `Boundary Shadow`, `Boundary`, `Normal`, `Non-Collideable`, `XOR`, `Shadow`), hardware collision buffer & depository.
  - Math coprocessor (`FC52h–FC6Fh`): 16×16→32 signed/unsigned multiply (with optional accumulate) and 32÷16 unsigned divide.
  - Joystick (`FCB0h`), switches (`FCB1h`), cartridge strobe (`FCB2h–FCB3h`).
- **Mikey (`mikey.lisp`, `FD00h–FDFFh`):**
  - 160×102 12-bit RGB444 (4096-colour, 16-colour palette) LCD display controller with DMA from `DISPADR` and screen flip.
  - 8 cascaded timers (`TIM0–TIM7`: 1–64 µs prescalers or linked cascades `0→2→4`, `1→3→5→7`).
  - 4-channel 12-bit LFSR audio (backup, polynomial feedback taps, integrate mode) + Lynx II per-channel stereo attenuation (`FD40h–FD43h`), panning (`FD44h`), and mute (`FD50h`) -> 48 kHz stereo f32.
  - ComLynx UART (`FD8Ch–FD8Dh`).
- **Loader (`loader.lisp`):** `.lnx` (64-byte header), `.lyx` (raw headerless), `.o` (BLL homebrew), and optional `--bios` 512 B Boot ROM (with HLE boot stub fallback).

## Revisions (`model/`)

- `lynx1`: Original Atari Lynx (mono 4-channel LFSR audio).
- `lynx2` *(default)*: Atari Lynx II (stereo panning/attenuation and LCD power control).

## Documented Gaps

- Encrypted commercial `.lnx` cartridge decryption requires the official 512 B Boot ROM via `--bios` (the built-in HLE stub boots `.o` homebrew executables directly without RSA decryption).
- ComLynx UART (`FD8Ch–FD8Dh`) provides TX-ready / loopback status; external multi-console serial transport is not wired yet.
- Suzy sprite execution runs instantaneously on `SPRGO`/`CPUSLEEP` rather than stealing exact bus cycles from the 65SC02.

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | optional 512 B boot ROM (`FE00h-FFFFh`) |
| `--frame-hash N` | `0` | print a hash of the screen every N frames (`0`: never) |
