<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/atari800: Atari 800 Home Computer

MOS 6502 (`src/isa/m6502`, model `mos6502`, cycle-by-cycle `XSPE_M6502_BUS`) at
1.79 MHz (NTSC) / 1.77 MHz (PAL), Atari POKEY (`src/dev/audio/pokey`, `D200h`–`D2FFh`:
4-channel poly-counter audio, `RANDOM` LFSR, Timer 1/2/4 IRQs and keyboard),
Motorola MC6821 PIA (`src/dev/io/m6821`, `D300h`–`D3FFh`: joystick ports),
ANTIC Display List DMA (`D400h`–`D4FFh`: Modes 2–F, fine H/V scrolling `HSCROL`/`VSCROL`,
LMS, JMP/JVB, per-scanline DLI NMI, VBI NMI, `WSYNC` CPU halt, PMG DMA) + GTIA
(`D000h`–`D0FFh`: Player-Missile Graphics, `PRIOR` priority/5th-player/multi-colour/GTIA
9/10/11 modes, all 16 collision latches `M0PF`–`P3PL` and `HITCLR`, `TRIG0`–`TRIG3`
latching, 128-colour NTSC/PAL palettes), 48 KiB RAM, NTSC/PAL `:role :machine` models,
and `.XEX` / cartridge ROM loader.

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `m6502` (`mos6502`), `atari800hw` models, `dev/audio/pokey`, `dev/io/m6821`, `vk`/`sw` presenter |
| `files.cmake` | Load order for the machine description |
| `package.lisp` | `:sys.atari800` package, `atari800hw` model family, and exports |
| `model/a800_ntsc.lisp`, `model/a800_pal.lisp` | NTSC (1.79 MHz, 262 lines) and PAL (1.77 MHz, 312 lines) `:role :machine` models |
| `sched.lisp` | NTSC/PAL timing and flat memory layout |
| `audio.lisp` | POKEY 4-channel audio resampled to 48 kHz stereo f32 blocks |
| `antic.lisp` | Full ANTIC Modes 2–F, fine H/V scroll, DLI/WSYNC, and GTIA PMG/priority/collisions/GTIA 9-11 |
| `mem.lisp` | 64 KiB memory map, GTIA/POKEY/PIA/ANTIC decode, and 6502 bus hooks |
| `loader.lisp` | Atari DOS `.XEX` segmented binary, 8/16 KiB cartridge ROM, and optional `--os` loader |
| `present.lisp`, `show.lisp` | 320x192 picture hashing and presenter hook |
| `loop.lisp`, `main.lisp` | Power-on reset, cycle-accurate POKEY/ANTIC/DLI/VBI/WSYNC loop, and CLI entry |

## Models

Select with `-DXSPE_ATARI800HW_MODELS=<model>` (`a800_ntsc` default, `a800_pal`).

## Options

The shared options are in [docs/run.md](../../../docs/run.md#options-of-every-machine).

<!-- modes -->
Modes: `hle`, `lle` (the first is the default; `-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--os FILE` | none | optional 10 KiB Atari 800 OS ROM (D800h-FFFFh) |

## Gaps

- SIO serial floppy/cassette bus (1050/810 disk drive protocol) and cycle-exact ANTIC DMA bus cycle stealing per character fetch are not described yet.

## Tests

In an `atari800` build (`tests/sys/atari800/tests.cmake`):

- `atari800_dev`: GTIA 128-colour palette, ANTIC Display List Modes E & F rendering, POKEY `RANDOM` & Timer 1 IRQ, and MC6821 PIA I/O.
- `atari800_low` / `lower_atari800_low`: runs a synthetic 6502 `.XEX` building an ANTIC Mode E display list + GTIA colours, generating POKEY tone audio, handling ANTIC VBI NMIs and POKEY Timer 1 IRQs, and verifying pixels, frame hash, and audio output.
- `atari800_kit`: runs a generated `.XEX` in the `atari800` binary and checks `--frame-hash 1` and `--peek`.
