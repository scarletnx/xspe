<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/a7800: Atari 7800 ProSystem

Atari SALLY 6502C (`src/isa/m6502`, model `mos6502`, cycle-by-cycle `XSPE_M6502_BUS`)
at 1.79 MHz fast (RAM/MARIA/ROM, 4 master clocks) and 1.19 MHz slow (TIA/RIOT, 6
master clocks), MARIA display-list GPU (`src/dev/video/maria`, `0020h`–`003Fh`:
DLL + 4-byte/5-byte DL headers, 160A/160B/320A/320B/320C/320D modes, Kangaroo mode,
transparency, 8K/16K Holey DMA, Indirect character mode, DLI NMI, DMA cycle stealing,
`INPTCTRL` lock, 256-colour NTSC/PAL palettes), TIA (`0000h`–`001Fh`: 2-ch audio via
`src/dev/audio/tiasound`, 2-button ProLine & paddle inputs, 2600 compat lock), RIOT
6532 (`0280h`–`02FFh`: I/O ports, console switches, interval timer, 128B RAM at
`0480h`), 4 KiB Main RAM (`1800h`–`27FFh` with ZP/stack mirrors `0040h`/`0140h`),
4 KiB / 16 KiB BIOS ROM (`F000h`–`FFFFh` / `C000h`–`FFFFh`), and `.a78` header
parser + cartridge mappers (Flat, SuperGame, POKEY@4000, POKEY@0450, SuperRAM,
Absolute, Activision).

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `m6502` (`mos6502`), `a7800hw` models, `dev/video/maria`, `dev/audio/tiasound`, `dev/audio/pokey` |
| `files.cmake` | Load order for the machine description |
| `package.lisp` | `:sys.a7800` package, `a7800hw` model family, and exports |
| `model/a7800_ntsc.lisp`, `model/a7800_pal.lisp` | NTSC (7.16 MHz master, 262 lines) and PAL (7.09 MHz master, 312 lines) `:role :machine` models |
| `sched.lisp` | Master 7.16/7.09 MHz clock timing and flat memory layout |
| `audio.lisp` | Dual TIA + POKEY audio resampled to 48 kHz stereo f32 blocks |
| `riot.lisp` | RIOT 6532 I/O ports, 1.19 MHz interval timer, TIA input/audio bridge, and HID pad |
| `cart.lisp` | `.a78` 128-byte header parser, BIOS loader, and Flat/SuperGame/POKEY/SuperRAM/Absolute/Activision mappers |
| `mem.lisp` | 64 KiB memory map, fast/slow bus stretching, `INPTCTRL` lock, and MARIA DMA bus hook |
| `present.lisp`, `show.lisp` | 320x240 picture hashing and presenter hook |
| `loop.lisp`, `main.lisp` | Power-on reset, master-clock scanline/MARIA/DLI/WSYNC loop, and CLI entry |

## Models

Select with `-DXSPE_A7800HW_MODELS=<model>` (`a7800_ntsc` default, `a7800_pal`).

## Options

The shared options are in [docs/run.md](../../../docs/run.md#options-of-every-machine).

<!-- modes -->
Modes: `hle`, `lle` (the first is the default; `-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | optional 4 KiB (NTSC) or 16 KiB (PAL) Atari 7800 BIOS ROM (required in `lle`) |
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |

## Gaps

- Full cycle-exact Atari 2600 TIA beam scanout inside 7800 2600-compatibility mode (`INPTCTRL` bit 1 = 0) is refused once; use `-DXSPE_MACHINE=a2600` for Atari 2600 cartridges.
- High Score Cartridge (HSC) battery-backed SRAM, AtariVox/SaveKey EEPROM, and XG-1 light gun timing are not described yet.
