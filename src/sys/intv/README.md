<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/intv: Mattel Intellivision

General Instrument CP1610 (`src/isa/cp1610`, 894.886 kHz NTSC / 1.0 MHz PAL), STIC AY-3-8900
160x192 display processor (Color Stack, Foreground/Background, Colored Squares, 8 MOBs with
pixel-level collision latches, fine scrolling and VBlank register locking), AY-3-8914 PSG
(Mattel register map, 3 tone + noise + envelope + dual 16-direction disc/keypad hand controllers),
240 B 8-bit Scratchpad RAM, 352-word 16-bit System RAM (BACKTAB), EXEC ROM, GROM, GRAM, optional
Intellivoice (`SP0256-012`) and Entertainment Computer System (ECS) hooks, and `.int`/`.bin`/`.rom`
(Intellicart/CC3 + Mattel page-flipping) cartridge loaders.

## Models (`XSPE_INTV_MODELS`)

| Model | Features | Notes |
|---|---|---|
| `intv` (default) | `:ntsc` | Original Master Component (Model 2609), 894.886 kHz, 262 lines |
| `intv2` | `:ntsc :intv2` | Intellivision II (Model 5872), adds `0400h`–`04FFh` EXEC2 ROM |
| `intv-ecs` | `:ntsc :ecs` | Master Component + ECS (`4000h`–`4FFFh` RAM, 2nd AY-3-8914 at `00F0h`–`00FFh`, banked ROMs) |
| `intv-pal` | `:pal` | PAL Intellivision, 1.0 MHz, 312 lines (50 Hz) |

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `cp1610`, machine revisions (`intv` default), `hle`/`lle` modes, `vk`/`sw` presenter |
| `files.cmake` | Load order for the machine description |
| `package.lisp` | `:sys.intv` package and exports |
| `model/*.lisp` | Hardware revision models (`intv`, `intv2`, `intv-ecs`, `intv-pal`) |
| `sched.lisp` | NTSC/PAL clocks, scanline constants, memory layout and shared state |
| `audio.lisp` | Master & ECS AY-3-8914 PSGs (Mattel register map + 2-bit env scaling) to 48 kHz f32 |
| `stic.lisp` | AY-3-8900 STIC renderer, 16-colour palette, 8 MOBs, collisions, built-in GROM |
| `mem.lisp` | 16-bit word memory map, STIC window locking, Intellivoice, ECS, hand controllers |
| `cart.lisp` | `.int`/`.bin` & `.rom` (Intellicart/CC3) loaders, `--exec`/`--grom`/`--ecs-rom`, HLE stub EXEC |
| `present.lisp`, `show.lisp` | 160x192 picture hashing and presenter hook |
| `loop.lisp`, `main.lisp` | Power-on reset, scanline/VBlank `INTRM` loop, and CLI entry |

## Options

The shared options are in [docs/run.md](../../../docs/run.md#options-of-every-machine).

<!-- modes -->
Modes: `hle` (the first is the default; `-DXSPE_MODE`), `lle`.

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--exec FILE` | none | optional 8 KiB Intellivision EXEC ROM (`1000h`–`1FFFh`) |
| `--grom FILE` | none | optional 2 KiB Intellivision GROM (`3000h`–`37FFh`) |
| `--ecs-rom FILE` | none | optional 24 KiB ECS ROM (for `intv-ecs`) |
| `--voice` | 0: off | enable Intellivoice (`SP0256-012`) at `0080h`–`0081h` |

## Gaps

- Intellivoice `SP0256-012` models bus status, load-address and 64-word FIFO handshaking without full LPC-12 allophone audio synthesis yet.
- ECS cassette tape I/O and keyboard/synthesizer matrix scanning are stubbed to idle.
