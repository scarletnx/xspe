<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/a5200: Atari 5200 SuperSystem

Atari SALLY 6502C (`src/isa/m6502`, model `mos6502`, cycle-by-cycle `XSPE_M6502_BUS`)
at 1.79 MHz (NTSC), 16 KiB RAM (`0000h`–`3FFFh`), GTIA (`C000h`–`C0FFh`: PMG,
priority/collisions, GTIA 9/10/11 modes, `CONSOL` port mux, `TRIG0`–`TRIG3` bottom
fire buttons), ANTIC (`D400h`–`D4FFh`: Display List Modes 2–F, fine H/V scrolling,
DLI/VBI NMI, `WSYNC`, PMG DMA), POKEY (`src/dev/audio/pokey`, `E800h`–`E8FFh`:
4-channel audio, RNG, Timer 1/2/4 IRQs, 4-port analog pots `POT0`–`POT7`, keypad
scan `KBCODE`, and top fire button on `SKSTAT` bit 3), 2 KiB BIOS ROM
(`F800h`–`FFFFh`), and cartridge mappers (4K, 8K, 16K 1-chip, 16K 2-chip, 32K
standard, and Bounty Bob Strikes Back 40K bankswitched).

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `m6502` (`mos6502`), `a5200hw` models, `dev/audio/pokey`, `vk`/`sw` presenter |
| `files.cmake` | Load order for the machine description |
| `package.lisp` | `:sys.a5200` package, `a5200hw` model family, and exports |
| `model/a5200_4port.lisp`, `model/a5200_2port.lisp` | 4-port (1982) and 2-port (1983) `:role :machine` models |
| `sched.lisp` | NTSC 1.79 MHz timing (114 cycles/line, 262 lines/frame) and flat memory layout |
| `audio.lisp` | POKEY 4-channel audio resampled to 48 kHz stereo f32 blocks |
| `antic.lisp` | Full ANTIC Modes 2–F, fine H/V scroll, DLI/WSYNC, and GTIA PMG/priority/collisions/GTIA 9-11 |
| `cart.lisp` | Cartridge loader and mappers (4K/8K, 16K 1-chip, 16K 2-chip, 32K, Bounty Bob 40K) |
| `mem.lisp` | 64 KiB memory map, GTIA/ANTIC/POKEY/analog-pot/keypad I/O, HLE BIOS stub, and 6502 bus |
| `present.lisp`, `show.lisp` | 320x192 picture hashing and presenter hook |
| `loop.lisp`, `main.lisp` | Power-on reset, cycle-accurate loop, HID pad/pot polling, and CLI entry |

## Models

Select with `-DXSPE_A5200HW_MODELS=<model>` (`a5200_4port` default, `a5200_2port`).

## Options

The shared options are in [docs/run.md](../../../docs/run.md#options-of-every-machine).

<!-- modes -->
Modes: `hle`, `lle` (the first is the default; `-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | optional 2 KiB Atari 5200 BIOS ROM (F800h-FFFFh) |
| `--mapper N` | 0: auto | cartridge mapper: 0 auto, 1 32K, 2 16K 1-chip, 3 16K 2-chip, 4 BBSB 40K |
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |

## Gaps

- Cycle-exact ANTIC DMA character-fetch cycle stealing and CX53 Trak-Ball velocity integration are not described yet.
