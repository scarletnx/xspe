<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/xegs: Atari XE Game System (XEGS)

Atari SALLY 6502C (`src/isa/m6502`, model `mos6502`, cycle-by-cycle `XSPE_M6502_BUS`)
at 1.79 MHz (NTSC) / 1.77 MHz (PAL), 64 KiB RAM (`0000h`–`FFFFh`), GTIA
(`D000h`–`D0FFh`: PMG, priority/collisions, GTIA 9/10/11 modes, `TRIG2` detachable
keyboard detection, `TRIG3` cartridge sense), POKEY (`src/dev/audio/pokey`,
`D200h`–`D2FFh`: 4-ch poly audio, RNG, Timer 1/2/4 IRQs, keyboard), Motorola MC6821
PIA (`src/dev/io/m6821`, `D300h`–`D3FFh`: Port A joysticks, Port B MMU banking for
OS ROM `C000h–FFFFh`, BASIC `A000h–BFFFh`, built-in Missile Command `A000h–BFFFh`,
and Self-Test `5000h–57FFh`), ANTIC (`D400h`–`D4FFh`: Display List Modes 2–F, fine
H/V scrolling, DLI/VBI NMI, `WSYNC`, PMG DMA), 32 KiB system ROM, XEGS bankswitched
cartridges (`D500h`–`D5FFh`: 32/64/128 KiB switchable and non-switchable), and
`.XEX` / `.CAR` / raw ROM loader.

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `m6502` (`mos6502`), `xegshw` models, `dev/audio/pokey`, `dev/io/m6821`, `vk`/`sw` presenter |
| `files.cmake` | Load order for the machine description |
| `package.lisp` | `:sys.xegs` package, `xegshw` model family, and exports |
| `model/xegs_ntsc.lisp`, `model/xegs_pal.lisp` | NTSC (1.79 MHz, 262 lines) and PAL (1.77 MHz, 312 lines) `:role :machine` models |
| `sched.lisp` | NTSC/PAL timing and flat guest memory layout (64 KiB RAM, 32 KiB Sys ROM, 128 KiB Cart) |
| `audio.lisp` | POKEY 4-channel audio resampled to 48 kHz stereo f32 blocks |
| `antic.lisp` | Full ANTIC Modes 2–F, fine H/V scroll, DLI/WSYNC, and GTIA PMG/priority/collisions/TRIG2 |
| `loader.lisp` | `.XEX` executable, `.CAR` header, 8K/16K/32K/64K/128K XEGS cart, and 32 KiB system ROM loader |
| `mem.lisp` | 64 KiB memory map, PIA Port B MMU, `D500h` XEGS bankswitching, and 6502 bus |
| `present.lisp`, `show.lisp` | 320x192 picture hashing and presenter hook |
| `loop.lisp`, `main.lisp` | Power-on reset, cycle-accurate loop, and CLI entry |

## Models

Select with `-DXSPE_XEGSHW_MODELS=<model>` (`xegs_ntsc` default, `xegs_pal`).

## Options

The shared options are in [docs/run.md](../../../docs/run.md#options-of-every-machine).

<!-- modes -->
Modes: `hle`, `lle` (the first is the default; `-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--rom FILE` | none | optional 32 KiB XEGS system ROM (8K Missile Command + 8K BASIC + 16K OS; required in `lle`) |
| `--keyboard` | off | attach detachable XEGS keyboard (`GTIA TRIG2 = 0`; detached = `1` boots Missile Command) |
| `--mapper N` | 0: auto | cartridge mapper: 0 auto, 1 XEGS non-switchable, 2 XEGS switchable |
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |

## Gaps

- SIO serial floppy/cassette bus, XG-1 light gun timing, and cycle-exact ANTIC DMA character-fetch cycle stealing are not described yet.
