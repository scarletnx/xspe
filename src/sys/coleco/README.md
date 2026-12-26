<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/coleco: ColecoVision

Zilog Z80 (`src/isa/z80`, 3.579545 MHz NTSC / 3.546895 MHz PAL), Texas Instruments
TMS9918A/TMS9928A/TMS9929A VDP (`src/dev/video/tms9918`, ports `A0h`–`BFh`, cycle-accurate
scanline 5th-sprite & sprite-collision flags, VBlank wired to Z80 NMI), Texas Instruments
SN76489 PSG (`src/dev/audio/sn76489`, ports `E0h`–`FFh`), Opcode Super Game Module (32 KiB
expansion RAM via ports `53h`/`7Fh` BIOS swap + `src/dev/audio/ay8910` AY-3-8910 PSG at ports
`50h`/`51h`/`52h`), 1 KiB stock Work RAM mirrored across `6000h`–`7FFFh`, dual-mode
joystick/keypad + Roller Controller / Super Action Controller quadrature spinners (Z80 IRQ) and
extra SAC keypad codes (`04h`/`08h`), optional 8 KiB BIOS ROM, and standard (`<=32 KiB`) /
MegaCart (`<=1 MiB`, `FFC0h`–`FFFFh` 16 KiB bankswitching) cartridge loader.

## Models (`XSPE_COLECO_MODELS`)

| Model | Features | Notes |
|---|---|---|
| `coleco-ntsc` (default) | `:ntsc` | NTSC TMS9928A, 3.579545 MHz, 262 scanlines (~59.92 Hz) |
| `coleco-pal` | `:pal` | PAL TMS9929A, 3.546895 MHz, 313 scanlines (50 Hz) |
| `coleco-sgm` | `:ntsc :sgm` | NTSC + Opcode Super Game Module (32 KiB RAM + AY-3-8910 PSG) |

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `z80`, `dev/video/tms9918`, `dev/audio/sn76489`, machine revisions (`coleco-ntsc` default), `hle`/`lle` modes |
| `files.cmake` | Load order including `dev/audio/ay8910` and `model/*.lisp` |
| `package.lisp` | `:sys.coleco` package and exports |
| `model/*.lisp` | Hardware revision models (`coleco-ntsc`, `coleco-pal`, `coleco-sgm`) |
| `sched.lisp` | NTSC/PAL timing, memory regions (`+ram+`, `+bios+`, `+sgm-ram+`, `+cart+`) and shared state |
| `audio.lisp` | SN76489 + SGM AY-3-8910 PSGs resampled to 48 kHz stereo f32 blocks |
| `mem.lisp` | Mirrored RAM, SGM 32 KiB RAM & ports `50h`–`53h`/`7Fh`, MegaCart `FFC0h`–`FFFFh`, controller/SAC/spinner mux |
| `cart.lisp` | Standard (`<=32 KiB`) & MegaCart (`<=1 MiB`) ROM loader (`55h AAh` header) and optional `--bios` loader |
| `present.lisp`, `show.lisp` | 256x192 picture hashing and presenter hook |
| `loop.lisp`, `main.lisp` | Power-on reset, stub BIOS NMI/RST/IRQ trampoline, NTSC/PAL scanline loop, and CLI entry |

## Options

The shared options are in [docs/run.md](../../../docs/run.md#options-of-every-machine).

<!-- modes -->
Modes: `hle` (the first is the default; `-DXSPE_MODE`), `lle`.

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--bios FILE` | none | optional 8 KiB ColecoVision BIOS ROM |
| `--sgm` | 0: off | enable Opcode Super Game Module (32 KiB RAM + AY-3-8910 PSG) |

## Gaps

- Expansion Module #1 (Atari 2600 adapter) and Coleco Adam computer expansion (AdamNet, SmartWriter, digital data packs) are not described yet.

## Tests

In a `coleco` build (`tests/sys/coleco/tests.cmake`):

- `coleco_dev`: 1 KiB RAM mirroring across `6000h`–`7FFFh`, controller joystick/keypad mode switching, TMS9918A Graphics II + VBlank NMI delivery, and SN76489 tone synthesis.
- `coleco_low` / `lower_coleco_low`: boots a synthetic `55h AAh` Z80 cartridge that renders Graphics II patterns and a sprite, handles VBlank NMI at `8021h` to animate the sprite across frames, plays an SN76489 tone, and verifies deterministic 256x192 pixels, frame hash, and non-zero audio.
- `coleco_kit`: runs a generated `.col` cartridge in the `coleco` binary and checks `--frame-hash 1` and `--peek`.
