<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/sms: Sega Master System

8-bit Z80 home console built around the Sega 315-5124 Mode 4 VDP and SN76489 PSG (`XSPE_MACHINE=sms`, package `:sys.sms`).

## Architecture

| Subsystem | Implementation |
|---|---|
| CPU | Zilog Z80 at 3.579545 MHz (`src/isa/z80`), 228 T-states/line, 262 NTSC lines/frame |
| Video | Sega 315-5124/5246/5378 VDP Mode 4 (`vdp.lisp`): 16 KiB VRAM, 32-byte RGB222 CRAM (64-byte 12-bit BGR444 latch on Game Gear), 256×192 4-bpp scrolling tilemap, 64 sprites, sprite overflow & collision flags, H-counter TH latch, V-counter jump-back, VBlank & Line IRQs |
| Audio | The VDP's PSG (`src/dev/audio/sn76489`, model `segapsg`, ports `40h–7Fh`, 48 kHz stereo `f32`) + Mark III YM2413 FM unit register/control ports (`F0h–F2h`) and Game Gear stereo panning (`06h`) |
| Memory & Mapper | 8 KiB mirrored Work RAM (`C000h–FFFFh`), Sega (`FFFCh–FFFFh`), Codemasters (`0000h`/`4000h`/`8000h` + 8 KiB SRAM) and Korean (`A000h`) mappers |
| Input & Models | Active-low dual-pad ports `DCh` / `DDh`, port `3Eh`/`3Fh` memory & TH/TR region loopback, Game Gear I/O `00h–06h`; `defmodel` revisions `mark3`, `sms1`, `sms2`, `sms_gg` (`-DXSPE_SMS_MODELS`) |
| Loader | `.sms` / `.rom` up to 1 MiB (automatically strips 512-byte copier headers) |

## Files

- `machine.cmake`, `files.cmake`, `package.lisp`, `model/`: build, package & hardware revision `defmodel`s (`mark3`, `sms1`, `sms2`, `gg`)
- `sched.lisp`: clocks, flat guest memory layout, CPU & scanline counters
- `vdp.lisp`: Sega 315-5124 VDP registers, CRAM/VRAM ports; the picture of Mode 4 is `src/isa/segavdp/mode4.lisp`
- `audio.lisp`: SN76489 48 kHz stereo mixer
- `mem.lisp`: Sega mapper banking, Z80 memory & I/O bus callbacks
- `loader.lisp`: cartridge ROM loader
- `present.lisp`, `show.lisp`, `loop.lisp`, `main.lisp`: deterministic frame loop, frame hashing, presenter & kit entry

## Tests

In `tests/sys/sms/tests.cmake`:
- `sms_dev`: VDP CRAM/VRAM, Mode 4 tile/sprite rendering, Sega mapper banking, SN76489 I/O
- `sms_picture`: random pictures against the hashes of the text that drew them before (`picture.lisp`, `tools/ci/picture-sweep.py`)
- `sms_graph`: the graph that a graphics chip runs against the processor's picture, on the same states
- `sms_low` / `lower_sms_low`: Z80 ROM programming CRAM, Mode 4 tiles, sprites, H-scroll, VBlank IRQ and SN76489 audio
- `sms_mkrom` / `sms_kit`: end-to-end executable kit check with deterministic frame hash and RAM peek

<!-- modes -->
Modes: `hle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
