<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/pcfx: NEC PC-FX

The NEC PC-FX machine (`-DXSPE_MACHINE=pcfx`, target `kit.pcfx.v810.lle`) built on `src/isa/v810`
(model `v810`, 32-bit memory and separate I/O port bus via `XSPE_V810_BUS`).

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `v810` (`v810` base model), `XSPE_V810_BUS`, `lle` mode, `vk`/`sw` presenter, and binary entry |
| `files.cmake` | Load order for the machine's description |
| `package.lisp` | `:sys.pcfx` package and exports |
| `sched.lisp` | 21.48 MHz V810 clock, 262-line NTSC timing, and disjoint backing memory windows |
| `vdc.lisp` | Dual HuC6270 VDCs, HuC6261 VCE YUV844 palette and priority compositor, HuC6272 KING, RAINBOW and SoundBox |
| `mem.lisp` | 32-bit memory map, separate I/O port space (`IN.*`/`OUT.*`), 7-source priority ICU, and 1.43 MHz Timer |
| `present.lisp` | 256x240 framebuffer readback and FNV-1a picture hashing |
| `show.lisp` | Presenter hook for 256x240 XRGB8888 output |
| `loader.lisp` | 1 MiB BIOS ROM, little-endian V810 `ELF32`, and flat binary loader |
| `loop.lisp` | Hardware reset, V810 interrupt delivery, `HALT` wake-on-IRQ, and `lib:run-until-frame-end` frame loop |
| `main.lisp` | CLI options, status/summary, and executable kit entry |

## What is described

- **CPU (`src/isa/v810`, model `v810`):** NEC V810 (uPD70732) at 21.47727 MHz with separate 32-bit
  memory (`LD.*`/`ST.*`) and I/O (`IN.*`/`OUT.*`) address spaces (`XSPE_V810_BUS`), hardware maskable
  interrupt levels 0–15 (`FFFFFE00h`–`FFFFFEF0h`), and `HALT` wake-on-IRQ.
- **Memory map (`mem.lisp`):**
  - `00000000h..001FFFFFh`: 2 MiB Main Work RAM
  - `E0000000h..E000FFFFh`: 32 KiB Internal Backup RAM (even bytes, write-gated by I/O `0C80h` bit 0)
  - `FFF00000h..FFFFFFFFh`: 1 MiB BIOS ROM (reset vector `FFFFFFF0h`, IRQ vectors `FFFFFE00h..FFFFFEF0h`)
- **Video (`vdc.lisp`, `present.lisp`, `show.lisp`):**
  - Dual **HuC6270 VDCs** (`0400h`/`0404h` VDC-A and `0500h`/`0504h` VDC-B): independent 64 KiB VRAM,
    8x8 4bpp planar BG tilemaps with scrolling, 64 SATB sprites with H/V flip and size selection,
    synchronous VRAM-to-VRAM and VRAM-to-SATB DMA, and `RCR`/VBlank IRQs.
  - **HuC6261 VCE** (`0300h`/`0304h`): 512x16-bit YUV844 palette converted to RGB888, layer enables
    (Reg `00h`), 7up palette offsets (Reg `04h`), and priority-ordered per-scanline compositing
    (Reg `08h`) into a 256x240 NTSC framebuffer.
  - **HuC6272 KING** (`0600h`/`0604h`): 512 KiB KRAM read/write with auto-increment (Regs `08h`–`0Bh`),
    Main RAM→KRAM DMA controller (Regs `0Dh`–`0Fh`) with completion status and ICU source 4 IRQ,
    plus SCSI/CD-ROM, BG0–BG3, microprogram, and ADPCM register banks; **HuC6271 RAINBOW**
    (`0700h`/`0704h`, status & ICU source 0) and **HuC6230 SoundBox** (`0800h`–`08FFh`, 6-channel
    wavetable/DDA/noise/LFO PSG state + dual ADPCM registers).
- **ICU, Timer & Joypads (`mem.lisp`):** 7-source priority interrupt controller (`0E00h` mask,
  `0E40h`/`0E80h` 3-bit priorities mapping to V810 IRQ levels 9–15, wiring RAINBOW/Timer/VDC-B/Pad/KING/VDC-A),
  1.43 MHz programmable countdown timer (`0F00h`/`0F80h`/`0FC0h`), and FX-PAD ports (`0000h`/`0040h`/`0080h`/`00C0h`)
  with serial TX latch, data-ready bit, and Pad IRQ (ICU source 3).
- **Hardware model (`model/pcfx.lisp`):** `pcfx` `defmodel` (`:role :machine`, `-DXSPE_PCFX_MODELS`).

## Options

The options of every machine are in
[docs/run.md](../../../docs/run.md#options-of-every-machine). This page has
the machine's own.

<!-- modes -->
Modes: `lle` (the only one: programs and BIOS images run directly on the modelled V810 and PC-FX
hardware).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0 | print a hash of the screen every N frames (0: never) |

## What is not described yet

- HuC6272 KING BG0–BG3 scanline rendering (rotation/affine modes) and SCSI CD-ROM disc image transport
- HuC6271 RAINBOW motion-JPEG / IDCT macroblock decoding
- HuC6230 SoundBox 48 kHz PCM audio mixer output (6-channel wavetable/DDA/LFO PSG and ADPCM registers are tracked)
- High-resolution 341px / interlace HuC6261 display modes and cellophane blending

## Inputs

- BIOS ROM and CD-ROM disc images are local only; no BIOS, ROM, or disc image goes into git
  ([docs/tests.md](../../../docs/tests.md)).

## Building and testing

```sh
cmake -B build-pcfx -G Ninja -DXSPE_MACHINE=pcfx -DXSPE_ENABLE_TESTING=ON
cmake --build build-pcfx --target kit.pcfx.v810.lle
ctest --test-dir build-pcfx -R '^(pcfx_.*|lower_pcfx_.*)$' --output-on-failure
```
