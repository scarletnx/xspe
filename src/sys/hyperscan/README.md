<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/sys/hyperscan` — Mattel HyperScan

The **Mattel HyperScan** (2006) home video game console (`-DXSPE_MACHINE=hyperscan`),
built around the **Sunplus SPG290** 32-bit RISC+DSP SoC (`src/isa/score` model `score7`
and reusable SoC blocks in `src/dev/soc/spg290`).

## Hardware architecture & memory map

Hardware facts are drawn from MAME (`src/mame/tvgames/spg29x.cpp` / `hyperscan.cpp`,
`src/mame/tvgames/hyperscan_card.cpp`, BSD-3-Clause `[MAME]`), the Sunplus S+core7
Architecture Manual (`[SCOREARCH]`), and public SPCE3200 / SPG290 memory-map summaries.

- **CPU:** Sunplus S+core7 (`src/isa/score`, model `score7`) at **108 MHz** (`[MAME]`).
- **Models (`defmodel :role :machine`):**
  - `ntsc` (`hs-ntsc`, default): 108 MHz, 60 Hz NTSC (262 scanlines, 800 audio samples/frame).
  - `pal` (`hs-pal`): 108 MHz, 50 Hz PAL (312 scanlines, 960 audio samples/frame).
- **Address map (29-bit physical mask `0x1FFFFFFF` aliasing KSEG0 `8xxxxxxx` & KSEG1 `Axxxxxxx` `[MAME]`):**

| Virtual (KSEG0 / KSEG1) | Physical (`& 0x1FFFFFFF`) | Size | Region |
| --- | --- | --- | --- |
| `80000000h` / `A0000000h` | `00000000h`–`00FFFFFFh` | 16 MiB | SDRAM `[MAME]` |
| `88000000h` / `A8000000h` | `08000000h`–`0800FFFFh` | 64 KiB | SPG290 PPU (2 BG tilemaps, 256 sprites, 256-entry palette) `[MAME]` *(sub-offsets unverified)* |
| `88030000h` / `A8030000h` | `08030000h`–`0803FFFFh` | 64 KiB | TV Encoder (`TVE`: NTSC/PAL, 320×240 / 640×480) `[MAME]` |
| `88040000h` / `A8040000h` | `08040000h`–`0804FFFFh` | 64 KiB | LCD / Display Framebuffer Controller (RGB555/RGB565/YUV422) `[MAME]` |
| `88070000h` / `A8070000h` | `08070000h`–`0807FFFFh` | 64 KiB | MIU (Memory Interface Unit, status at `+005Ch` `[MAME]`) |
| `88090000h` / `A8090000h` | `08090000h`–`0809FFFFh` | 64 KiB | Buffer / 4-ch APBDMA Controller `[MAME]` *(sub-offsets unverified)* |
| `880B0000h` / `A80B0000h` | `080B0000h`–`080BFFFFh` | 64 KiB | SPU (16-ch PCM/ADPCM + 4096×16-bit DAC FIFO, IRQ 63 `[MAME]`) *(base/sub-offsets unverified)* |
| `880C0000h` / `A80C0000h` | `080C0000h`–`080CFFFFh` | 64 KiB | GPIO Ports A–F & dual 14-button+joystick controllers *(base/sub-offsets unverified)* |
| `880D0000h` / `A80D0000h` | `080D0000h`–`080DFFFFh` | 64 KiB | CD-ROM / IDE / ATAPI Controller over `lib:iso` *(base/sub-offsets unverified)* |
| `880E0000h` / `A80E0000h` | `080E0000h`–`080E2FFFh` | 12 KiB | UART (`+0000h`), SPI (`+1000h`), I2C `spg290_i2c` (`+2000h`) *(base/sub-offsets unverified)* |
| `880F0000h` / `A80F0000h` | `080F0000h`–`080FFFFFh` | 64 KiB | INTC (64-source priority interrupt controller) *(base/sub-offsets unverified)* |
| `88160000h` / `A8160000h` | `08160000h`–`0816FFFFh` | 64 KiB | 6 Programmable Timers (`0x400` stride `[MAME]`) *(sub-offsets unverified)* |
| `88210000h` / `A8210000h` | `08210000h`–`0821FFFFh` | 64 KiB | Clock / PLL (108 MHz) / Reset / Watchdog Controller `[MAME]` *(sub-offsets unverified)* |
| `89000000h` / `A9000000h` | `09000000h`–`09007FFFh` | 32 KiB | Internal SRAM *(physical base unverified)* |
| `9F000000h` / `BF000000h` | `1F000000h`–`1F7FFFFFh` | 8 MiB | NOR Flash BIOS (reset vector `BF000000h` / `9F000000h`) `[MAME]` |

## Build modes & CLI options

- **`hle` (default, `-DXSPE_MODE=hle`):** Mounts an ISO 9660 disc image (`.iso` / `.bin`)
  and boots `HYPER.EXE` (ELF32 `EM_SCORE = 135` or raw S+core7 binary) directly in SDRAM,
  or runs a standalone ELF32 / raw binary, with HLE syscall support for exit, debug output,
  pad polling, and RFID queries.
- **`lle` (`-DXSPE_MODE=lle`):** Boots the 8 MiB NOR Flash BIOS (`--bios FILE`) from
  `BF000000h` with the CD-ROM ISO attached to the ATAPI/IDE controller and full SPG290
  peripheral emulation.
- **RFID cards (`--card FILE`):** Loads a 96/104/112/256/264-byte ISO/IEC 15693
  IntelliCard image into the contactless 13.56 MHz RFID reader (`rfid.lisp`), supporting
  8-byte Tag-it HF-I UID, ISO-15693 CRC-16-CCITT, and block read/write/lock/inventory
  commands over `spg290_i2c`.

## Files

| File | Role |
| --- | --- |
| `machine.cmake`, `files.cmake` | Build metadata, `hyperscanhw` revisions (`ntsc`, `pal`), `dev/soc/spg290` base |
| `package.lisp`, `model/*.lisp` | `:sys.hyperscan` package and NTSC/PAL `defmodel` definitions |
| `sched.lisp` | Memory backing addresses, global counters, and 3-slot event scheduler |
| `rfid.lisp` | ISO/IEC 15693 RFID card reader (`hyperscan_card` protocol, CRC-16, UID, blocks) |
| `pad.lisp` | Dual 14-button + joystick HyperScan controller polling from `lib:hid` |
| `mem.lisp` | 29-bit KSEG0/KSEG1 `defbusmap` wiring SDRAM, SRAM, Flash, SPG290 MMIO, DMA, and I2C RFID |
| `render.lisp` | SPG290 PPU/Display software scanout (RGB555/RGB565/YUV422 FB + 2 BG layers + 256 sprites) |
| `audio.lisp` | SPG290 SPU 16-channel PCM8/PCM16/IMA-ADPCM + DAC FIFO -> 48 kHz stereo `audio-put` |
| `present.lisp`, `show.lisp` | Frame sizing, FNV-1a frame hashing, and presenter output |
| `loader.lisp` | ISO 9660 / `HYPER.EXE`, S+core ELF32 (`EM_SCORE=135`), raw binary, and NOR Flash loaders |
| `loop.lisp` | CPU reset, HLE/LLE boot, IRQ/syscall dispatch, and `run-until-frame-end` / `run-frames` loop |
| `main.lisp` | CLI options (`--bios`, `--card`, `--model`, `--entry`, `--frame-hash`, `--regs`), save states, entry |

## Known gaps & `*(unverified)*` facts

1. **`src/isa/score/` bus hook pending:** `src/isa/score/state.lisp` currently declares
   `(defmem score :order :le :addr-width 32)` without `:bus score-bus` (`XSPE_SCORE_BUS`).
   `mem.lisp` already wires `:for ((isa.score::score-bus))` and `machine.cmake` sets
   `set(XSPE_SCORE_BUS ON)`; adding `src/isa/score/bus.lisp` (`(defbus score-bus score :order :le :addr-width 32 :sizes (8 16 32))`)
   and loading it conditionally in `src/isa/score/files.cmake` will route all S+core7 CPU
   loads, stores, and fetches through `hs-bus`.
2. **SPG290 MMIO sub-register offsets:** Several peripheral bases (`SPU 0x080B0000`,
   `GPIO 0x080C0000`, `CD/IDE 0x080D0000`, `UART/SPI/I2C 0x080E0000`, `INTC 0x080F0000`),
   internal SRAM base (`0x09000000`), INTC vector assignments (other than SPU DAC FIFO
   vector 63 `[MAME]`), S+core7 exception/IRQ vector base (`0x80000200`), and I2C RFID
   reader packet framing are modelled from public SPCE3200/SPG290 summaries and `[MAME]`
   structure and marked `*(unverified)*` pending verification against the Sunplus SPG290
   datasheet and retail BIOS dumps.
3. **PPU affine / 3D / JPEG hardware:** SPG290 affine rotation/scaling layers and
   hardware JPEG/MPEG video decode are not yet modelled; direct RGB555/RGB565/YUV422
   framebuffers, 2 scrolling tilemap BG layers, and 256 sprites are implemented.
4. **HyperScan controller MCU serial timing:** The controller's internal SPC MCU serial
   bit-stream timing is approximated via a 32-bit latch/shift register plus direct-read
   shadow registers *(unverified against real controller logic captures)*.

<!-- modes -->
Modes: `hle`, `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | 8 MiB NOR Flash BIOS image (`lle` mode) |
| `--card FILE` | none | ISO-15693 RFID trading card image |
| `--model N` | `0` | subscribed hardware revision index (`0`: NTSC, `1`: PAL) |
| `--entry ADDR` | from image | override start PC address |
| `--frame-hash N` | `0` | print a hash of the display every N frames (`0`: never) |
| `--regs` | off | print S+core7 GPRs, CR0..CR5 and PC at exit |
