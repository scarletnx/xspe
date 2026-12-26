<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/dreamcast: Sega Dreamcast

Hitachi SH-4 at 200 MHz (`src/isa/sh`, model `sh4`, `XSPE_SH_BUS`), 16 MiB Main RAM, 8 MiB VRAM,
2 MiB AICA Sound RAM, Holly System Bus with Ch2/PVR/Maple/G1/G2 DMAs, PowerVR2 (CLX2) display
scan-out and Tile Accelerator polygon rasterisation, AICA sound synthesis with ARM7DI (`src/isa/a32`,
model `arm7di`, `XSPE_A32_BUS`) and Yamaha 4-bit ADPCM/PCM mixer through `core:audio`, Maple Bus
controller polling via `lib:hid`, GD-ROM ATA/SPI & G1 DMA, and `1ST_READ.BIN` / ELF32 loaders.

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `sh` (`sh4`) + `a32` (`arm7di`) + `pvr2` + `scanout`, `XSPE_SH_BUS`, `XSPE_A32_BUS`, `vk`/`dx12`/`mtl`/`sw`, and entry |
| `files.cmake` | Load order for the machine's hardware description |
| `package.lisp` | `:sys.dreamcast` package and exports |
| `model/` | Hardware revision models (`va0`, `va1` default, `va2`, `naomi`) via `defmodel :role :machine` |
| `sched.lisp` | 200 MHz SH-4 clock, SPG + 44.1 kHz AICA + TMU event slots, guest memory layout |
| `sh4io.lisp` | SH-4 (SH7750) P4 on-chip peripherals: BSC/GPIO, DMAC 0-3 + DDT, CPG/RTC, INTC, TMU 0-2, SCIF, UBC |
| `holly.lisp` | Holly System Bus (`005F6800h`), IRQs (`SB_IML2/4/6`, `ISTNRM`/`EXT`/`ERR`), Ch2/Sort/PVR/G1/G2 DMAs |
| `pvr.lisp` | PowerVR2 CLX2 registers, SPG timing, TA OPB/ISP/TSP pointers, YUV converter; what a scene draws is `src/isa/pvr2`'s, a pixel of the shown picture `src/isa/scanout`'s |
| `aica.lisp` | 64-channel AICA PCM/ADPCM/noise/LPF/DSP mixer (`core:audio`), Wave-DMA, 1 Hz RTC, timers, and ARM7DI |
| `maple.lisp` | `defhid-pad dc-pad` mapping (`lib:hid`) and Maple Bus descriptor/VBlank DMA (pad/VMU/jump/kbd/mouse) |
| `gdrom.lisp` | GD-ROM ATA/ATAPI-SPI commands (`005F7000h`), multi-sector PIO, and G1 DMA (`SB_GDSTAR`/`GDLEN`/`GDST`) |
| `flash.lisp` | Macronix MX29LV001T 128 KiB Flash ROM (`00200000h`) JEDEC read/program/erase/autoselect state machine |
| `bus.lisp` | SH-4 29-bit physical + P4 memory map (64-bit/32-bit VRAM mirrors) and AICA ARM7DI memory bus |
| `loader.lisp` | Little-endian SH-4 ELF32, `1ST_READ.BIN`, Boot ROM, Flash, and GD-ROM disc image loaders |
| `present.lisp`, `pvrpres.lisp`, `show.lisp` | Frame hashing, Vulkan GPU presentation/texture decode (`pvrpres.lisp`), and presenter show hook |
| `loop.lisp`, `main.lisp` | Reset, LLE cold reset (`A0000000h`) / HLE syscall stub boot, run loop, and CLI options |

<!-- modes -->
Modes: `hle`, `mle`, `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the screen every N frames |
| `--cpi N` | 1 | SH-4 cycles per instruction, 1 to 64 |
| `--bios FILE` | none | optional 2 MiB Boot ROM |
| `--flash FILE` | none | optional 128 KiB Flash ROM |
| `--disc FILE` | none | optional GD-ROM disc image |
