<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/wiiu: Wii U

The Wii U machine built on `src/isa/ppc` (model `espresso`, routed through `XSPE_PPC_BUS`).

## What is described

- **CPU (`sched.lisp`, `loop.lisp`):** Tri-core IBM Espresso at 1.243125 GHz (`espresso` model:
  paired singles, 8 IBAT/8 DBAT via `HID4[SBE]`, `HID5`, `PIR`/`UPIR` set to 0/1/2 per core,
  `PVR` `70010201h`, 62.15625 MHz timebase, decrementer and external IRQ delivery), driven via
  `define-event-slots` and `run-until-frame-end` (`src/lib/sched.lisp`).
- **Memory map (`bus.lisp`):** 32 MiB MEM1 eDRAM (`F4000000h` and `00000000h` physical mirror),
  96 MiB code/RPX region (`02000000h..07FFFFFFh`, 16 MiB in a 512 MiB window), 3 MiB MEM0 SRAM
  (`08000000h` / `F8000000h`), MEM2 DDR3 (`10000000h..4FFFFFFFh`), 16 KiB locked L1 cache
  (`E0000000h` / `FFC00000h`), Cafe OS HLE thunk and data-import table (`0F000000h`), and
  Latte/Hollywood MMIO (`0C200000h`, `0D000000h`, `0D800000h`).
- **Latte / Hollywood MMIO (`latte.lisp`):** `LT_CHIPREVID` (`CAFE0021h`), `HW_VERSION`
  (`00000021h`), `LT_TIMER`, per-core interrupt status/mask registers (`LT_INTSR_PPC0..2` /
  `LT_INTMR_PPC0..2`), tri-core PPC/ARM IPC mailboxes (`LT_IPC_*`), and Latte GPU display
  controller & command processor registers (`D1GRPH_*`, `D2GRPH_*`, `CP_RB_*`, `VBL_COUNT`).
- **Cafe OS HLE ([src/os/cafe](../../os/cafe/README.md); this machine's hooks in `cafehw.lisp`):** `defcafe` hooks generating
  import lookup and 8-byte `sc; blr` thunk dispatch covering core `coreinit.rpl`
  (`OSGetCoreId`, `OSGetCoreCount`, `OSGetTime`, `OSGetTick`, `OSReport`, `OSAllocFromSystem`,
  `MEMAllocFromDefaultHeapEx`, `OSScreen*`, `OSExitThread`, `_Exit`), `gx2.rpl` (`GX2Init`,
  `GX2SetTVBuffer`, `GX2SetDRCBuffer`, `GX2SetTVEnable`, `GX2CopyColorBufferToScanBuffer`,
  `GX2SwapScanBuffers`, `GX2Flush`, `GX2WaitForVsync`, `GX2GetSwapStatus`), `vpad.rpl`
  (`VPADInit`, `VPADRead`), and `proc_ui.rpl` (`ProcUIInit`, `ProcUIProcessMessages`,
  `ProcUIShutdown`).
- **Loader (`loader.lisp`):** Cafe OS `.rpx`/`.rpl` (`SHT_RPL_FILEINFO` SDA bases `r2`/`r13`,
  direct decompression of `SHF_RPL_ZLIB` sections into guest RAM via `src/lib/inflate.lisp`,
  streaming `SHT_RELA` through `lib` staging, `.fimport_*` function thunks and `.dimport_*` data
  imports, `R_PPC_REL24` Cafe OS long-branch trampolines) and big-endian 32-bit PowerPC `ELF32`
  (`EM_PPC`).
- **Presenter & Latte GPU (`present.lisp`, `show.lisp`, `r700grv.lisp`, `gpu.lisp`):**
  - Declarative AMD R700 shader lifter (`r700grv.lisp`) translating Latte vertex, fetch and pixel
    shaders through SAT-proved `core:grv` RVSDG graphs and `grvspv` into SPIR-V, including VLIW5
    ALU groups, KCache UBOs, DX9 uniform registers, vertex attribute unpacking, texture sampling,
    CF mask stack (`ALU_PUSH_BEFORE`/`ELSE`/`POP`) and structured `grv-theta` loops.
  - Vulkan GX2 presenter bridge (`gpu.lisp`, `XSPE_GPU=vk`) deriving `core:gfx` render-target,
    raster, depth/stencil, blend, viewport (negative height for GX2 `+Y` up), scissor, texture and
    sampler state with `isa.r700` `deftexfmt` formats and R600 1D/2D/2B surface detiling, executed
    by `present:present-vkgfx-draw`, `present-clear-pass-rect`, `present-copy-image-rect` and
    `present-show-target`.
  - CPU dual-screen TV (`1280x720`, RGBA8888/XRGB8888/RGB565) and GamePad DRC (`854x480`,
    RGBA8888) scan-out fallback (`present.lisp`, `show.lisp`) for `OSScreen` homebrew and
    `XSPE_GPU=sw`, with FNV-1a TV frame hashing.
- **Input (`cafehw.lisp`):** Declarative `defhid-pad` (`wiiu-pad`) mapping the Wii U GamePad
  buttons and dual analog sticks to `VPADRead` (`hold`, `trigger`, `release` edges, emulated stick
  directions, normalized `leftStick`/`rightStick`, and neutral GamePad sensors/battery).

## What is not described yet

- Direct Latte PM4 ring-buffer command execution for `lle` mode
- Geometry / tessellation shader stages and Metal / D3D12 Latte presenter wiring
- Full IOSU network libraries and WUD/WUX disc images

## Building and testing

```sh
cmake -B build-wiiu -G Ninja -DXSPE_MACHINE=wiiu -DXSPE_ENABLE_TESTING=ON
cmake --build build-wiiu --target kit.wiiu.espresso.hle
ctest --test-dir build-wiiu -R '^(wiiu_.*|lower_wiiu_.*)$' --output-on-failure
```

<!-- modes -->
Modes: `hle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--frame-hash N` | 0: never | print a hash of the TV picture every N frames |
| `--content DIR` | sibling `content/` beside `IMAGE` | extracted Wii U title `content/` directory mounted at `/vol/content` |
| `--update-content DIR` | none | extracted Wii U update `content/` directory overlaid on `/vol/content` before `--content` |
