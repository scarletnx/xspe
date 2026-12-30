<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Processors

## Index

* [How to read the tables](#how-to-read-the-tables)
* [The newer consoles and the first machines](#the-newer-consoles-and-the-first-machines)
* [The other consoles, computers and phones](#the-other-consoles-computers-and-phones)
  * [Nintendo](#nintendo)
  * [Microsoft](#microsoft)
  * [Sega, SNK, NEC, Atari, Commodore and others](#sega-snk-nec-atari-commodore-and-others)
  * [Phones](#phones)
* [Boards, computers and arcade machines](#boards-computers-and-arcade-machines)
* [What Amberlith already runs on](#what-amberlith-already-runs-on)
* [Machines to come](#machines-to-come)
* [Sources](#sources)
* [NPUs and the other engines](#npus-and-the-other-engines)

Every processor of every machine of `src/sys`: the CPUs, the GPUs and their shader ISAs, the DSPs and
audio processors, the vector units and geometry engines, the command processors and the other
coprocessors. For each, whether xspe describes it, and if not, the public source that does, its licence,
whether `cpmfile.json` can pin it and whether a generator can read it ([isa.md](../isa.md), "Generating from
a specification"). The machines' own facts (clocks, chips) are their READMEs', which are not checked
against a source yet; the sources below were each fetched or found on 2026-12-06, and the licence is the
one the file or its repository states. A source marked *(unverified)* was found but not downloaded.

## How to read the tables

| Word | Meaning |
|---|---|
| **yes** | described: the ISA area (and its model, where the family has models) is in `src/isa` |
| **model** | the ISA is in xspe, this processor's model is not (`src/isa/<isa>/model/`) |
| **no** | a new ISA area is needed |
| **device** | not an instruction set: registers a program writes (a sound chip, a DMA engine, a decoder), described with the machine in `src/sys/<machine>` |
| **gen** | a machine-readable source exists: a generator can read it (an opcode table, an XML or JSON file, a PDF's tables through `pdftotext`) |
| **hand** | only prose or scans: the description is written by hand, citing them |

Projects read as facts references (the emulators) follow [refs.md](../refs.md)'s rule: their facts are
used, their code is never translated or copied. A generator reads a specification, a manual, or a table
whose licence allows it (binutils, open-gpu-doc, a CC0 or MIT file).

## The newer consoles and the first machines

| Machine | Processor | Kind | In xspe | Source if missing |
|---|---|---|---|---|
| `ps1` | R3000A | CPU | yes: `mips`, model `r3000a` | |
| `ps1` | GTE | geometry coprocessor (COP2) | yes: `src/isa/mips/gte.lisp` | |
| `ps1` | GPU | GPU commands | yes: `psxgpu` | |
| `ps1` | MDEC, SPU | decoder, sound | device: `src/sys/ps1/mdec.lisp`, `spu.lisp` | |
| `ps2` | R5900 (EE) with MMI | CPU | yes: `mips`, model `r5900`, `ee.lisp` | |
| `ps2` | VU0, VU1, VIF | vector units | yes: `vu` | |
| `ps2` | GS | GPU | yes: `gs` | |
| `ps2` | IOP (R3000A) | I/O CPU | yes: `mips`, model `r3000a` | |
| `ps2` | IPU, SPU2 | decoder, sound | device: `src/sys/ps2/ipu.lisp`, `spu2io.lisp` | |
| `ps3` | PPU, SPU, RSX | CPU, vector cores, GPU | yes: `ppc` (`cell`), `spu`, `rsx` | |
| `ps4` | Jaguar cores | CPU | yes: `x86` | |
| `ps4` | Liverpool: GCN gfx7, its command processor | shaders, PM4 | yes: `gcn`, `pm4` | |
| `ps4` | ACP (audio), SAMU (security) | DSP, security | no | no public ISA |
| `ps5` | Zen 2 cores | CPU | yes: `x86` | |
| `ps5` | RDNA 2 | shaders | yes: `rdna` (`gfx1013`, `gfx1030`) | |
| `ps5` | Tempest | audio (an adapted compute unit) | no | no public ISA beyond RDNA's |
| `vita` | Cortex-A9 | CPU | yes: `a32`, model `a9` | |
| `vita` | SGX543MP4+ shaders, SceGxm | shaders, GPU | yes: `usse`, `gxm` | |
| `vita` | the security processor and the media cores (Toshiba MeP) | CPU | yes: `mep`, model `mepc4` | |
| `nx`, `ounce` | Cortex-A57, A78C | CPU | yes: `a64` | |
| `nx`, `ounce` | Maxwell, Ampere (with its tensor cores' MMA) | shaders, GPU | yes: `sm53`, `sm86`, `nvmme` | |
| `n64` | VR4300 | CPU | yes: `mips`, model `vr4300` | |
| `n64` | RSP (scalar and vector) | vector coprocessor | yes: `mips`, model `rsp`, `rspvu.lisp` | |
| `n64` | RDP | GPU | yes: `rdp` | |
| `gc` | Gekko (PowerPC 750 with paired singles) | CPU | yes: `ppc`, model `gekko` | |
| `gc` | Flipper: the GX (CP, XF, BP, TEV) | GPU commands | yes: `gx`, with a reference rasterizer | libogc's `gx.h`, YAGCD (no licence, read); hand |
| `gc` | the audio DSP | DSP | yes: `gcdsp` (the machine answers its init mail; its microcode does not run yet) | |
| `nds` | ARM946E-S, ARM7TDMI | CPUs | yes: `a32`, models `arm946e`, `arm7tdmi` | |
| `nds` | 2D engines, 3D engine | GPU | yes: `nds2d`, `ndsgx` | |
| `ctr` | ARM11 MPCore, ARM946E-S, ARM7TDMI | CPUs | yes: `a32`, models `arm11`, `arm946e`, `arm7tdmi` | |
| `ctr` | PICA200 | GPU | yes: `pica` | |
| `ctr` | the DSP (XpertTeak, a Teak-family core) | DSP | yes: `ceva`, model `xpertteak` (a guest of the `lle` build; in `hle` the DSP's firmware is not loaded and nothing plays) | |
| `a2600` | 6507 | CPU | yes: `m6502`, model `mos6507` | |
| `nes` | 2A03 (NMOS 6502 core, no decimal mode) | CPU | yes: `m6502`, model `rp2a03` | |
| `nes` | 2C02 PPU, 2A03 APU | video, sound | device: `src/sys/nes/ppu.lisp`, `apu.lisp` | |
| `md` | 68000 | CPU | yes: `m68k`, model `m68000` | |
| `md` | Z80 | sound CPU | yes: `z80` | |
| `md` | 315-5313 VDP, YM2612, SN76489 PSG | video, sound | device: `src/sys/md/vdp.lisp`, `ym.lisp`; `src/dev/audio/sn76489` | |
| `q35` | x86-64 (`qemu64`) | CPU | yes: `x86`, IA-32 model `qemu64` | |
| `cbc` | C bitcode | bytecode | yes: `cbc` | |
| `jvm` | the JVM | bytecode | yes: `jvm` | |
| `flash` | AVM1, AVM2 | bytecode | yes: `avm1`, `avm2` | |
| `subleq` | SUBLEQ | CPU | yes: `subleq` | |
| `varvara` | Uxn | CPU | yes: `uxn` | |
| `adsp`, `cdsp` | Hexagon (QCS6490 V68 with HVX) | DSP | yes: `hexagon`, model `v68` | |
| `cdc6600`, `cy175` | CDC 60-bit CP, 12-bit PPs | CPUs | yes: `cdc60`, `cdc12` | |
| `cy18` | CDC Cyber 18 (16-bit) | CPU | yes: `cdc16` | |
| `win32` | x86-64 | CPU | yes: `x86` | |

## The other consoles, computers and phones

### Nintendo

| Machine | Processor | Kind | In xspe | Source if missing |
|---|---|---|---|---|
| `gb`, `gbc`, `gba` | GBSM83 | CPU (the GBA runs Game Boy software on one) | **yes**: `gbsm83`, its table generated (`tools/isagen/gbsm83.lisp`) | gbdev's `Opcodes.json` (gb-opcodes, CC0-1.0): every opcode's bytes, cycles, operands and flags, gen; SingleStepTests/sm83 (MIT) as test vectors |
| `gba` | ARM7TDMI | CPU | yes: `a32`, model `arm7tdmi` (the DS's) | |
| `wii`, `wiiu` | Broadway, Espresso (PowerPC 750) | CPU | yes: `ppc`, models `broadway`, `espresso` | |
| `wii` | Hollywood: the GX (CP, XF, BP, TEV) | GPU commands | yes: `gx`, the GameCube's | libogc's `gx.h`, YAGCD (no licence, read); hand |
| `wii`, `wiiu` | the audio DSP | DSP | yes: `gcdsp` (the GameCube's) | |
| `wii`, `wiiu` | Starlet, Starbuck (ARM926EJ-S) | security and I/O CPU | yes: `a32`, model `arm926ej` | |
| `wiiu` | Latte (GPU7): R7xx (TeraScale) shaders | shaders | **yes**: `r700` (formats and opcodes generated by `tools/isagen/r700.lisp`) | AMD's *R700-Family Instruction Set Architecture*, Revision 1.0a; Mesa's `r600_isa.h`/`r700_sq.h` (MIT) |
| `wiiu` | Latte's command processor | PM4 (R6xx/R7xx packets and registers) | model: `pm4` is gfx7's | Mesa's `r600d.h` (MIT), AMD's R6xx/R7xx 3D register guide; gen or hand |
| `psp` | Allegrex (two: the CPU and the Media Engine) | CPU | **yes**: the model `allegrex` of `mips` (its FPU too; the Media Engine's own instructions not yet) | |
| `psp` | the VFPU | vector unit (COP2) | **yes**: `src/isa/mips/vfpu.lisp`, its functions over generated coefficients (`tools/isagen/vfpu.lisp`, PPSSPP's fitted arrays) | encodings: pspdev's binutils, branch `allegrex-v2.44` (commit `a8b53fe2`, GPL-3.0), pinned, gen (`tools/isagen/mips.lisp -d vfpu.h`) |
| `psp` | the GE | GPU commands | **yes**: `ge` (opcodes and GU/GE constants generated by `tools/isagen/ge.lisp`; 223 `DEFINSN` commands) | |

### Microsoft

| Machine | Processor | Kind | In xspe | Source if missing |
|---|---|---|---|---|
| `x360` | Xenon (PowerPC with VMX128) | CPU | yes: `ppc`, model `xenon` (`cellhv` in `lle`), with VMX and without VMX128 (`vr32` to `vr127`) | Xenia's `tools/ppc-instructions.xml` (BSD-3-Clause), gen |
| `x360` | Xenos shaders | shaders | **no** | Xenia's `src/xenia/gpu/ucode.h` (BSD-3-Clause); Mesa's freedreno `ir2` (a2xx, Xenos' descendant, MIT); hand or gen from the C structs |
| `x360` | XMA | audio decoder | device: FFmpeg decodes XMA | |
| `xbox` | Pentium III | CPU | yes: `i386`, model `i686` | |
| `xbox` | NV2A: the Kelvin class (register combiners, vertex program uploads) | GPU commands | **yes**: `nv2a`, its methods as effects on the graphics state | envytools' `rnndb/graph/nv20_3d.xml` (MIT): methods `RC_*`, `VP_UPLOAD_*`, gen (as `tools/isagen/mx.lisp` reads open-gpu-doc) |
| `xbox` | NV2A vertex programs | shaders (128-bit microcode) | **yes**: `nv2a` (`vp.lisp`), no run-time SPIR-V translator yet | NV_vertex_program1_1's spec (the operations); xemu's `vsh-prog.c` (GPL-2.0-or-later, facts); hand |
| `xbox` | MCPX audio: the GP and EP DSPs (DSP56300 family) | DSP | **no** | NXP's *DSP56300 Family Manual*, Rev. 5 (2005), appendix A's encodings *(unverified)*; xemu's `dsp_cpu.c` (GPL-2.0-or-later, facts); gen through `pdftotext` or hand |
| `xone`, `xsx` | Jaguar, Zen 2 | CPU | yes: `x86` | |
| `xone`, `xsx` | GCN gfx7, RDNA 2 | shaders | yes: `gcn`, `rdna` (`xbsx`) | |
| `xone`, `xsx` | audio processors | DSP | no | no public ISA |

### Sega, SNK, NEC, Atari, Commodore and others

| Machine | Processor | Kind | In xspe | Source if missing |
|---|---|---|---|---|
| `dreamcast` | SH-4 | CPU | yes: `sh`, model `sh4` | |
| `dreamcast` | PowerVR2 (CLX2) and its tile accelerator | GPU commands (display lists) | its drawing: `pvr2`; the display lists are decoded in `src/sys/dreamcast/pvr.lisp`. `tile` is Tilera's VLIW CPU | KallistiOS' `dc/pvr.h` (KOS licence, BSD-style) *(unverified)*; hand |
| `dreamcast` | AICA's ARM7DI (ARMv3) | sound CPU | yes: `a32`, model `arm7di` | |
| `dreamcast` | AICA's DSP | effects DSP (microprogram) | **no** | MAME's `aicadsp.cpp` (BSD-3-Clause, facts); hand |
| `saturn` | two SH-2, the CD block's SH-1 | CPUs | yes: `sh`, models `sh2`, `sh1` | |
| `saturn` | 68EC000 | sound CPU | yes: `m68k`, model `m68000` | |
| `saturn` | the SCU's DSP | DSP | device: `src/sys/saturn/scudsp.lisp` (its instructions run there; no area of `src/isa`) | |
| `saturn` | the SCSP's DSP | effects DSP (microprogram) | **no** | Sega's *SCSP User's Manual* (ST-077-R2) *(unverified)*; MAME's `scspdsp.cpp` (BSD-3-Clause, facts); hand |
| `saturn` | VDP1 | GPU commands (command tables) | its drawing: `satvdp`; the command table is read in `src/sys/saturn/vdp.lisp` | Sega's *VDP1 User's Manual* (ST-013-R3) *(unverified)*; hand |
| `neogeo` | 68000 | CPU | yes: `m68k`, model `m68000` | |
| `neogeo` | Z80 | sound CPU | yes: `z80` | |
| `pce` | HuC6280 (a 65C02 with block moves, an MMU, ST0-ST2) | CPU | yes: `m6502`, model `huc6280` | |
| `pcfx` | V810 | CPU | yes: `v810`, model `v810` | |
| `vb` | V810 + VUE (Nintendo Virtual Boy) | CPU | yes: `v810`, model `v810vue` | |
| `jaguar` | 68000 | CPU | yes: `m68k`, model `m68000` | |
| `jaguar` | Tom's GPU and Jerry's DSP (JRISC) | RISC coprocessors | **no** | Atari's *Tom & Jerry Software Reference Manual*, Revision 8 (2001) *(unverified)*; MAME's `jaguar` (BSD-3-Clause, facts); hand (64 opcodes, one description for both) |
| `jaguar` | Tom's object processor | display list | yes: `jagtom` | the same manual; hand |
| `amiga` | 68000 | CPU | yes: `m68k` | |
| `amiga` | the Copper | coprocessor (3 instructions) | device: `src/sys/amiga/custom.lisp` (its command list a `defcommands`) | |
| `st`, `mac` | 68000, 68040 | CPU | yes: `m68k`, models `m68000`, `m68040` | |
| `mac` | Apple Silicon (M1–M5) | CPU, GPU | yes: `a64`, `agx`, `mtl`, `air` | |
| `towns` | 386SX | CPU | model: `x86` has `i486` (which the machine runs), `i586`, `i686` | |
| `c64` | 6510, the 1541's 6502 | CPUs | yes: `m6502`, models `mos6510`, `mos6502` | |
| `threedo` | ARM60 (ARMv3) | CPU | yes: `a32`, model `arm7di` | |
| `threedo` | MADAM's CEL engine | GPU commands (cel control blocks) | device: `src/sys/threedo/madam.lisp`, the uncoded 16-bit cels alone | the 3DO's Portfolio documentation; hand |
| `threedo` | CLIO's DSP (DSPP) | audio DSP | **no** | MAME's `dspp.cpp` (BSD-3-Clause, facts); hand |
| `ngage` | ARM920T (ARMv4T with an MMU) | CPU | model: `a32` (the machine runs `arm7tdmi`, ARMv4T with no MMU, in its place) | |
| `zeebo` | ARM1136EJ-S, ARM926EJ-S | CPUs | model: `a32` (`arm926ej` is there; the machine runs `arm11`, ARMv6K, in the ARM1136EJ-S's place) | |
| `zeebo` | Adreno 130 | GPU (fixed function) | no: `adreno` describes the a6xx to a8xx | no public ISA (no shaders: OpenGL ES 1.x) |

### Phones

| Machine | Processor | Kind | In xspe | Source if missing |
|---|---|---|---|---|
| `android` | ARMv8 cores (e.g. Kryo 585) | CPU | yes: `a64` | |
| `android` | Adreno 650 | shaders (ir3) | model: `adreno` (`a610`, `a830`, `a850` modelled; 198/249 ir3 semantics described), `a650` is not | Mesa's freedreno isaspec, `src/freedreno/isa/ir3-cat*.xml` (MIT): gen |
| `android` | Hexagon 698 with HVX | DSP | yes: `hexagon` (V5-V85 and HVX described, 2446/2446) | QEMU's `target/hexagon/imported/*.def` and `*.idef` (GPL-2.0-or-later): gen |
| `android` | Hexagon Tensor Accelerator | NPU | no (`hexagon` is the DSP beside it: this NPU has no public ISA) | no public ISA |
| `ios` | Apple A-series | CPU, GPU | yes: `a64`, `a32`, `agx`, `mtl`, `air` | |

## Boards, computers and arcade machines

The machines of `src/sys` that the tables above do not have. For each, the CPU model that a default build
runs (`XSPE_MACHINE_CPU` of its `machine.cmake`) and the areas of `src/isa` that the build takes as guests
(`XSPE_GUESTS`: its CPUs, then its video chips). `arm` is A64, A32 and Thumb, and `x86` is IA-32 and x86-64.
All of these are described. What a board has besides them (timers, serial ports, disks) is a device of
`src/dev` or of the machine's own folder, and its README lists it.

| Machine | What it is | CPU model | ISA areas |
|---|---|---|---|
| `a5200` | Atari 5200 | `mos6502` | `m6502` |
| `a7800` | Atari 7800 | `mos6502` | `m6502` |
| `alpha/clipper` | Alpha Clipper | `ev67` | `alpha`, `vga` |
| `android/arm64` | Android arm64 | `a57`, `el0` | `arm` |
| `apple2` | Apple II | `mos6502` | `m6502`, `apple2video` |
| `arcadia` | Arcadia 2001 | `s2650` | `s2650`, `s2637` |
| `arm/allwin` | Allwinner Boards | `a9sys` | `arm` |
| `arm/aspeed` | ASPEED BMC | `a9sys` | `arm` |
| `arm/cortexm` | ARM Cortex-M Boards | `a9sys` | `arm` |
| `arm/imx` | NXP i.MX Boards | `a9sys` | `arm` |
| `arm/pxaomap` | ARM Handheld & Legacy SoCs | `a9sys` | `arm` |
| `arm/qcom` | Qualcomm Snapdragon (SM8975) | `oryon3` | `arm` |
| `arm/raspi` | Raspberry Pi | `a57` | `arm` |
| `arm/versatil` | ARM Versatile | `a9sys` | `arm` |
| `arm/vexpress` | ARM Versatile Express | `a9sys` | `arm` |
| `arm/xilinx` | Xilinx Zynq/Versal | `a57` | `arm` |
| `atari800` | Atari 800 | `mos6502` | `m6502`, `antic` |
| `avr/arduino` | Arduino (AVR) | `avrxmegau` | `avr` |
| `bbcmicro` | BBC Micro | `mos6502` | `m6502`, `bbcvula` |
| `cave` | CAVE 1st Gen | `m68000` | `m68k`, `cavevid` |
| `cdc1604` | CDC 1604 | `cdc1604` | `cdc48` |
| `cdc3300` | CDC 3300 | `cdc3300` | `cdc48` |
| `cdc3600` | CDC 3600 | `cdc3600` | `cdc48` |
| `cdi` | Philips CD-i | `scc68070` | `m68k` |
| `coco` | TRS-80 Color Computer | `m6809` | `m6809`, `mc6847` |
| `coleco` | ColecoVision | `z80` | `z80`, `tms9918a` |
| `cpc` | Amstrad CPC | `z80` | `z80`, `cpcga` |
| `cps1` | CPS-1 | `m68000` | `m68k`, `z80`, `cps1ppu` |
| `cris/axis` | Axis CRIS DevBoard | `crisv32` | `cris` |
| `cy180` | CDC Cyber 180 | `cy180` | `cy180` |
| `cy205` | CDC Cyber 205 | `cy205` | `cy200` |
| `cy865` | CDC Cyber 170-865 | `cyber865` | `cdc12`, `cdc60` |
| `dkong` | TKG4 Arcade | `z80` | `z80`, `mcs48`, `dkvid` |
| `galaxian` | Galaxian Hardware | `z80` | `z80`, `galvid` |
| `gamecom` | Game.com | `sm8521` | `sm8500` |
| `hppa/parisc` | HP PA-RISC | `hppa32` | `hppa`, `vga` |
| `hyperscan` | Mattel HyperScan | `score7` | `score` |
| `intv` | Intellivision | `cp1610` | `cp1610` |
| `lm32/boards` | LatticeMico32 Boards | `lm32` | `lm32` |
| `lynx` | Lynx | `g65sc02` | `m6502` |
| `m68k/boards` | m68k ColdFire & NeXT | `m68040` | `m68k` |
| `mac/quadra800` | Macintosh Quadra 800 | `m68040` | `m68k`, `dafbvid` |
| `mblaze/boards` | MicroBlaze Boards | `mbeb` | `microblaze` |
| `mc10` | TRS-80 MC-10 | `m6800` | `m6800`, `mc6847` |
| `midway8080` | Midway 8080 | `z80` | `z80`, `mw8080` |
| `mips/malta` | MIPS Boards | `vr4300` | `mips`, `vga` |
| `msx1` | MSX1 | `z80` | `z80`, `tms9918a` |
| `next` | NeXTcube / NeXTstation | `m68040` | `m68k` |
| `nios2/boards` | Nios II Boards | `r1` | `nios2` |
| `odyssey2` | Odyssey 2 | `mcs48` | `mcs48`, `i8244` |
| `pacman` | Namco Z80 Arcade | `z80` | `z80`, `pacvid` |
| `pc` | PC | `qemu64` (`i8086`, `i80186`, `i286`, `i386`, `i486`, `i586`, `i686`, `pentium2` ..) | `x86`, `vga` |
| `pdp11` | DEC PDP-11 | `pdp1170f` | `pdp11` |
| `pippin` | Apple Bandai Pippin | `gekko` | `ppc` |
| `ppc/embedded` | PowerPC Embedded/PReP | `broadway` | `ppc` |
| `ppc/pseries` | PowerPC pSeries/PowerNV | `cellhv` | `ppc` |
| `rx/gdbsim` | Renesas RX GDBSim | `rxv1` | `rx` |
| `s390` | IBM System/370 | `s370` | `s390` |
| `segas16` | System 16B | `m68000` | `m68k`, `z80`, `s16bvid` |
| `sg1000` | SG-1000 | `z80` | `z80`, `tms9918a` |
| `sh/r2d` | SuperH R2D / SHIX | `sh4` | `sh` |
| `sms` | Master System | `z80` | `z80`, `segavdp` |
| `sparc/sun4m` | SPARC sun4m / LEON3 | `sparcv8` | `sparc` |
| `sparc/sun4u` | SPARC64 sun4u / sun4v | `sparcv9` | `sparc`, `vga` |
| `taitof2` | Taito F2 | `m68000` | `m68k`, `z80`, `tf2vid` |
| `ti99` | TI-99/4A | `tms9900` | `tms9900`, `tms9918a` |
| `toaplan1` | Toaplan 1 | `m68000` | `m68k`, `z80`, `tp1vid` |
| `tricore/triboard` | TriCore TriBoard | `tc162` | `tricore` |
| `vax` | DEC VAX | `nvax` | `vax` |
| `vectrex` | Vectrex | `m6809` | `m6809`, `vecbeam` |
| `virt/arm` | ARM Virt | `a57` | `arm` |
| `virt/loong` | LoongArch Virt | `la464` | `loongarch` |
| `virt/m68k` | m68k Virt | `m68040` | `m68k` |
| `virt/microvm` | x86 MicroVM | `qemu64` | `x86` |
| `virt/or1k` | OpenRISC Virt | `or32` | `or1k` |
| `virt/riscv` | RISC-V Virt | `rv32g`, `rv64g` | `rv64` |
| `virt/s390x` | s390x CCW Virt | `zarch` | `s390` |
| `virt/xtensa` | Xtensa Virt | `de233` | `xtensa` |
| `wasm` | WebAssembly |  | `wasm` |
| `williams` | Williams 6809 | `m6809` | `m6809`, `wmsvid` |
| `wswan` | WonderSwan | `i486` | `x86` |
| `xegs` | Atari XEGS | `mos6502` | `m6502` |
| `xpsh266` | Dimension XPS H266 | `pentium2` | `x86`, `vga` |
| `zxspec` | ZX Spectrum 48K | `z80` | `z80`, `zxula` |

## What Amberlith already runs on

Amberlith (scarletnx/amberlith), the test program xspe's machines are checked with, is built for the
Switch (`nx`: its `cpu` suite, 38 A64 cases), the Switch 2, the PS1 (the R3000A), the PS2 (the EE and the
IOP: `ps2autotests`, 31 cases, and `ps2autotests-kernel`), the PS3 (the PPU), the Vita (the Cortex-A9,
SceGxm), the 3DS (the ARM11 and its VFP), the DS (the ARM9 and the ARM7), the GBA (the ARM7TDMI), the
GameCube (the Gekko) and Android. Where it runs, its cases are the check of a processor's description, beside per-instruction
data such as SingleStepTests; a new description starts from them. No processor this census lists as
missing has Amberlith cases yet: the Wii, Wii U, Xbox, Xbox 360, Saturn and Dreamcast have no
Amberlith build.

## Machines to come

ISAs described ahead of a machine of `src/sys`, with the machines that would use them.

| Machine | Processor | Kind | In xspe | Source if missing |
|---|---|---|---|---|
| HP zx6000, rx2600; SGI Altix; QEMU's ia64 machine; FreeBSD/ia64 | Itanium to Itanium 9500 | CPU | yes: `ia64`, models `itanium` `itanium2` `montecito` `tukwila` `poulson` (application level) | the system half: [ITANIUM] Vol. 2 (docs/refs.md) |

## Sources

How each source can be pinned in `cpmfile.json` (a `repo` at a commit, or a `url` with its SHA-512, as
`azahar-shared-font` pins a single file):

| Source | Pin | Notes |
|---|---|---|
| AMD R700 ISA guide | `url` https://xorg.freedesktop.org/docs/AMD/old/R700-Family_Instruction_Set_Architecture.pdf (1981803 bytes) | AMD's own TechDocs link answers with no file; `pdftotext -layout`, as `amd-gcn-ci-isa` |
| Duddie's DSP manual | `url` of the `.tex` at a Dolphin commit (raw.githubusercontent.com) | a document, not Dolphin's code: its tables are LaTeX environments (`DSPOpcode`, `DSPOpcodeBytefield`, `DSPOpcodeOperation`, `DSPOpcodeFlags`) |
| Teakra | `repo` wwylele/teakra at `3d697a18` (2025-08-24) | MIT |
| gb-opcodes | `repo` gbdev/gb-opcodes at `376f61c8` (2024-12-13) | CC0-1.0 |
| SingleStepTests sm83, z80 | `repo` at a commit (sm83 `f9c30210`) | MIT; test data, fetched by an option as `sst-65x02` is |
| pspdev binutils | `repo` pspdev/binutils-gdb at `a8b53fe2` (branch `allegrex-v2.44`) | GPL-3.0, as the pinned `binutils` |
| Mesa (r600, freedreno) | `url` of a release tarball at archive.mesa3d.org | MIT; gitlab.freedesktop.org's raw files sit behind a browser check |
| envytools | `repo` envytools/envytools at a commit | MIT |
| Xenia | `repo` xenia-project/xenia at a commit | BSD-3-Clause (each file's header) |
| QEMU | a release tarball | `target/hexagon`: GPL-2.0-or-later |
| Scanned manuals (Sega, Atari, NEC, Zilog, NXP) | `url` with SHA-512 where a stable host exists | read by hand; a generator only for a manual with text tables (NXP's) |

## NPUs and the other engines

No console of `src/sys` has an NPU with a public instruction set. The Switch 2's tensor cores are
instructions of its SMs (the MMA of `sm86`), not a separate processor; the Xbox Series' machine-learning
support is RDNA 2's packed dot products (`rdna`). The one NPU among the machines is the Galaxy S20+'s
Hexagon Tensor Accelerator, with no public ISA; its Hexagon DSP and HVX vector unit beside it are public
(QEMU, LLVM).

The other engines that run programs of their own are the audio DSPs (the GameCube's, the 3DS's Teak, the
Xbox's DSP56300 pair, the Saturn's SCU and SCSP DSPs, the Dreamcast's AICA DSP, the 3DO's DSPP, the
Jaguar's Jerry), the coprocessors with instruction streams (the Amiga's Copper, the Jaguar's object
processor, the GX, the GE, the PowerVR2's display lists, the VDP1's command tables, the CEL engine) and
the security and I/O processors (Starlet, Starbuck, the Vita's MeP, the 3DS's ARM9), which matter only
to an LLE. Decoders such as the MDEC, the IPU, XMA and the PC-FX's KING are devices.
