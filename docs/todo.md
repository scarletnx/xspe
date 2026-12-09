# Open work and open decisions

Items that are known and not done yet, each with what to do and why. When an item is done, remove it, and say so
in the commit that does it.

## Index

* [ctil](#ctil)
* [The bus](#the-bus)
* [Hexagon](#hexagon)
* [Xtensa](#xtensa)
* [Command ISAs and the frame](#command-isas-and-the-frame)
* [Input paths](#input-paths)
* [Windows and present](#windows-and-present)
* [PS5](#ps5)
* [grv on i915](#grv-on-i915)
* [Switch lle](#switch-lle)
* [CDC](#cdc)
* [Q35](#q35)
* [Media](#media)
* [Android](#android)
* [The CPU shader path (grvx64)](#the-cpu-shader-path-grvx64)
* [Dynamic builds](#dynamic-builds)
* [a32 host](#a32-host)
* [Older open questions](#older-open-questions)

## The bus

The bus layer is in [docs/bus.md](bus.md). These items come from the work that put every ISA on `defbus` and the
map's window inline in every access.

1. **The whole device decode inline, for maps with more than one device.** Today only the window compare is
   inline (`*bus-inline-decode-max*` is 1 in `src/core/mem.lisp`). The window alone already gives the time of a
   build with no bus on the cDSP interpreter, and a full decode adds each device's compare at every access site.
   Proposal: do not inline the decode with a fixed limit. Let the solver price the window alone against the full
   decode for each map, with the host's cost model, and choose.
2. **The hand-written buses that are plain maps, on `defbusmap`.** The buses of the PS1, PS2, PSP, N64, GBA, DS,
   GameCube and Mega Drive are hand-written, so their accesses are always calls and get no inline window. Port the
   ones that are a plain map. The PS1's mirrors, bus errors and lanes do not fit `defbusmap` today: describe what
   they need first.
3. **The MIPS recompiler and the window.** The recompiler's symbolic execution (`src/isel/guest-mips.lisp`,
   `src/rec/mips.lisp`) takes `(mips-bus-readN va)` as an effect it cannot see into. Teach it to read the
   window's `if` before a MIPS machine (the PS1, PS2, PSP, N64) gets a `defbusmap`; without it, a MIPS map
   breaks that pair.
4. **The 2% that stays on the cDSP interpreter.** With the window inline, the bench gave the no-bus time on the
   tree it was measured on (2.80 s), but 2.88 s against 2.81 s on a later main. The bench's addresses are above
   the window, so the cause is not the VTCM's compare. Profile the memory write handler of a kit with the bus
   against one without it (`kit-ram` and `kit-nobus2` in the bench folder of that work) before more maps use
   the window.

## Hexagon

[src/isa/hexagon/README.md](../src/isa/hexagon/README.md). Open decisions after V79's extended qfloat and FP8.

1. **A standing v79 test build.** `cdsp_qfx` exists only in a build whose model is v79, and it needs llvm-mc 23.
   Such a build was made with `-DXSPE_HEXAGON_MODELS=v79 -DXSPE_ENABLE_TESTING=ON -DXSPE_MEDIA_HOST=none`.
   In it, `cdsp_hvx`, `cdsp_qf`, `cdsp_sg` and `cdsp_fplib` are left out. Proposal: keep it as the standing v79
   test build.
2. **V81: described, not tested.** vconv_bf_qf32, vconv_qf16_f8, vconv_f8_qf16 and the DAZ read of subnormals
   come from QEMU. Proposal: add a v81 build and run qfxgen with `-cpu v81`; otherwise make them refuse at v81
   until they are tested.
3. **vilog2 on qf16.** QEMU passes the element sign-extended, so a negative NaN or infinity pattern gives an
   exponent and not the code. xspe follows QEMU and marks it as QEMU's rule. Proposal: keep it until the PRM or
   hardware says otherwise.
4. **The extension bits are 0 at reset.** QEMU's reset value cannot be seen, because a write always sets the bits
   before a read. Proposal: keep it.

## Xtensa

[src/isa/xtensa/README.md](../src/isa/xtensa/README.md). The guest ISA is described and tested (the MVP). This is
the work that is not done, and the decisions that the maintainer must make.

Open decisions (the current choice is the first option):

1. **The default configuration.** (a) `de233` (QEMU's de233_fpu, LX7, every option described here) (b) `kc705be`
   (c) `lx106` (the ESP8266) (d) the configuration of the first machine that uses Xtensa.
2. **The default byte order.** (a) little-endian (b) big-endian. `kc705be` is the big-endian test.
3. **The form of the register window.** (a) a view of 16 registers and a copy at each rotation, as IA-64 and QEMU
   do (b) a physical file indexed through WindowBase in each access (c) a core form `defregs :window` that the
   matcher knows.
4. **The encodings.** (a) written by hand in the manual's formats, checked by llvm-mc (b) a generator
   `tools/xtgen` from a configuration's `xtensa-modules.c.inc` (MIT, in QEMU) or binutils' `xtensa-modules.c`,
   with a `_regen` test.
5. **The loop-back's `taken` flag.** (a) a scratch register of the state (b) a field of core's `defcontrol`.
6. **ENTRY and RETW in the undefined cases.** (a) an illegal instruction exception, as QEMU does (b)
   `undefined`.

Work not done:

- **The QEMU run as a test.** The program's registers were compared with qemu-xtensa and qemu-xtensaeb by hand. Add
  a `qemuref.py` and a committed reference, as Hexagon has.
- **Not checked by an assembler:** SSA8B, L32AI and S32RI (llvm-mc-22 has none of them), and every big-endian
  encoding (llvm-mc-22 has no big-endian Xtensa; the program agrees with qemu-xtensaeb).
- **Options configured and refused:** FP and DFP, Debug, the MMU (TLB, rings without translation), caches, the
  timer, PRID, THREADPTR, RER and WER, Extended L32R (LITBASE), coprocessors.
- **Not described:** SIMCALL, FLIX, ATOMCTL, the MPU, the region protection.
- **Not tested:** the interrupts (levels, NMI, WAITI), RFI, RFWO and RFWU in a window handler, MAC16's semantics,
  the Boolean Option's semantics, double exceptions.
- **SBCL and ECL** are not on the machine where the description was written: the ECL oracle has not run.

## Command ISAs and the frame

[docs/hostisa.md](hostisa.md). The frame table drives the run loop on sw + x11_xcb and on Vulkan (lavapipe):
frame end to show 16.6 to 1.7 ms (sw) and 15.0 to 3.0 ms (vk).

1. **The real CRTC's latch** stays declared and unverified. Proposal: measure it on a display that may be
   driven before trusting its row.
2. **Who reports the CRTC's kind:** proposal: winx11 calls `frame_crtc` from RandR, which also gives the sw path
   vblank stamps (with item 2 of "Windows and present").
3. **A device without present_wait** (lavapipe) blocks inside vkQueuePresentKHR. Proposal: no vblank anchor for
   it; price the present from the build's vklimits extensions.
4. **io_uring in the kit:** 2.6 times less late than epoll on launchpad (Linux 6.12). framewait.h stops the
   build on Linux today. Proposal: port tests/hostisa/waitlinux.c into framewait.h with a Linux kit test.
   Also missing: event ports, /dev/poll, pollset; frame waits on win32 and dos (table off there).
5. **The NES samples its pad at the frame's end, before the wait.** Proposal: wire HOSTISA_INPUT_PLACE /
   HOSTISA_INPUT_WAY into hid.c (with the input paths' solver), or move the sample to the frame's start.
6. **The resolute conversion proof** needs a ctil form that emits a call sequence from a table. Proposal:
   that form first, then DOS port I/O (VBE, the retrace, the 8042, the gameport).
7. **Declared, not measured:** i915 raw, Adreno, Mali, Metal, DOS VBE, Android, the sdl3 and none windows,
   every input back end (estimates except SDL's 6 us).

## Input paths

[docs/hid.md](hid.md), section "Paths".

1. **The per-key clock stamp on dos** (hid_clock_ns: 64-bit divisions and an INT 80h) is about 65% of today's
   keyboard event cost on the i486. Proposal: stamp in PIT ticks, convert only when a stamp is read.
2. **The :ops prices are measured on a FreeBSD/i386 build** of the path code (tools/hidgen/i486ops), not inside
   the DOS loader; 86Box confirms the ranking. Proposal: keep it, and rerun i486ops after a path changes.
3. **Direct paths for pads from raw HID or evdev reports.** No back end delivers a raw pad stream today.
   Proposal: wait until one delivers raw reports as a :stream row.
4. **Q35's XSPE_I386_MODELS also sets the host's -march,** so a q35 DOS build makes an i486 guest. Proposal:
   split the host's -march from the guest's CPU models.
5. **The NES keys from the keyboard** (L=A, K=B, Backspace=Select, Enter=Start, arrows) come from the
   keyboard-as-pad solver. Proposal: keep it; change keys in hidkeys if wanted.
6. **Guests still on the shim:** listed in docs/hid.md; port each as it is touched.

## Windows and present

[docs/window.md](window.md). From the multiplexer, DOS VBE and win_raw work.

1. **The direct present (no copy under MAILBOX and IMMEDIATE) is no faster on either driver.** Lavapipe on Xvfb:
   21-46 ms frame end to present return, against 6-23 ms copied. ANV through a headless surface (no DRI3 on
   Xvfb): MAILBOX direct 0.5-1.0 ms average and 36 skipped frames in 600 (the acquire with timeout 0 finds no
   free image), FIFO copied 0.2-0.8 ms with none skipped; the headless surface offers no IMMEDIATE, so that run
   fell back to FIFO. A real display with a compositor and scanout is not measured. Options: (a) the copy for
   every mode, the direct path removed or behind a build constant off by default (the agent's choice);
   (b) keep the direct path with an acquire that waits up to one refresh (not measured); (c) make copy against
   direct a priced choice of the present command ISA per device, the measurements its first prices (proposed).
2. **The display size on X11.** X11 reports it as unknown, so X11 runs pick the native layout, and winx11.c puts
   the second window right of the first. Proposal: set the display size from RandR and call `win_place`, as
   winsdl.c and winwin.c do.
3. **DOS VBE.** (a) The 4F07h flip at vertical retrace against tearing (needs a second page): when a game shows
   tearing. (b) Read the mode's 15/16-bpp field positions instead of assuming them: small, do it now.
4. **Banked VBE 1.2** (for example the GD5430). Proposal: leave it out; a run on such a card says once that the
   picture is not shown.
5. **Gamepads on Windows.** Proposal: XInput, not raw HID reports.
6. **`KIT_VK_GPU`.** The user asked for it; the agent kept the documented `KIT_VK_DEVICE` (docs/run.md)
   instead. Ask the user: (a) add `KIT_VK_GPU` as an alias of `KIT_VK_DEVICE`, (b) rename to `KIT_VK_GPU`,
   (c) keep `KIT_VK_DEVICE` only.

## PS5

The Unity game (CRYMELIGHT) loads 2381 files and runs 1500 frames, all black. File reads stop near frame 270
while the main loop keeps flipping; the game prints "Error initializing UnityScriptLoader :
System.NullReferenceException".

1. **HLE for the init calls that return 0 without filling their outputs.** sceAudioOut2Initialize and
   ContextQueryMemory, sceNpEntitlementAccess, sceUserServiceGet*, then sceNpCheckCallback, sceNpGetState and
   AccountId, sceVideoOutGetOutputStatus and ConfigureOutput, sceImeKeyboardGetInfo, sceSslInit, sceHttp2Init,
   sceNpWebApi2Initialize, sce::Json (42 unknown NIDs). Proposed next, then rerun to find what the loader waits for.
2. **Storage images in compute** are refused; one dispatch the game makes needs them. Proposal: next after 1.
3. **GDS** (ds_* with the GDS bit) is not modelled; one dispatch writes it. Proposal: a small buffer per queue,
   as Mesa does.
4. **One direct memory mapped at two addresses** is not modelled (logged at --log 1; not seen). Proposal: wait
   for a game that needs it.
5. **PCMPESTRI/M with VEX.W1 read RAX and RDX like REX.W:** unverified on hardware. Proposal: keep until a
   hardware check.
6. **Failing tests not caused by this work:** ps4_draw ("fmt 110592"), x86_enc and x86_semall fail on main too.
   The kernel's direct-memory change has no test (sys.orbis has no kernel tests).

## grv on i915

Every exact float kind passes on the UHD 630; BC1-7 and E5B9G9R9 decoders match. Open:

1. **Register spilling, then ASTC.** The three ASTC decoders run out of registers. Proposed design: spill
   everywhere (store after the definition, reload at each use), victims with the furthest last use, retry on each
   refusal; θ/γ values that share registers excluded. **Target: open question for the user.** The user chose
   linear scratch first, hardware scratch once measured; the linear frame lacks a per-thread index on 2-D
   dispatch and needs new data-port messages, while Mesa's hardware scratch (MEDIA_VFE_STATE per-thread scratch,
   scratch block messages) is simpler to emit. Proposal: ask whether to go straight to hardware scratch.
2. **grv to SPIR-V and the reference test.** A full grv → SPIR-V back end (all kinds, γ/θ as structured
   control flow, memory, images, atomics, barriers, codec-call frames), texdec.lisp moved into tests/ as the
   reference, and the metrics test (exact diffs, max abs diff, PSNR, SSIM or ΔE) on lavapipe and i915. About
   1.5-2.5k lines.
3. **Transcendentals in exact builds** are refused, since core's fex2/flg2/fsin/fcos come from the host libm and
   are not correctly rounded. Proposal: make core's versions correctly rounded (src/core/fwide.lisp is close),
   then derive exact sequences.
4. **fsqrt/frsq in exact builds** are refused. Proposal: an integer square-root expansion like fdiv's (about
   100 instructions).
5. **NaN canonicalization** costs 2 instructions per float op, also in unsafe builds. Proposal: let
   XSPE_FLOAT_MODEL=unsafe drop it (any NaN payload), keep it in exact builds. The unsafe model is not yet
   built or measured on the device.
6. **`*grv-kind-expand*` is global per kit,** so i915's expansions also apply to other back ends' graphs in
   the same kit (correct, maybe slower). Proposal: a per-back-end table later.
7. **The plan for transcoding** (ASTC ↔ BC as a solver problem) is in docs/transcode.md, not started.

## CDC

The 6600 deadstarts KRONOS 2.1 to ENTER DATE / ENTER TIME; the Cyber 175 reaches "NOW LOADING THE NOS SOFTWARE
SYSTEM"; the Cyber 18 runs core images with its teletypewriter.

1. **The 885-42 and 844 disks** (DtCyber's dd8xx.c as the cross-check), so KRONOS and NOS load past their
   prompts; then the Cyber 175's ESM.
2. **MSOS on the Cyber 18** needs a disk controller first.
3. **Cyber 18 host tiles:** the enhanced instructions name their register by Rb, so none is a tile yet;
   tiles under an assumed Rb.
4. **The Cyber 18's 65K mode and paging,** and SIO, SPS, DMI and EMS (refused today).
5. **Unverified, marked in the source:** pp6000's EXN/MXN/MAN (CEJ/MEJ option, not checked against the 6000
   hardware reference); the Cyber 18's Reject for an absent device, DVI's remainder sign, the LRG/SRG table order
   and overflow bit, ECC's status, and its basic-set times (the 1700's are used).
6. **The KRONOS and NOS tests** (`cdc6600_kronos`, `cy175_nos`) need a tape path and have not run under ctest.

## Q35

[src/sys/q35/README.md](../src/sys/q35/README.md). SeaBIOS posts, OVMF (QEMU 11.1.2's edk2-x86_64-code.fd)
boots to the UEFI shell, q35_long64 and q35_pm86 pass.

1. **wattOS stops at Linux's `timer_irq_works`** (about 35G instructions, 50 minutes): a #GP with error 0182h,
   because IDT gates 2Ch, 30h-32h, 34h and 36h-3Fh are zero on the IDT's physical page (08901000h) while all the
   others are set. Likely an emulation bug in a 64-bit string op or bitop, or a write to the wrong page. Next:
   watch writes to physical 08901300h.
2. **Visopsys 0.92** stops at "Error -24 reading 1 sectors at 17, disk cd0": its READ(12) PIO packet puts the
   byte count limit in the FIS's LBA-mid expansion byte, so the limit is 0 and the ATAPI device aborts it, as
   QEMU's validate_bcl does (QEMU 11.1.2 itself does not boot this ISO). Proposal: keep the device as it is.
3. **Not done:** compatibility-mode SYSCALL, 1G pages, LA57, VME/PVI, IA-32e mode's 16-byte call gates (refused);
   SMM keeps the IA-32 state map; the OVMF vars flash is not written back to its file and pflash has no E8
   command; LOOP/INS/OUTS in 64-bit mode ignore address-size and segment-override prefixes; RAM top 128 GiB.
4. **Unverified:** the 16-bit TSS switch keeps the upper halves of EFLAGS and the general registers; the [SDM3]
   sections used for call gates, VM86 and the I/O bit map.

## Media

[docs/media.md](media.md).

1. **ATRAC3 and ATRAC3plus through the media state.** libavcodec needs the stream's channel count and sample
   rate, and `host-media-open-config` does not pass them, so these two codecs cannot open yet. Add them with their
   first HLE user (the PS3's cellAdec).
2. **JPEG on i915 MFX.** H.264 is done (`XSPE_MEDIA_HOST=i915`, docs/media.md "The i915 MFX back end"); JPEG
   is the same back end's next codec: `MFX_JPEG_PIC_STATE`, a `MFX_QM_STATE` a DQT table,
   `MFX_JPEG_HUFF_TABLE_STATE` (the DHT description then keeps its counts and values), a `MFD_JPEG_BSD_OBJECT` a
   scan, the planar output of the JPEG's sampling. With the GPU rules (render node only, a timeout on each run,
   the kernel log checked after each run).
3. **H.264's decoding process is hand-written C** in medmfx.c (picture order counts, reference lists, reference
   marking, output order, the scaling-list fallback rules). Only the syntax and the command fields are derived.
   This goes against "codecs are never hand-written". Proposal: describe the process as data beside the syntax
   (H.264 clause 8.2) and derive it; keep medmfx.c's version as the oracle until then.
4. **The tiled output:** the engine writes Y-tiled NV12 and the CPU detiles it (about 200 us a 720p picture).
   Proposal: the presenter imports the tiled surface (same GPU), the detile kept for read-back only.
5. **A drain call:** the media state has none, so held pictures are given at end of stream only in the tests
   (`medmfx_flush`). Proposal: `host-media-flush` in src/lib/media.lisp for both back ends.
6. **The submit lists every buffer of the stream** (about 186 us at 720p, split not measured). Proposal: list only
   the picture's references and its own buffers, and measure.
7. **Long or short slice format:** long is used (the driver gives the header's fields); anv uses short on gen 12.
   Proposal: keep long.
8. **Where MFX's prices live:** src/hostisa/media/i915.lisp as the back end's steps; the ioctl layouts stay in
   kmd.lisp. Proposal: accept, or move the submit/wait blocking data into src/isa/i915.
9. **Untested:** long-term references and MMCO operations (x264 does not make them).

## Android

[docs/android.md](android.md).

1. **Runs on a device.** The kit is compiled only. First the rooted kit through `adb push` and `adb shell`
   (headless), then an APK: tests/isa/adreno/bringup/presentapk.sh packs the raw present's (the manifest, aapt2,
   apksigner), which ran on two phones; the kit's own is the same steps over its library.
2. **XSPE_ANDROID_CPU.** Set `-mcpu` when the target phone is known.

## a32 host

Branch `a32host` (worktree ~/lisp-ps3-a32host, scratch ~/.cache/a32host, build ~/.cache/a32host/build:
subleq, `XSPE_ENABLE_TESTING=ON`). The aim: `XSPE_HOST=a32`, so that armeabi-v7a and armeabi build and run kits.
The work stopped at the coordinator's order. Where it stopped:

Done (WIP commit):
- `src/isa/a32/model/v7a.lisp` (armeabi-v7a floor: ARMv7-A, Thumb-2, VFPv3-D16), `v7aneon.lisp` (with NEON,
  D32), `v5te.lisp` (armeabi: ARMv5TE User, soft float, `:fetch-bytes 4`). Not in any build list yet.
- `src/isel/guest-a32.lisp`: the host-neutral reading of the A32 semantics (the condition AL, the IT state,
  the slots, `a32-canon`, `a32-writes`), moved out of `a32x86.lisp`. `isel_a32` and `isel_prove_a32` pass.
- `src/isel/a32.lisp`: the host layer. The tiles of a host model, one table for each set (`:arm` A32,
  `:thumb` T32+T16), the forms of an encoding (flag fields, LSL #0) as tiles `NAME/k` (`*a32-forms*`), flag
  writes as `:clobbers (:cpsr)`, T16 `:low-regs`, the traps on Rd 13/15 removed (the map never gives them),
  static values as register leaves (`a32-leaf-p`, `a32-leaf-cost`), `a32-pick-set` (A32 or Thumb by price).
  On v7a: 178 A32 tiles, 240 Thumb tiles. Its last edit (trap pruning, leaf cost) is not run yet.
- `src/isa/a32/cost.lisp`: the price of a form = max(its semantics under generic-cpu, its fetch, bytes /
  `:fetch-bytes`); `a32-const-units`. Not in `files.cmake` yet.

Next steps, in order:
1. Run `a32.lisp` again (`sh ~/.cache/a32host/ev.sh v7a <guest-a32.lisp + a32.lisp> x2.lisp`; ev.sh loads
   core, a32 with the given models, isel core) and fix what fails.
2. `src/isa/a32/files.cmake`: the host role. When `XSPE_HOST=a32`, add `XSPE_A32_HOST_MODEL` to the model list
   (after the guest models), load `cost.lisp`. Add `a32` to the `XSPE_HOST` strings in `src/files.cmake`.
3. `src/isel/a32a32.lisp` (as `m68km68k.lisp`): guest model -> host model, for each set, `verify-insn-pair` and
   `prove-insn-pair`; test `isel_a32host` in `tests/isel/tests.cmake`. Then a second guest, `sha32.lisp`
   (SH-2/SH-4 -> a32, 32-bit registers, the cheapest pair; needs the static leaves for SH's immediates).
4. Encoders in `src/isa/a32/enc.lisp` from `gen/enc.lisp` (as `src/isa/sh/enc.lisp`: insn-match | fields), T32
   as two halfwords (the first the high one). A host test harness: emit a plan as words, run them in the a32
   guest interpreter (the oracle), compare with the source guest's interpreter.
5. `cmake/androidapi.cmake`: `xspe_android_host` gives a32 for armeabi-v7a and armeabi; a model from the ABI
   and `XSPE_ANDROID_CPU` (armeabi v5te; armeabi-v7a v7a; a NEON core v7aneon and `-mfpu=neon`; an ARMv8 core
   a57); `cmake/android.cmake` drops its refusal. Kits (machine subleq, interpreted, as arm64-v8a's) with
   `~/.cache/xspe-kitgate.sh`: armeabi-v7a r30 and r23c, armeabi r14b and r10e, app and rooted rows.
6. The recompiler for a32 (regmap with AAPCS r4-r11 callee-saved, emit, gen) does not exist: `src/rec` is
   x86-only (docs/isa.md, "3. The recompiler"). The code region is host-neutral; the unix resolute calls
   `__builtin___clear_cache` after a commit (check it on r10e's clang 3.6, which calls libgcc's
   `__clear_cache`, and the `cacheflush` syscall as a fallback).
7. A second oracle: `/usr/local/bin/qemu-arm` is bsd-user (FreeBSD/armv7 binaries only), so it cannot run an
   Android (Linux) kit. It can run a freestanding FreeBSD/armv7 test binary with raw syscalls.
8. Docs: docs/android.md's ABI table, docs/isa.md's hosts, docs/refs.md ([NDK-ABIS]: the NDK's ABI page with
   its version; [ARMARM7], [ARMARM5] and [AAPCS32] are already there).

Decisions for the user: (a) the A32/Thumb choice per block by price (the solver's choice) or per kit;
(b) armeabi-v7a's default model v7a (no NEON) when `XSPE_ANDROID_CPU` is empty.

## The CPU shader path (grvx64)

1. **Mask fusions** (`grv-host-fusions` on `:x86-lanes`).
2. **Polynomial transcendentals under the unsafe float model.** They are call-outs today.
3. **AVX-512.** x86-64-v4 uses the AVX2 class with v4 prices. EVEX forms, 16 lanes and k masks need a 16-lane
   frame, and the frame contract is 8 lanes. Proposal: keep 8 lanes, and add EVEX 256-bit tiles (for example
   VPLZCNTD for clz) only when a v4 host can run the tests.
4. **Legacy BLENDVPS** (SSE4.1, fixed XMM0) is not used; v2 uses the 3-operand xor blend. Proposal: keep it (one
   back end, no fixed-register handling) unless a benchmark shows a gain.
5. **The roundEven rewrite is proved by derivation and a sampled check,** because the bit-blaster has no
   FCVT-TO-INT. Proposal: add FCVT-TO-INT to the bit-blaster, so SAT proves it.
6. **A dynamic CPU build uses the v1 class** (4 lanes) with no run-time dispatch. Proposal: keep it until a
   measurement shows a gain.
7. **VP loops through grvx64 (θ).** Branch grvx64, test `tests/isel/rsxgrvx64.lisp` (`isel_rsxgrv_vp`, off
   unless `-DXSPE_TEST_RSXGRV_VP=ON`). The VP graphs are right on grvrun (`isel_rsxgrv`: 0 differences, loops
   included), but compiled by grvx64 a loop gives wrong outputs: test programs 63-65 (the counting loop with
   BRB) leave o[0] at its reset value (0 0 0 1) in some lanes, and program 70 (entry inside a loop) never ends.
   The fault is in `gx-theta` (`src/isel/grvx64.lisp`) or in how the VP graph's θ carries on/pend/steps (bools
   and u32s). Until it is fixed the test skips graphs with a θ, and the presenter (`psv-theta-p`,
   `src/sys/ps3/presentswgrv.lisp`) runs such programs on VP-RUN. Next: a small θ graph in grvx64.lisp's own
   test (a bool and a counter carried, lanes leaving at different trips) against grvrun.
8. **Random flow program 72 traps in RSXGRV-VP-GRAPH** (index out of bounds, reported at ctil
   prelude.lisp:182, a SETF expansion) with `rsxgrvx64.lisp`'s generator; `isel_rsxgrv`'s generator never hit it.
   This could crash the presenter. Reproduce: `cmake -DXSPE_TEST_RSXGRV_VP=ON build-sw`,
   `~/.cache/xspe-kitgate.sh ctest -R '^isel_rsxgrv_vp$'` in build-sw, then run
   `build-sw/tests/lower/isel_rsxgrv_vp` under lldb (`lldb --batch -o run -o bt`) for the C function; that run
   was stopped before it finished. Likely an `*RV-...*` table indexed by a target past slot 543 or a level at
   the limit (`rv-loop`, `rv-range`, `rv-mark-range`).
9. **Then** finish `isel_rsxgrv_vp`: an empty golden `tests/golden/isel_rsxgrv_vp.out` written from the run
   (operations and random programs already match VP-RUN at native after the cbank fix), and run it with
   `present_swgpu_grv` and `isel_grvx64` in build-v1 and build-v3 (`~/.cache/xspe-kitgate.sh ninja -C <dir>`
   first). Not yet done at v1 or v3 for any of the VP work. present_swgpu_grv(_reset) were not rerun after the
   cbank fix and the loop guard; the reset golden's "compiled 2" may change if the scene's VP has a loop.
10. **VP decisions, each with a proposal:** branches are predication; add γs that skip untaken regions only when
    a profile shows it matters. Dynamic cbank (a0-relative c[]) is a call-out; a VPGATHERDD plan on AVX2. BRA
    stays refused (Cg does not emit it). The cache key hashes all 2176 program words plus start and limit; keep
    it unless the per-draw hash shows in a profile. BRB/CLB bits are run-time values, not in the key; keep (one
    compile serves every pattern). The presenter zeroes sh-const 1872..2047 (FP-RUN's constants) so c[468..511]
    read 0 as in VP-RUN: confirm. The step-limit check inside loops matches VP-RUN exactly; drop it only where
    the trip bound proves the limit unreachable.

## Dynamic builds

Build models (`docs/build-models.md`). Branch `dynbuild`, worktree `~/lisp-ps3-dyn`.

1. **Finish the native-format pick in spec and profile builds** (commit "vk: WIP the native-format pick in spec
   and profile builds too"). Why: the user's rule is to always prefer the device's native formats, and the user
   chose a run-time pick for the baseline builds too. A device build stays check-free.
   - Done: both plans are compiled in every build whose format table is the spec's, `KIT_VK_FORMAT_PICK` is in
     `vklimits.h` for spec, profile and dynamic, and `present.c` enables BC and ASTC LDR as the device has them.
   - Where it stopped: the scoped test run was stopped before it ended, so no results are known and the goldens
     are not updated.
   - Next: run the tests below on lavapipe and look at each diff. On lavapipe (which has BC), the spec builds'
     present tests now sample DXT natively. Expect `present_texgpu`, `present_textrace` and
     `present_notexformat` to lose their "decoded on the GPU" lines; check that the pixels do not change, then
     accept the goldens.
   - `present_texbc` exists to test the GPU decode of random DXT blocks. Keep it on the decode path: pass
     `-DKIT_ENV=KIT_VK_OFF=VK_FORMAT_BC1_RGBA_UNORM_BLOCK,VK_FORMAT_BC2_UNORM_BLOCK,VK_FORMAT_BC3_UNORM_BLOCK` (see
     `present_texgpu_dynoff` in `tests/present/tests.cmake`). Then add a second test that samples natively.
   - The reference device (`host-vkp-format-features` in `src/present/hosts.lisp`) has every format, so the
     Lisp eval tests of a spec build now take the native plan. Check the eval goldens that print texture paths
     (for example `present_textrace`).
   - Commands. The maxwell present tests take about 45 minutes each, so leave them out unless the change
     touches them:

     ```sh
     cmake -S ~/lisp-ps3-dyn -B ~/.cache/dynbuild/b-ps3 -G Ninja -DXSPE_VK_GPU=1 \
         -DCPM_SOURCE_CACHE=$HOME/.cache/cpm -DXSPE_ENABLE_TESTING=ON
     ninja -C ~/.cache/dynbuild/b-ps3 ctil
     L=/usr/local/share/vulkan/icd.d/lvp_icd.x86_64.json
     cd ~/.cache/dynbuild/b-ps3 && env VK_ICD_FILENAMES=$L VK_DRIVER_FILES=$L ctest -R \
         '^(present_(gpu|texgpu|texbc|textrace|noformat|notexformat|gpu_dyn|texgpu_dyn|texgpu_dynoff)|rsx_plan|rsx_fmtdiff|maxwell_(formats|ticfmt|rtvk)|pm4_spec_tex|vk_bans)$'
     ```

   - Always set `VK_ICD_FILENAMES` and `VK_DRIVER_FILES` to the lavapipe ICD. Without them the presenter takes
     GPU 0, the Intel iGPU, whatever `XSPE_VK_GPU` says.
   - Then update `docs/build-models.md` ("Formats: the device's native format first"): spec and profile builds
     pick at run time too, and only a device build checks nothing.
2. **ETC has no host plan.** `vk-format-codec` (`src/isa/vk/format.lisp`) takes BC and ASTC LDR only, so ETC1 and
   ETC2 guests (PICA) are always decoded. Add ETC2 as a host codec (ETC1 data is valid ETC2 RGB8), with the
   same optional-format pick.
3. **Metal has no dynamic form.** Baselines and dynamic builds take the spec tables (apple7).
4. **The mobile and Apple generic GPU cost models have one member each** (`vkmobile` = Mali-G715, `applegpu` =
   M5). Measure an Adreno and an older Apple GPU through ucas, then run `tools/costmean/costmean.py`.
5. **The run-time floor refusal is untested.** No conforming device here is below the floor. A test could build a
   dynamic present with a raised floor (a test-only `vklimits.h`) and check the refusal message.


1. **The x86 EVEX tests.** Some x86 tests on main fail since the EVEX commits (`VMOVDQU32` unknown). Decide
   whether to fix the encoder or the tests.
2. **subleq.** The default variant (sq32), end of input as -1, and the stats golden file: confirm or change.

## Switch lle

Where the nx lle boot (Hekate -> Atmosphère -> Horizon's sysmodules on the
modelled T210) stopped, branch `nxlle`, 2026-12-09.

### Harness

- Build the kit only through the gate (RAM is short):
  `~/.cache/xspe-kitgate.sh ninja -C build-nxlle kit.nx.a57.lle`.
  The build directory's `XSPE_A32_MODELS` is now `a9sys;arm7tdmi`
  (src/sys/nx/machine.cmake replaces an old `arm7tdmi` cache entry).
- Run: `T=7200 SD=$HOME/.cache/nxmle/sd-cal3.simg ~/.cache/nxlle-runs/run.sh NAME 20000 2`
  (copies the kit first, `--no-gpu`, log in `~/.cache/nxlle-runs/NAME.log`; a
  full run is about 70 minutes, usb's init about 10-25 minutes in).
- Service map: `python3 ~/.cache/nxlle-runs/svcmap2.py NAME.log > NAME.map`,
  then `diff fd98.map NAME.map` (fd98 is the reference before this work).
  Delete the logs once read (they reach 200+ MB); keep the maps.
- Useful greps: `nx soc: XUSB`, `i2c: 18h`, `nx soc: APE`, `APE mailbox`,
  `nx adsp`, `asid 000E` (usb), `svc 26` (Break, its buffer follows).
- Scoped tests: `ctest -R 'a32_(a9|v4t|v5|v6|two|vfp|sync|prog)$|nx_soc'`
  in build-nxlle (pass). `dev_gic` fails on this branch without changes to
  src/dev/gic (pre-existing).

### usb (first blocker)

- Done: XUSB padctl/IPFS/PCI config/xHCI/device windows from the TRM
  (tools/t210gen -> src/dev/tegra/gen/xusb.lisp, src/dev/tegra/xusb.lisp):
  the device's PCI ID read, the UPHY PLL polls and EP_RELOAD now pass. usb's
  host side (7009_0000h) is never touched in these runs; the host Falcon's
  start is HLE (USBSTS.CNR) and its mailbox is not answered.
- Then usb probed the BM92T36 PD controller (I2C1 18h), got no acknowledge
  and aborted (run xu3: map identical to fd98's, usb GETs fatal:u).
- WIP on main (commit "WIP dev/i2c: the BM92T36"). **Pending issue: with it the boot is worse than fd98** (usb stops after usb:pd/usb:pd:c and its dependants never start, see below); it is kept because power delivery must be modelled anyway, so resume from here: the part answers, but usb now
  registers only usb:pd and usb:pd:c and loops reading the alert pad (gpio
  session cmd 9, PK4) every 10 ms; hid, psc, fatal and the rest never
  start (ad4.map, ad5.map: worse than fd98). With PK4 low (ad3) it read
  ALERT_STATUS in a loop instead. The last change (a SYS_RESET reports a
  pull, ALERT bit 3, PK4 low while ALERT_STATUS is non-zero) was built but
  its run was stopped before usb's PD init: run it first.
- Next: find what usb's PD init waits for, from the I2C traffic only (no
  disassembly): which ALERT bits / STATUS1 bits after SYS_RESET (candidates:
  PLUGPULL, VSAFE (STATUS1 bit 10), SPDSNK) using [L4TBM92]'s state machine
  (bm92txx.c, around its alert handler) as the facts. If it cannot be
  settled, revert the PK4 drive or the part to get back to fd98's map and
  look at usb's fatal (result 265h) instead.

### audio (second blocker: ADSP)

- Done but never exercised (commit "WIP nx lle: the APE ... and the ADSP"):
  a9sys CP15/VFP, src/sys/nx/soc/ape.lisp (AMISC mailboxes, AMC EVP+ARAM,
  AGIC -> CCPLEX SPI 102/103), src/sys/nx/adsp (reset from CAR, bus, A9
  private GIC/timers, PL310, SMMU client AB8h). No run since usb changed
  reached audio's ADSP boot (ape1.audio.txt / fd98.audio.txt show the
  sequence: EVP writes at 702E_F700h, reset vector 8050_0000h, SHRD_MBOX[0]
  write, then a 5 s wait -> fatal 2153-1542).
- Next, once audio gets there: check `nx adsp: out of reset`, its
  exceptions (`nx adsp: exception`), `APE mailbox ... by the ADSP`. Expect
  missing Thumb-2 privileged forms (CPS, SRS/RFE, SUBS pc, lr) and the A9's
  MMU (only said once: short-descriptor walk needed if the firmware maps
  non-identity). Firmware may be run, never disassembled.
- Then the expected next blocker: acc:u1 for am.

## ctil

Data-oriented rework of ctil (branch `ctil-dod`, stopped after its first commit, `_setjmp`). Measured on
fbsd-srv, the ps3 cell hle kit's `kit.c` step with `CTIL_WORKERS=1` and `XSPE_CTIL_CACHE=OFF`: before, 677 s
cold (empty search cache: 584 user, 92 sys) and 84.3 s warm, 1.36 GB peak RSS; after `_setjmp`, 574 s cold
(0.6 sys) and 78.5 s warm, `kit.c` byte-identical both times. Profile (pmcstat, cold): `eval` 28 % self,
the setjmp's sigprocmask ~13 %, `hash_obj` + `equal` 9 % (EQUAL tables keyed on deep forms), the macro
expansion cache (`expand_form`, `hash_slot`, `macro_fn_of`) ~6 %; warm: `lw_let` + `store_join` 18 %.
Next, biggest first:

* `eval`'s hot path: the keyword test reads the symbol's name (`SYM_NAME(form)[0] == ':'`, 8 % of
  `eval`): a flag set when the symbol is made. `OBJ_LINE(form)` is 13 % of `eval`: a cons as one
  16-byte record {car, cdr, pos, xi}, `pos` a u32 index into a deduplicated (file, line) table
  (`CTIL_MAX_POSITIONS`, 0 = none), `cons` copying a cached current pos; cold special operators out of
  line, so `eval`'s frame shrinks.
* The macro expansion cache: per cons (`xi` above), an arena of {form, key, expansion} reset at each
  collection, instead of an EQ hash table.
* Strings (the user's design): a deduplicated immutable pool (symbol names, package and file names,
  literals) and a mutable pool for string objects, both static `.bss` arrays with named bounds; a
  string is a view {pos u32, size u32}, compared by both fields and hashed as the 64-bit view; no NUL
  terminators, printing through `%.*s` views. The names ctil compares (`sym_is`, `eval_sym_is`,
  `strcmp(SYM_NAME...)`, ~300 places, most in `lower.c`) become an X-macro list of tokens whose views
  are interned at start-up, so a comparison is one 64-bit compare.
* The type store is done (an SoA arena, `CTIL_MAX_TYPE_ENTRIES`; on rivulet, warm `kit.c` with one
  worker 98.2 s to 77.0 s). Note for the next measurements: the search cache's digest holds ctil's own
  binary, so the first run of a new ctil is cold; measure its second run.
* **The unix resolute does not compile under gcc 14.2 (Debian 13) with `-Werror`**, on main too: 222 of
  the 320 reader, eval, reject and lower tests fail on rivulet. 173 stop at a format truncation
  (`resolute/unix/unix.c:657`, `snprintf` of a path into 4096 bytes), 45 at array bounds
  (`resolute/unix/unix.h:585` and `:630`, a subscript of a `uint8_t[0]`). Fix the resolute, not the flags.
* Keep EQUAL hashing as it is: table slot order is iteration order (`%hash-pairs`), so a new hash
  function could change emitted C.
* Docs: an arenas/bounds section in docs/ctil.md (the 0 rule, index widths, how to raise a bound).

Harness in `~/.cache/ctildod` on fbsd-srv: `runkit.sh` (the kit step with any ctil binary), `measure.sh`
(cold + warm, identity against `kit.base.c`), `idrun.sh` (scoped tests, outputs kept per tag),
`bench.sh` (12 heavy tests one at a time), `ctil.base` (main's binary) and its profiles. Already failing
on main, before any change: `reject_weakfrozen` (the `*WT-MODE*` name clash with `src/core/audwt.lisp`)
and `isel_workers` (golden byte counts).
