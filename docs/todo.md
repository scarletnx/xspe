# Open work and open decisions

Items that are known and not done yet, each with what to do and why. When an item is done, remove it, and say so
in the commit that does it.

## Index

* [The bus](#the-bus)
* [Hexagon](#hexagon)
* [Command ISAs and the frame](#command-isas-and-the-frame)
* [Input paths](#input-paths)
* [Windows and present](#windows-and-present)
* [PS5](#ps5)
* [grv on i915](#grv-on-i915)
* [CDC](#cdc)
* [Media](#media)
* [Android](#android)
* [The CPU shader path (grvx64)](#the-cpu-shader-path-grvx64)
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

## Media

[docs/media.md](media.md).

1. **ATRAC3 and ATRAC3plus through the media state.** libavcodec needs the stream's channel count and sample
   rate, and `host-media-open-config` does not pass them, so these two codecs cannot open yet. Add them with their
   first HLE user (the PS3's cellAdec).
2. **The first raw video engine: i915 MFX.** H.264 first, then JPEG, on the UHD 630. The H.264 slice header is
   described as data, and the per-picture MFX command sequence is in docs/media.md. Start it when no other work
   drives the same GPU, with the GPU rules (render node only, a timeout on each run, the kernel log checked after
   each run).

## Android

[docs/android.md](android.md).

1. **Runs on a device.** The kit is compiled only. First the rooted kit through `adb push` and `adb shell`
   (headless), then an APK: tests/isa/adreno/bringup/presentapk.sh packs the raw present's (the manifest, aapt2,
   apksigner), which ran on two phones; the kit's own is the same steps over its library.
2. **XSPE_ANDROID_CPU.** Set `-mcpu` when the target phone is known.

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

## Older open questions

1. **The x86 EVEX tests.** Some x86 tests on main fail since the EVEX commits (`VMOVDQU32` unknown). Decide
   whether to fix the encoder or the tests.
2. **subleq.** The default variant (sq32), end of input as -1, and the stats golden file: confirm or change.
