<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# Open work: host platforms, command ISAs, input, media and Android

Back to [docs/todo.md](../todo.md).

## Command ISAs and the frame

[docs/hostisa.md](../hostisa.md). The frame table drives the run loop on sw + x11_xcb and on Vulkan (lavapipe):
frame end to show 16.6 to 1.7 ms (sw) and 15.0 to 3.0 ms (vk).

1. **The real CRTC's latch** ([#1456](https://github.com/scarletnx/xspe/issues/1456)) stays declared and unverified. Proposal: measure it on a display that may be
   driven before trusting its row.
2. **Who reports the CRTC's kind:** ([#1457](https://github.com/scarletnx/xspe/issues/1457)) proposal: winx11 calls `frame_crtc` from RandR, which also gives the sw path
   vblank stamps (with item 2 of "Windows and present").
3. **A device without present_wait** ([#1458](https://github.com/scarletnx/xspe/issues/1458)) (lavapipe) blocks inside vkQueuePresentKHR. Proposal: no vblank anchor for
   it; price the present from the build's vklimits extensions.
4. **io_uring in the kit:** ([#1459](https://github.com/scarletnx/xspe/issues/1459)) 2.6 times less late than epoll on launchpad (Linux 6.12). framewait.h stops the
   build on Linux today. Proposal: port tests/hostisa/waitlinux.c into framewait.h with a Linux kit test.
   Also missing: event ports, /dev/poll, pollset; frame waits on win32 and dos (table off there).
5. **The NES samples its pad at the frame's end, before the wait.** ([#1460](https://github.com/scarletnx/xspe/issues/1460)) Proposal: wire HOSTISA_INPUT_PLACE /
   HOSTISA_INPUT_WAY into hid.c (with the input paths' solver), or move the sample to the frame's start.
6. **The resolute conversion proof** ([#1461](https://github.com/scarletnx/xspe/issues/1461)) needs a ctil form that emits a call sequence from a table. Proposal:
   that form first, then DOS port I/O (VBE, the retrace, the 8042, the gameport).
7. **Declared, not measured:** ([#1462](https://github.com/scarletnx/xspe/issues/1462)) i915 raw, Adreno, Mali, Metal, DOS VBE, Android, the sdl3 and none windows,
   every input back end (estimates except SDL's 6 us).

## Input paths

[docs/hid.md](../hid.md), section "Paths".

1. **The per-key clock stamp on dos** ([#1463](https://github.com/scarletnx/xspe/issues/1463)) (hid_clock_ns: 64-bit divisions and an INT 80h) is about 65% of today's
   keyboard event cost on the i486. Proposal: stamp in PIT ticks, convert only when a stamp is read.
2. **The :ops prices are measured on a FreeBSD/i386 build** ([#1464](https://github.com/scarletnx/xspe/issues/1464)) of the path code (tools/hidgen/i486ops), not inside
   the DOS loader; 86Box confirms the ranking. Proposal: keep it, and rerun i486ops after a path changes.
3. **Direct paths for pads from raw HID or evdev reports.** ([#1465](https://github.com/scarletnx/xspe/issues/1465)) No back end delivers a raw pad stream today.
   Proposal: wait until one delivers raw reports as a :stream row.
4. **Q35's XSPE_I386_MODELS also sets the host's -march,** ([#1466](https://github.com/scarletnx/xspe/issues/1466)) so a q35 DOS build makes an i486 guest. Proposal:
   split the host's -march from the guest's CPU models.
5. **The NES keys from the keyboard** ([#1467](https://github.com/scarletnx/xspe/issues/1467)) (L=A, K=B, Backspace=Select, Enter=Start, arrows) come from the
   keyboard-as-pad solver. Proposal: keep it; change keys in hidkeys if wanted.
6. **Guests still on the shim:** ([#1468](https://github.com/scarletnx/xspe/issues/1468)) listed in docs/hid.md; port each as it is touched.

## Media

[docs/media.md](../media.md).

1. **ATRAC3 and ATRAC3plus through the media state.** ([#1469](https://github.com/scarletnx/xspe/issues/1469)) libavcodec needs the stream's channel count and sample
   rate, and `host-media-open-config` does not pass them, so these two codecs cannot open yet. Add them with their
   first HLE user (the PS3's cellAdec).
2. **JPEG on i915 MFX.** ([#1470](https://github.com/scarletnx/xspe/issues/1470)) H.264 is done (`XSPE_MEDIA_HOST=i915`, docs/media.md "The i915 MFX back end"); JPEG
   is the same back end's next codec: `MFX_JPEG_PIC_STATE`, a `MFX_QM_STATE` a DQT table,
   `MFX_JPEG_HUFF_TABLE_STATE` (the DHT description then keeps its counts and values), a `MFD_JPEG_BSD_OBJECT` a
   scan, the planar output of the JPEG's sampling. With the GPU rules (render node only, a timeout on each run,
   the kernel log checked after each run).
3. **H.264's decoding process is hand-written C** ([#1471](https://github.com/scarletnx/xspe/issues/1471)) in medmfx.c (picture order counts, reference lists, reference
   marking, output order, the scaling-list fallback rules). Only the syntax and the command fields are derived.
   This goes against "codecs are never hand-written". Proposal: describe the process as data beside the syntax
   (H.264 clause 8.2) and derive it; keep medmfx.c's version as the oracle until then.
4. **The tiled output:** ([#1472](https://github.com/scarletnx/xspe/issues/1472)) the engine writes Y-tiled NV12 and the CPU detiles it (about 200 us a 720p picture).
   Proposal: the presenter imports the tiled surface (same GPU), the detile kept for read-back only.
5. **A drain call:** ([#1473](https://github.com/scarletnx/xspe/issues/1473)) the media state has none, so held pictures are given at end of stream only in the tests
   (`medmfx_flush`). Proposal: `host-media-flush` in src/lib/media.lisp for both back ends.
6. **The submit lists every buffer of the stream** ([#1474](https://github.com/scarletnx/xspe/issues/1474)) (about 186 us at 720p, split not measured). Proposal: list only
   the picture's references and its own buffers, and measure.
7. **Long or short slice format:** ([#1475](https://github.com/scarletnx/xspe/issues/1475)) long is used (the driver gives the header's fields); anv uses short on gen 12.
   Proposal: keep long.
8. **Where MFX's prices live:** ([#1476](https://github.com/scarletnx/xspe/issues/1476)) src/hostisa/media/i915.lisp as the back end's steps; the ioctl layouts stay in
   kmd.lisp. Proposal: accept, or move the submit/wait blocking data into src/isa/i915.
9. **Untested:** ([#1477](https://github.com/scarletnx/xspe/issues/1477)) long-term references and MMCO operations (x264 does not make them).

## Android

[docs/android.md](../android.md).

1. **Runs on a device.** `tools/android/apk.sh` (`cde4eba8e`) now packs a non-rooted kit library into an APK.
   Remaining: device runs of full kits (rooted headless via `adb push`/`adb shell`, and APK runs with the raw
   Adreno presenter: [#574](https://github.com/scarletnx/xspe/issues/574), [#1022](https://github.com/scarletnx/xspe/issues/1022)).
2. **XSPE_ANDROID_CPU.** ([#1478](https://github.com/scarletnx/xspe/issues/1478)) Set `-mcpu` when the target phone is known.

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

## Open GitHub issues

- [#110](https://github.com/scarletnx/xspe/issues/110) — Dynamic generic target: the CPU and GPU cost models picked at run time (`cmake/costauto.cmake`, `cmake/hostcpu.cmake`, `cmake/hostgpu.cmake`)
- [#117](https://github.com/scarletnx/xspe/issues/117) — Formal holes: every defhost the descriptions call (`src/isa/vk/host.lisp:47`, `src/core/console.lisp`, `src/core/console.lisp:6`)
- [#247](https://github.com/scarletnx/xspe/issues/247) — cost: CPU models declare their clock in MHz, not a 1000 MHz assumption (`src/core/cost`, `src/isa/x86/cost`)
- [#256](https://github.com/scarletnx/xspe/issues/256) — run: every machine's window title names the game's ID after the first hyphen
- [#257](https://github.com/scarletnx/xspe/issues/257) — run: video out at the best mode by default, and each machine's native modes when asked (`src/run`)
- [#293](https://github.com/scarletnx/xspe/issues/293) — run: the control mode stops pumping window events while it waits for a command
- [#467](https://github.com/scarletnx/xspe/issues/467) — platform/macos: native Apple Silicon (arm64) and macOS host support (`tests/rec`)
- [#468](https://github.com/scarletnx/xspe/issues/468) — tests/rec, cmake: gate x86-64 JIT execution tests by host architecture and support non-x86 hosts (`tests/rec`, `tests/rec/tests.cmake`, `tests/isa/x86/tests.cmake`)
- [#522](https://github.com/scarletnx/xspe/issues/522) — platform/web, gpu/wgpu: WebAssembly (WASM) host/guest target and native WebGPU/WGSL backend (`src/present/raster.lisp`, `src/present/detile.lisp`, `src/rec/`)
- [#524](https://github.com/scarletnx/xspe/issues/524) — docs, refs: pin WebAssembly, WebGPU, WGSL specifications and reference projects (`docs/refs.md`, `docs/design.md`, `tools/ci/check-docs.py`)
- [#530](https://github.com/scarletnx/xspe/issues/530) — resolute/web, resolute/wgpu, cmake: WebAssembly platform resolute (XSPE_PLATFORM=web) and shared webgpu.h resolute (`cmake/dosplat.cmake`, `tools/ctil/resolute/sdl3/`)
- [#534](https://github.com/scarletnx/xspe/issues/534) — test, ci, skills: multi-level WASM and WebGPU validation harness and agent skills (`docs/design.md`, `docs/run.md`, `docs/tests.md`)
- [#554](https://github.com/scarletnx/xspe/issues/554) — tests/rec: the rec tests cannot run in an IA-32 host build (their lists load the x86-64 pairs) (`tests/rec`)
- [#760](https://github.com/scarletnx/xspe/issues/760) — Bare metal: boot a recompiled program with no OS under it (`tools/dosload`, `tools/ctil/resolute/dos/dosrt.c`, `tools/ctil/resolute/dos/vdpci.c`)
- [#1005](https://github.com/scarletnx/xspe/issues/1005) — tests/lib: hid_latency_sdl3 sees 1000 of 2000 changes late with SDL 3.4.18 (`tests/lib`)
- [#1253](https://github.com/scarletnx/xspe/issues/1253) — isa: Cyber 18 host tiles (`docs/todo/isa.md:64`)
- [#1314](https://github.com/scarletnx/xspe/issues/1314) — gpu: ETC has no native host-sampling plan (`docs/todo/gpu.md:94`, `src/core/etc.lisp`, `src/isa/vk/format.lisp`)
- [#1318](https://github.com/scarletnx/xspe/issues/1318) — host: The real CRTC's latch (`docs/todo/host.md:12`)
- [#1319](https://github.com/scarletnx/xspe/issues/1319) — host: Who reports the CRTC's kind (`docs/todo/host.md:14`)
- [#1321](https://github.com/scarletnx/xspe/issues/1321) — host: io_uring in the kit (`docs/todo/host.md:18`, `tests/hostisa/waitlinux.c`)
- [#1322](https://github.com/scarletnx/xspe/issues/1322) — host: The NES samples its pad at the frame's end, before the wait (`docs/todo/host.md:21`)
- [#1323](https://github.com/scarletnx/xspe/issues/1323) — host: The resolute conversion proof (`docs/todo/host.md:23`)
- [#1324](https://github.com/scarletnx/xspe/issues/1324) — host: Declared, not measured (`docs/todo/host.md:25`)
- [#1325](https://github.com/scarletnx/xspe/issues/1325) — host: The per-key clock stamp on dos (`docs/todo/host.md:32`)
- [#1326](https://github.com/scarletnx/xspe/issues/1326) — host: The :ops prices are measured on a FreeBSD/i386 build (`docs/todo/host.md:34`, `tools/hidgen/i486ops`)
- [#1327](https://github.com/scarletnx/xspe/issues/1327) — host: Direct paths for pads from raw HID or evdev reports (`docs/todo/host.md:36`)
- [#1328](https://github.com/scarletnx/xspe/issues/1328) — host: Q35's XSPE_I386_MODELS also sets the host's -march, (`docs/todo/host.md:38`)
- [#1329](https://github.com/scarletnx/xspe/issues/1329) — host: The NES keys from the keyboard (`docs/todo/host.md:40`)
- [#1330](https://github.com/scarletnx/xspe/issues/1330) — host: Guests still on the shim (`docs/todo/host.md:42`, `docs/hid.md`)
- [#1331](https://github.com/scarletnx/xspe/issues/1331) — host: ATRAC3 and ATRAC3plus through the media state (`docs/todo/host.md:48`)
- [#1333](https://github.com/scarletnx/xspe/issues/1333) — host: H.264's decoding process is hand-written C (`docs/todo/host.md:56`)
- [#1334](https://github.com/scarletnx/xspe/issues/1334) — host: The tiled output (`docs/todo/host.md:60`)
- [#1335](https://github.com/scarletnx/xspe/issues/1335) — host: A drain call (`docs/todo/host.md:62`, `src/lib/media.lisp`)
- [#1336](https://github.com/scarletnx/xspe/issues/1336) — host: The submit lists every buffer of the stream (`docs/todo/host.md:64`)
- [#1337](https://github.com/scarletnx/xspe/issues/1337) — host: Long or short slice format (`docs/todo/host.md:66`)
- [#1338](https://github.com/scarletnx/xspe/issues/1338) — host: Where MFX's prices live (`docs/todo/host.md:68`, `src/hostisa/media/i915.lisp`, `src/isa/i915`)
- [#1339](https://github.com/scarletnx/xspe/issues/1339) — host: Untested (`docs/todo/host.md:70`)
- [#1340](https://github.com/scarletnx/xspe/issues/1340) — host: XSPE_ANDROID_CPU (`docs/todo/host.md:79`)
- [#1391](https://github.com/scarletnx/xspe/issues/1391) — isa: Cyber 18 host tiles (`docs/todo/isa.md:64`)
- [#1452](https://github.com/scarletnx/xspe/issues/1452) — gpu: ETC has no native host-sampling plan (`docs/todo/gpu.md:94`, `src/core/etc.lisp`, `src/isa/vk/format.lisp`)
- [#1456](https://github.com/scarletnx/xspe/issues/1456) — host: The real CRTC's latch (`docs/todo/host.md:12`)
- [#1457](https://github.com/scarletnx/xspe/issues/1457) — host: Who reports the CRTC's kind (`docs/todo/host.md:14`)
- [#1459](https://github.com/scarletnx/xspe/issues/1459) — host: io_uring in the kit (`docs/todo/host.md:18`, `tests/hostisa/waitlinux.c`)
- [#1460](https://github.com/scarletnx/xspe/issues/1460) — host: The NES samples its pad at the frame's end, before the wait (`docs/todo/host.md:21`)
- [#1461](https://github.com/scarletnx/xspe/issues/1461) — host: The resolute conversion proof (`docs/todo/host.md:23`)
- [#1462](https://github.com/scarletnx/xspe/issues/1462) — host: Declared, not measured (`docs/todo/host.md:25`)
- [#1463](https://github.com/scarletnx/xspe/issues/1463) — host: The per-key clock stamp on dos (`docs/todo/host.md:32`)
- [#1464](https://github.com/scarletnx/xspe/issues/1464) — host: The :ops prices are measured on a FreeBSD/i386 build (`docs/todo/host.md:34`, `tools/hidgen/i486ops`)
- [#1465](https://github.com/scarletnx/xspe/issues/1465) — host: Direct paths for pads from raw HID or evdev reports (`docs/todo/host.md:36`)
- [#1466](https://github.com/scarletnx/xspe/issues/1466) — host: Q35's XSPE_I386_MODELS also sets the host's -march, (`docs/todo/host.md:38`)
- [#1467](https://github.com/scarletnx/xspe/issues/1467) — host: The NES keys from the keyboard (`docs/todo/host.md:40`)
- [#1468](https://github.com/scarletnx/xspe/issues/1468) — host: Guests still on the shim (`docs/todo/host.md:42`, `docs/hid.md`)
- [#1469](https://github.com/scarletnx/xspe/issues/1469) — host: ATRAC3 and ATRAC3plus through the media state (`docs/todo/host.md:48`)
- [#1471](https://github.com/scarletnx/xspe/issues/1471) — host: H.264's decoding process is hand-written C (`docs/todo/host.md:56`)
- [#1472](https://github.com/scarletnx/xspe/issues/1472) — host: The tiled output (`docs/todo/host.md:60`)
- [#1473](https://github.com/scarletnx/xspe/issues/1473) — host: A drain call (`docs/todo/host.md:62`, `src/lib/media.lisp`)
- [#1474](https://github.com/scarletnx/xspe/issues/1474) — host: The submit lists every buffer of the stream (`docs/todo/host.md:64`)
- [#1475](https://github.com/scarletnx/xspe/issues/1475) — host: Long or short slice format (`docs/todo/host.md:66`)
- [#1476](https://github.com/scarletnx/xspe/issues/1476) — host: Where MFX's prices live (`docs/todo/host.md:68`, `src/hostisa/media/i915.lisp`, `src/isa/i915`)
- [#1477](https://github.com/scarletnx/xspe/issues/1477) — host: Untested (`docs/todo/host.md:70`)
- [#1478](https://github.com/scarletnx/xspe/issues/1478) — host: XSPE_ANDROID_CPU (`docs/todo/host.md:79`)
