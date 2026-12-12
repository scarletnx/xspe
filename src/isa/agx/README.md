# src/isa/agx: Apple's GPUs (AGX)

The GPU of the Apple M1 and later, as the Asahi Linux driver shows it: the shader ISA, the command structures
of the firmware's queues, and the DRM uAPI of the kernel's driver. One package, `ISA.AGX`. A guest (a program's
DRM calls answered by a model of the device) and a raw host (a build's GPU, `XSPE_GPU=agx`).

**UNVERIFIED**: no part was run on Apple hardware. Each fact is from the source ([MESAAGX], [APPLEGPU] in
`docs/refs.md`). The loop below checks the guest against Mesa's own driver and compiler, not against the GPU.

## Files

| File | What it is |
| --- | --- |
| `package.lisp` | the package |
| `model/<name>.lisp` | a GPU (`XSPE_AGX_MODEL`, `g13g` by default): what `DRM_IOCTL_ASAHI_GET_PARAMS` gives |
| `gen/isa.lisp` | the ISA's encodings, from Mesa's `src/asahi/isa/AGX2.xml` (`tools/agxgen`) |
| `gen/cmds.lisp` | the command structures, from Mesa's `src/asahi/genxml/cmdbuf.xml` (`tools/agxgen`) |
| `defagx.lisp` | the forms of `gen/isa.lisp`, the decoder (`agx-decode-index`) and the encoder (`agx-word`) |
| `defcmd.lisp` | the forms of `gen/cmds.lisp`, a field's reader (`agx-cmd-field`) and the packer (`agx-cmd-pack`) |
| `kmd.lisp` | the uAPI's structs, request numbers and constants, over core's `defkmd-struct` |
| `vm.lisp` | the guest's memory: the host's buffers (host functions) and the GPU's VMs over them |
| `exec.lisp` | the shader ISA as a guest: a SIMD group of 32 threads, each instruction's meaning (`defagxsem`) |
| `cdm.lisp` | the compute data master: the control stream, a launch's USC words, its threads |
| `dev.lisp` | the device: each Asahi request answered as the kernel's driver answers it |
| `drm.lisp` | the raw host (`XSPE_GPU=agx`): open, VM, queue, buffers, a compute submit and its wait, over core's `host-dev-*` |
| `devref.lisp` | evaluated only (tests): core's reference kernel is the guest, so `drm.lisp` runs on it |

## The generated tables

`tools/agxgen` reads the two XML files of the fork and writes `gen/`. Mesa's rules of `isa.py` apply: an
instruction is 2 to 12 bytes; its length bit (15 by default) picks the long form; a negative bit of an operand
counts from the end of the longest form. The decoder masks the word to the form's length and tries the most
specific instruction first. An element or attribute that agxgen does not know stops it, with its name.

To regenerate: configure with `-DXSPE_REGEN=ON -DXSPE_AGX_MESA_SRC=<checkout>`, then build `agx-regen`. The
test `agx_regen` compares a fresh run with the committed files.

## The guest

A program's DRM requests reach `agx-dev-ioctl` (`dev.lisp`). A submit runs each compute command's control
stream to its end before it returns (`cdm.lisp`), so each sync is signalled when the program waits. The
threads run in SIMD groups of 32, one group at a time, all threads of a group in step (`exec.lisp`).

What the guest refuses, by code and count (the first refusal is kept with its code and argument, the group
stops):

- an instruction with no meaning (all 136 of the ISA's instructions now have meanings; `(agx-insns-not-described)`
  is empty);
- iadd's and imadd's saturation, a load's or store's format past f16 (the conversions), the short form of
  a load or store, a special register that a compute launch does not give;
- a threadgroup barrier with more than one SIMD group in the threadgroup (the groups run one after the
  other);
- an indirect launch, a render command (the VDM), a bind of one page again and again.

The bodies of the meanings are applegpu's pseudocode ([APPLEGPU]) where Mesa gives only the encoding. An
alias (`shl`, `shr`) runs the meaning of its base instruction on the base's operands.

## The loop through Mesa

Mesa is a test dependency only. Its source is not in git and the build does not fetch it. Give a checkout of
the fork at `XSPE_AGX_MESA_COMMIT` (`XSPE_AGX_MESA_SRC`) and its meson build (`XSPE_AGX_MESA_BUILD`). Without
them, the tests that need them skip with a message. The build that the tests were made with:

```
meson setup <build> <src> -Dbuildtype=debugoptimized -Dvulkan-drivers=asahi -Dgallium-drivers= \
  -Dtools=drm-shim,asahi -Dplatforms= -Dglx=disabled -Degl=disabled -Dopengl=false -Dgles1=disabled \
  -Dgles2=disabled -Dgbm=disabled -Dllvm=enabled -Dmesa-clc=enabled -Dvalgrind=disabled \
  -Dlibunwind=disabled -Dzstd=enabled -Dvideo-codecs= -Dbuild-tests=false
```

The test library `tests/isa/agx/agxshim.c` is a drm-shim driver (Mesa's `src/drm-shim`, linked, not
copied): drm-shim takes the program's open of `/dev/dri/renderD128` and its requests in the process
(`LD_PRELOAD`), and each Asahi request goes to the guest, lowered by ctil with the resolute `agxshim.h`.
The program is `tests/isa/agx/vkfill.c` (`vkfill.comp`), ours. The test runs it in a user and mount
namespace (`unshare -r -m`) with a tmpfs on `/dev/dri`, so that no real node can be opened, and skips
when it cannot.

## The raw host

`drm.lisp` drives the asahi driver with no Mesa and no Vulkan, as `src/isa/i915/drm.lisp` drives Intel's: it
finds the render node whose driver is `asahi`, checks the GPU's generation and variant against the model,
makes a VM, a queue (its `usc_exec_base` at 4 GiB) and a syncobj, allocates buffers (mapped, bound at 16 MiB
slots above the USC base), submits one compute command and waits one second on its syncobj. The control
stream and the USC words are the caller's (`agx-cmd-pack`), the code is `agx-word`'s.

What is there, and what is not (UNVERIFIED: no run on Apple hardware):

- The steps lower to C with the unix resolute. They are tested only on the guest (`agx_host`).
- `XSPE_GPU=agx` is declared (`src/files.cmake`) and refused at configure: no presenter draws through these
  steps, and grv has no AGX lowerer (no host layer of AGX tiles in `src/isel`), so no machine's program
  becomes AGX code. A kit's program on this host is a test program of ours, assembled from the description.

## Tests

`tests/isa/agx`: `agx_tables` (the decoder on the words that Mesa's compiler wrote for `vkfill.comp`, the
encoder back to the same words, the command structures), `agx_kmd_layout` (every size, offset, request number
and constant of `kmd.lisp` against the fork's `asahi_drm.h`, with the C compiler), `agx_exec` (Mesa's
compile of `vkfill.comp` run by the evaluated guest from a control stream of our own, every word checked),
`agx_sem` (concrete execution tests covering conversions, floating-point ALU and transcendentals, quad
derivatives, floating-point control flow, calls and traps, subgroup operations, atomics, local/stack/spill
memory, barriers, doorbell, vertex/fragment/tilebuffer/interpolation and texture/image operations across all
136 instructions), `agx_mesa_vkfill_64` and `agx_mesa_vkfill_1024` (the loop through Mesa: every word agrees,
the guest refuses nothing, and the hash is the one of `agx_exec`), `agx_host` (the same work as our own
program, assembled by `agx-word`, put in buffers and dispatched by `drm.lisp`'s steps on the guest: the hashes
are the ones of the loop through Mesa).
