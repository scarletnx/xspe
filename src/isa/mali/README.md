# src/isa/mali: Arm Mali GPUs (Bifrost v7, Valhall v9 to v14)

Package `ISA.MALI`. Arm's Mali GPUs, described below their API: the descriptors (textures, samplers,
buffers, render targets), the job headers of the job-manager frontend, the command stream instructions
of the CSF frontend (v10 on), and the Valhall and Bifrost shader ISAs' encodings and operations. The goal is the same as for
src/isa/adreno and src/isa/i915: a GPU host that writes the GPU's own words and hands them to the kernel's
driver (kbase, the driver Arm ships with Android and most ARM boards) with no Mesa in between.

## The models

`XSPE_MALI_MODEL` selects one (default `g615`). The ids and sizes are from Mesa's `pan_model.c`
([MESAPAN]); the kbase product ids, which mask the architecture minor and the revision, from [MALISX2].

| Model | GPU | :arch | :frontend | kbase product | Shader ISA |
|---|---|---|---|---|---|
| `g615` | Mali-G615 | 11 | :csf | B003 | Valhall (described) |
| `g57` | Mali-G57 | 9 | :jm | 9001 | Valhall (described) |
| `g52` | Mali-G52 | 7 | :jm | 7002 | Bifrost (described) |

## Generating the tables

Nothing here is typed from a manual. `tools/maligen` (C99, built only with `-DXSPE_REGEN=ON`, target
`mali-regen`) reads three descriptions from Mesa's 26.3.1 tarball and writes `gen/`:

- `gen/genxml.lisp`: panfrost's genxml (`common.xml`, `v4.xml` to `v14.xml`), each enum, struct and
  aggregate once, with the architectures it has that form on (`:archs`). maligen refuses an element or an
  attribute it does not know, a struct whose fields leave the size, a type it cannot name.
- `gen/valhall.lisp`: Arm's own XML of the Valhall ISA (`kraid/isa-v9-v14.xml`, MIT): 627 instruction
  variants (107 of them aliases) and 219 enumerations, each with the architectures it is on (`:since`,
  `:until`). maligen checks that each instruction's fields and reserved bits cover the 64 bits exactly,
  that each exact value names a value of its enumeration on each architecture, and counts the
  instructions two of which share their fixed bits: none, on every architecture.
- `gen/bifrost.lisp`: Mesa's own XML of the Bifrost ISA (`bifrost/bifrost/ISA.xml`, Collabora, MIT;
  [MESABI]), read as Mesa's `bifrost_isa.py` reads it for its disassembler: 304 instructions (11 of them
  marked unused; the 61 pseudo ones, and pseudo sources, modifiers and immediates, left out), 388 states
  (an instruction with one of its encodings): 121 FMA, 267 ADD. A modifier's options are padded with
  "reserved" and given parse_modifiers' default; conditions are kept as data. maligen refuses an unknown
  element or attribute, a field or derived outside its word, an exact bit outside the mask, a `<copy>` of
  no modifier, an encoding whose first element is no condition, a name twice.
- `gen/formats.lisp`: `lib/pan_format.c`'s two format tables per architecture and the defines they read,
  and u_format.yaml's entries of the formats they name ([MESAPAN]; "Pixel formats" below). maligen
  refuses a preprocessor line other than `#if`/`#elif` on PAN_ARCH, `#else`, `#endif`, an entry of another
  macro, a Gallium format u_format.yaml lacks.

`defxml.lisp` reads the genxml as `gen_pack.py` packs it: `mali-pack` and `mali-unpack` (compile time,
named fields, enum names, the modifiers shr/minus/align/log2, padded, int, ulod/slod as their raw 8.8
fixed-point number since ctil has no ratios), and `mali-word` / `mali-field` for run-time words.
`defva.lisp` reads the Valhall tables; `valhall.lisp` makes the run-time decoder (core `decode-tree`:
`va-decode` returns the instruction's index or -1), `va-say-op`, and the `va-encode` macro.

## The Bifrost ISA: defbi.lisp, bifrost.lisp

A Bifrost shader is clauses; a clause holds 1 to 8 tuples, and a tuple one FMA instruction (a 23-bit word)
and one ADD instruction (20 bits) with a 35-bit register block that names the registers their 3-bit source
fields read through (ports 0 to 2, the FAU, the other unit's last result). `defbi.lisp` gives meaning to the
generated table as Mesa's `gen_disasm.py` and `bi_packer.c.py` do:

- **Decoding is ordered.** A word is the first state of its unit, by mask from the largest number down
  (equal masks in the file's order), whose exact bits it has and none of whose deriveds holds a reserved
  value. `bi-states` numbers the states in that order. Words several states take exist: the order decides.
- **Deriveds.** A modifier without bits of its own, and one an encoding's test names, is given by the
  deriveds: each derived field holds the index of the first of its conditions that holds. The decoder
  inverts that by trying every combination of the named modifiers' values (`bi-lut`). Some conditions
  compare the two source fields ("ordering"), so a modifier can be told by the order of the sources.
- **Aliases encode only.** A condition under `:alias` is the encoder's choice: IADD.u32 without saturation
  is written as IADD.s32's word, and Mesa's disassembler names it so.
- **Swaps.** The encoder may exchange two sources (with their numbered modifiers) and rewrite a modifier
  (CSEL's `lt` becomes `gt` with the sources exchanged) before it picks the state.

Compile time: `bi-decode-ct`, `bi-fields-ct`, `bi-encode-ct` and `bi-disasm-ct` (Mesa's text for a word).
Run time (`bifrost.lisp`, on a Bifrost model): `bi-decode-fma` and `bi-decode-add` (a decision tree that
keeps Mesa's order: shared bits are a CASE, and where candidates share none, the first one's next bit
splits the rest, those without the bit going both ways), `bi-say-fma` / `bi-say-add`, the `bi-encode` macro
(constant modifiers, run-time sources; a state chosen by "ordering" becomes a run-time choice) and
`bi-mod` (a modifier's option, through the derived table when it has no bits).

The clause, after `bifrost.h`, `bi_pack.c` and `disassemble.c` ([MESABI]), at compile time: `bi-tuple-ct`
(the 78-bit tuple: register block, FMA at 35, ADD at 58), `bi-header-ct` / `bi-regs-ct` (the 45-bit header's
and the register block's fields), `bi-pack-format-ct` (one 128-bit clause word after one of the 14 formats of
`*bi-clause-formats*`), `bi-pack-clause-ct` (the formats a tuple count takes, the embedded constant, the
constant words after them) and `bi-unpack-clause-ct` (dump_clause's reading). The clause packer is
compile-time only for now: the code a Mali host's back end would run is not written yet.

## Pixel formats: defformats.lisp, formats.lisp

maligen reads Mesa's `lib/pan_format.c` the way the C compiler sees it once per architecture (v5 to v14,
`lib/meson.build`; v4 takes v5's): every `#if PAN_ARCH` is evaluated, and each entry of
`pan_pipe_format` and `pan_blendable_formats` is written as its macro and arguments (`FMT`, `FMTC`,
`FMT_YUV`, `BFMT`, `BFMT2`, `BFMT_SRGB`, `BFMT_FLOAT`) with the architectures it is on, with the
defines those macros read (`MALI_BLEND_*`, `MALI_*_SWIZZLE`, `FLAGS_*`, `PAN_BIND_*`, `MALI_SRGB_*`,
pan_format.h's `MALI_V6_*` and RGB_COMPONENT_ORDER aliases), and u_format.yaml's entry (little-endian)
of every Gallium format the tables name: `gen/formats.lisp`. formats.lisp expands the macros over
genxml's enums:

- a pixel format is `order | Format<<12 | sRGB<<20`; the order is four `Channel` values at 3-bit steps
  on v6 and before, an `RGB Component Order` from v7 (R001 and RG01 are RGB1, GBAR ARGB, GBA1 1RGB,
  ABG1 1BGR). `FMTC` packs the texture-feature format before v9, the interchange one from v9 (the
  plane descriptor names the compression). `FMT_YUV` (v7 on) is `YUV Swizzle | swap<<3 | Cr siting<<9 |
  Format<<12`.
- a blendable format is (internal, writeback, PU, AU): `Color Buffer Internal Format`, `Color Format`
  (`Float Color Format` for BFMT_FLOAT), and the tile buffer's pixel formats `(Format<<12) | order`,
  with bit 20 for sRGB; 0 0 on v5.

Each Gallium format of the model's `pan_pipe_format` is a host texel format (`src/core/texfmt.lisp`)
`MALI-<pipe>`, code `#x1C000` + its place in gen/formats.lisp, its words from u_format.yaml's channels
(an array format one word per channel, else 32-bit words, fields most significant first), the
compressed ones codecs named as vk/format.lisp names Vulkan's classes, usage from the bind flags.
Left out, with why (`mali-formats-not-described`): 3D ASTC blocks (texfmt's blocks are 2D), HDR ASTC
(the core's ASTC codecs are LDR), the four 16.16 fixed-point formats, and the subsampled and planar YUV
layouts.

`(mali-pixel-format "R8G8B8A8_UNORM")` and `(mali-format-code "R8G8B8A8_UNORM")` are constants;
`mali-pixel-formats-ct` and `mali-blendable-formats-ct` give a whole table on any architecture.

## The ALU: alu.lisp

What the arithmetic, logic, compare, select and conversion instructions compute, on Valhall and Bifrost
alike. An instruction is named as Mesa's compiler names it in its IR (bi_opcodes: `FADD.f32`, `FMA.v2f16`,
`LSHIFT_OR.i32`, `F32_TO_S32` ...), the layer both ISAs share; `defmalisem` writes its value once in the core's
vocabulary (the IEEE primitives on bit patterns), and `*mali-alu-encodings*` says which word it is on each
ISA: Valhall's instruction in Arm's XML (Mesa's IMUL.i32 is Arm's IMUL.u32, the arithmetic RSHIFT_OR Arm's
ARSHIFT_OR, FADD.f32 to a half from v11 Arm's alias F32_TO_F16), Bifrost's FMA (`*`) and ADD (`+`)
instructions, and the modifiers Bifrost's word lacks (FMIN.v2f16 and FMAX.v2f16 have no clamp there).
`mali-alu-check` holds the table against the model's generated tables: every name on its ISA, every
modifier a semantics reads a field of the word. The three ALU tests list the 235 definitions and their
encodings on each model. A definition can cover several words. Some definitions
cover only a subset of the modifiers, for example CLZ with the mask clear.

The `:bits` form of `defmalisem` takes the lane type, shift or rotation, Boolean
operation and optional Bifrost words. The forms use Mesa source order. For a
combined operation the sources are the value, the Boolean operand and the shift
amount. ARSHIFT keeps its unused middle slot. A 64-bit operand is a joined
register pair. Packed operations number lanes from the low bits. By default,
halfword shifts take bytes 0 and 2 as counts, and byte shifts take bytes 0
through 3 ([MESAPAN], [MESABI]). An immediate is the final source word.
The rotation and shift count masks beyond the lane width are unverified on
hardware. The instruction tables describe the encodings, not the results of
all possible inputs.

A source is read through its modifiers by its kind: a float's abs and neg (abs first), widen h0/h1 (that
half as an f16 made a float, exact) or a v2f16 lane's swizzle (h00 h10 h01 h11); an integer's not and widen
(sign- or zero-extended by the type); a shift amount's byte (lanes). An instruction's modifiers are Mesa's
IR ones: round (none is nearest even, rtp, rtn, rtz), clamp (0..inf, -1..1, 0..1), cmpf, result_type (i1,
f1, m1), saturate, mux, not_result, a half destination (rounded once to f16: the sum taken in f64 and rounded
to f16, innocuous by [FIGUEROA95]). A v2 instruction computes its two lanes from the same body. Modifiers
are constants when the form is made: build time picks the code, run time runs only the arithmetic.

The flush-to-zero mode is the shader's (genxml's "Flush to zero mode", Bifrost's clause header's
flush_to_zero): PanVK programs preserve, DX11 (32 bits flushed) and always (`shader_ftz_mode`); Mesa leaves
Bifrost's clause header at preserve. From v11 FROUND reads its operand unflushed (`bi_emit_alu` writes a FLUSH
before it).

Facts from Mesa ([MESABI]): which NIR operation becomes which instruction (`bi_emit_alu`), fneg, fabs, fsat,
fsat_signed and fclamp_pos as `FADD x, -0` with the modifier (`bi_lower_opt_instruction_helper`), fmul as
`FMA x, y, -0`, ffma as FMA (fused, as NIR's ffma), the compares as m1 results (`*_pan`), Valhall's `_OR`
compares with a zero third source and a MUX as a CSEL (`va_lower_isel`), FMIN/FMAX's sem left at
nan_suppress (NIR's fmin and fmax: a NaN gives the other), the conversions to an integer toward zero.
*Unverified*, written as NIR folds and waiting for a device:

* which NaN a NaN result is (the kit's quiet NaN here);
* what a mode flushes (operands read as a zero of their sign, results written as one; the clamp after the
  flush); abrupt (3), which Mesa never sets, is `(undefined w)`;
* a float converted outside an integer's range, a NaN, a negative value to an unsigned integer: poison to
  NIR, `(undefined 32)` here;
* the third source of FCMP_OR and ICMP_OR ORed as a boolean (Mesa writes only zero), the muxes other than
  int_zero, the widen of integer sources (no operation of the subset uses them);
* `bi_negzero()` read by a v2f16 instruction: the map reads its high half in both lanes (-0), which fneg of
  +0 at 16 bits needs.

**The judge is NIR's constant folding**, the harness adreno's ALU has: `tests/isa/nirfold.c` folds the 58
operations of `tests/isa/mali/nirops.txt` with Mesa's own libnir in each mode, `tests/isa/alujudge.lisp`
computes each through the ways `tests/isa/mali/alumap.lisp` says Mesa writes it on the model
(`mali_alujudge_<model>_<mode>`, REGEN mode with `XSPE_MESA_NIR_BUILD`): 84839 folds, every pair of a fixed
set of edge values (denormals, NaNs, infinities, the integers' ends) and random ones.

| | G615 (v11) | G57 (v9) | G52 (Bifrost) |
|---|---|---|---|
| preserve subnormals | 86852 values, none disagree | 86852, none disagree | 84839, none disagree |
| DX11 (32 bits flushed) | 86852, none disagree | 86852, none disagree | (Mesa sets no flush on Bifrost) |
| always | 86852, none disagree | 86852, none disagree | |

On Valhall 2013 of the values are bcsel_pan's second way (a MUX as a CSEL); 1611 to 1675 are a NaN where NIR
has one, 309 to 316 poison where the semantics say `(undefined 32)`. Four wrong semantics tried against it (an
unfused FMA, a clamp whose NaN is not 0, DX11 flushing nothing, uadd_sat at 16 bits in the signed range) were
each caught (26, 10, 825 and 421 values).

## Reference shader operations

The generated tables have 723 distinct names across all architectures,
including aliases and Bifrost unit prefixes. The reference takes resolved
operands, as the ALU does. It does not decode a shader binary or schedule
clauses. The tests load one model at a time but can exercise the operations
of any table revision. Use the model's decoder to check availability.

`(defmalisem name :shader (s ...) ...)` describes an operation on one
invocation. `mali-step` takes this state, the name and the source values.
It returns the destination bits. Use `mali-read` and `mali-write` for a
range of 32-bit registers, with the low word first. For example, this
sequence reads a word, adds one and stores the result at a new address.

```lisp
(let ((s (make-mali-shader)))
  (mali-step s "STORE.i32" 0 41)
  (mali-write s 2 1 (mali-step s "LOAD.i32" 0))
  (mali-step s "STORE.i32" 4 (mali-step s "IADD.u32" (mali-read s 2 1) 1))
  (mali-step s "LOAD.i32" 4))
```

- `shader.lisp` shares the ALU forms with default modifiers. It counts
  one logical instruction per step. Relative offsets start at the next
  PC. The caller resolves Bifrost clause targets and takes snapshots of
  the two subgroup inputs before issue. The active mask controls lane
  reads. WMASK uses the participation mask. Job messages go to an event
  list. Invocations that share a `mali-barrier` wait until the last
  arrival. The caller can check `mali-ready-p` before issue.
- `math.lisp` adds packed conditions, comparisons of successive words,
  shifts of register pairs, cube face selection and special functions.
  The table functions use mathematical approximations [BIFNOTES],
  [MESABI]. For example, FRCP_APPROX takes the reciprocal of a reduced
  mantissa. FRCP takes the reciprocal of the full operand.
- `message.lisp` uses a shared little-endian byte image. Bind segment
  bases for shared and private storage and resources for uniforms and
  other buffers. Pass an effective byte address to LOAD and STORE.
  Checked messages take a base, offset and byte limit. An out-of-range
  read gives zero and a write leaves the image intact. ATOM_C describes
  the request which ATOM_CX consumes [MESABI]. Issue atomics in lane order.
- `texture.lisp` takes one component at a time. A binding gives the base,
  byte length, pixel stride, row pitch and format (raw word, f32, f16 or
  unorm8). LEA returns the address and format as two values. Varying rows
  hold the three vertices. Supply the two barycentric weights after
  perspective correction. Sampling uses normalised coordinates and clamps
  to the edge. Successive slots hold mip levels or cube faces. Gradients
  are lengths in texels. BLEND uses source alpha. ATEST can clear coverage
  without terminating the invocation.

This is an evaluated reference. It does not model timing, physical table
contents, all descriptor layouts or all modifiers. The following details
are **unverified** on hardware. The XML gives fields without a complete
description of their results. The reference uses a row-major matrix tile,
a logical return stack, a per-step clock and serial atomic prefixes.
The low-bit branch predicate, carry and borrow modes, paired shifts,
FPCLASS mask, power token, product slices, vector normalisation assists,
reciprocal cube-root factors and special-function rounding are provisional.
A name count cannot establish those results.

## Command streams and job chains: cs.lisp

On a CSF model (v10 on) a queue's ring holds 64-bit instructions, genxml's "CS ..." structs. The opcode is
bits 56..63; an opcode's struct is the one whose Opcode field defaults to it, and when several share an
opcode (v11's LOGIC_OP32: AND32, XOR32, MOVE_REG32 ...) an enum field's default tells them apart.
`mali-cs` writes a word (constants packed at compile time), `mali-cs-decode` names it at run time,
`mali-cs-read` reads its fields at compile time. On v11 all 51 structs decode back.

On a job-manager model the GPU follows a chain of job headers ("Job Header": Type, Index, two
dependencies, Next). `mali-jm-header` packs one; `mali-jm-chain` follows Next through a memory image.

## The kernel's driver: kmd.lisp and the mali resolute

`kmd.lisp` describes kbase, Arm's Mali kernel driver (`/dev/mali0`, the driver of Android phones and most
ARM boards), as [MALISX2] drives it: its ioctl structs (`defkmd-struct`, core's layer), its numbers
(Linux's: kbase runs on Linux only), and the steps `kb-open`, `kb-handshake`, `kb-setup`, `kb-alloc`,
`kb-queue`, `kb-put-word`, `kb-publish`, `kb-submit-jm`, `kb-wait`, `kb-close`. Each number and struct
size is checked against the reference's own asserts (20 numbers, 26 sizes).

The argument block is core's (`host-dev-arg-*`, the unix resolute). `tools/ctil/resolute/mali` adds what
kbase takes beyond it: `host-mali-open` (non-blocking, and a char device or refused), `host-mali-ioctl`
(its value kept), maps with a protection, 64-bit map access, a barrier (`dsb sy` on arm64) and the read of
an event record with a timeout. It is POSIX: on this FreeBSD host the open answers ENOENT, and the lowered
test `lower_mali_kmd` shows that refusal.

### Why its loading differs from Adreno's (msm DRM, KGSL)

On an Adreno, the kernel's driver is a node that gives buffers by handle and takes work by ioctl: msm's
GEM_NEW and SUBMIT, KGSL's GPUMEM_ALLOC and the command submission ioctl. Each step is one ioctl with
its struct; an mmap is only a way to see a buffer. kbase differs in these ways, so its steps are not
Adreno's:

- **A handshake before all else.** The first ioctl must be VERSION_CHECK and the second SET_FLAGS, which
  makes the context; the kernel refuses anything else before them (EPERM or EINVAL). There are two
  families with different numbers: the CSF one (ioctl 52, UK 1.x) and the job-manager one (ioctl 0,
  UK 11.x). The steps try CSF and then JM, and the minor version chooses struct forms (GROUP_CREATE's
  40 or 112 bytes, MEM_JIT_INIT with or without phys_pages, the atom's size).
- **mmap makes things, not only shows them.** A SAME_VA allocation answers a cookie; the mmap at the
  cookie makes the mapping, and the GPU address is the CPU address mmap gives. Fixed offsets are pages
  with a role: the JM tracking page (handle 3, PROT_NONE), the CSF user register page (handle 47,
  read-only), a queue's three user I/O pages (the offset CS_QUEUE_BIND answers).
- **The JIT zone must exist first.** MEM_JIT_INIT makes the CUSTOM_VA zone that the tiler heap needs.
- **Work is not an ioctl on CSF.** User space writes the ring, then INSERT in the input page, and rings
  the doorbell page itself; CS_QUEUE_KICK is only for a queue the firmware does not run yet. Barriers
  order these writes. On JM, JOB_SUBMIT takes atoms that point at job chains in GPU memory.
- **Completion is read().** Events come from read() on the fd (64-byte CSF notifications, 24-byte JM
  events), not from a fence ioctl.

### The second path: panthor and panfrost (drm.lisp), as PanVK loads

PanVK (Mesa's Vulkan driver for Mali) does not open kbase. It uses the upstream DRM drivers on a render
node: panthor for CSF GPUs, panfrost for job-manager ones. `drm.lisp` takes the same path, with the
structs and numbers of Mesa's `panthor_drm.h` and `panfrost_drm.h` in `kmd.lisp`:

- **Driver by name.** The steps scan `/dev/dri/renderD128` to `renderD191` and ask each node's driver
  for its name (DRM_IOCTL_VERSION), as i915/xe does. The model's frontend decides which name is taken.
- **GPU id from a query.** panthor gives DEV_QUERY GPU_INFO, with the arch major in bits 28..31 of
  gpu_id. panfrost gives GET_PARAM GPU_PROD_ID, which is kbase's product id.
- **Memory is GEM.** A buffer is a handle. On panthor, user space picks the GPU address and binds the
  buffer into its own VM (VM_CREATE, VM_BIND). On panfrost, the kernel answers the address
  (CREATE_BO). The CPU map is at an offset an ioctl gives, not at a cookie.
- **Work is an ioctl on both.** On panthor, GROUP_SUBMIT names a CS stream in GPU memory; the kernel
  writes the call to it on the group's ring and rings the doorbell. User space has no ring and no
  doorbell. On panfrost, SUBMIT names a job chain and every buffer it uses.
- **Completion is a DRM syncobj** (SYNCOBJ_WAIT), not read().

Neither driver exists on FreeBSD. `lower_mali_kmd` therefore also shows this path's refusal: the host's
render nodes belong to another driver. `mali_kmd_layout` (REGEN) checks every struct, number and constant
against Mesa's headers with the compiler.

## Not described, and why

- Midgard (v4, v5). The genxml has its descriptors; its shader ISA is not taken.
- A genxml default written as a name of Mesa's C (`MALI_LOCAL_STORAGE_NO_WORKGROUP_MEM`): `mali-pack`
  refuses it unless the field is given.

## Errata

| # | What | Where |
|---|---|---|
| M-1 | Mesa's assembler case `08 69 80 00 18 00 00 32` (`ATOM1_RETURN.i32`) has sr_count 0; Arm's XML fixes ATOM1_RETURN's sr_count to `count1`, so no v9 instruction has the word. | tests/golden/mali_mesa_g57.out |
| M-2 | Mesa's older ISA.xml and Arm's XML name four instructions apart: SHADDX/SHADD, FMA_RSCALE_LEFT/FMA_RSCALE, BRANCHZ/BRANCH, BRANCHZI/JUMP (same encodings). | tests/isa/mali/mesa.lisp `*renamed*` |
| M-4 | bifrost.h's comment on BI_CLAUSE_SUBWORD_Z says 1 begins constants; bi_pack_clause sets Z when no constant word follows, and dump_clause stops there. The code is taken. | src/isa/mali/bifrost.lisp |
| M-5 | gen_disasm.py's invert_lut asserts `param not in backwards`, a number in a list of tuples: it never fires. Two combinations on one derived index: the later stays, as in Mesa. | src/isa/mali/defbi.lisp `bi-lut` |
| M-3 | assembler-cases.txt is v9's: on v11, 46 of its words (conversions such as S8_TO_F32, FROUND.v2f16, IADD_IMM.v4i8, v9 and v10 only in Arm's XML) decode to nothing. Expected. | tests/golden/mali_mesa_g615.out |

## Tests (`tests/isa/mali`)

Only `ctest -R mali`.

- `mali_tables_{g615,g57,g52}`: form counts per architecture, CS instructions (CSF) or a job header
  (JM) and a sampler packed and read back.
- `mali_valhall_{g615,g57}`: every instruction encoded 16 times with random fields and decoded back;
  20000 random words against a plain search; `FADD.f32 r0, r1, r2` and `MOV.i32 r1, r2` encoded with the
  macro as Mesa's words.
- `mali_cs_{g615,g57,g52}`: every CS struct (16 random words each) decoded and read back, a short
  stream; on the job-manager models a three-job chain followed.
- `mali_kmd_{g615,g57}`: kbase's numbers and sizes against [MALISX2]'s asserts; both paths' steps on the
  reference kernels: none, the model's frontend (kbase: a queue and a published word, or an atom and
  its event; DRM: a buffer, a submit and its syncobj), the other frontend (refused).
- `lower_mali_kmd`: both paths lowered with the mali resolute on this host: the refusal of `/dev/mali0`,
  and no render node of panthor or panfrost.
- `mali_kmd_layout` (REGEN): panthor's, panfrost's and drm.h's structs, numbers and constants against
  Mesa's headers, compiled and run.
- `mali_bifrost_g52`: Mesa's own disassembler's text (gen_disasm.py with disassemble.c, built by
  `tools/maligen/oracle/bifrost-oracle.sh` into `bifrost-mesa.lisp`) for 3912 FMA and ADD words: all the
  same; the run-time decoders against the ordered search on 43912 words; every state's words read and
  written again (3025 the same, 39 written as the word of an `:alias`, as Mesa's packer writes them);
  test-packing.cpp's sync bytes, upper bits and tuple bits; test-pack-formats.cpp's eight clauses packed and
  read back; clauses of 1 to 8 tuples with constants packed and read back; the encoder macro with
  run-time sources and `bi-mod`.
- `mali_formats_{g615,g57,g52}`: pan_format.c's tables expanded here, for every architecture Mesa
  compiles (v6, v7, v9 to v14), against Mesa's own compiled tables (`formats-mesa.lisp`, made by
  `tools/maligen/oracle/formats-oracle.sh`): every pixel format, bind and blendable entry the same, none
  missing on either side; the model's texel formats (242 to 244, 56 codecs) and the 58 left out by
  reason.
- `mali_alu_{g615,g57,g52}`: every ALU semantics with the model's words for it, `mali-alu-check` (no
  problem), and 61 values arithmetic fixes in each mode the model runs (modifiers, clamps, result types,
  shift amounts, the flush, `(undefined 32)`), every way Mesa writes an operation giving the same.
  Another 61 fixed cases check packed arithmetic, shifts, rotations, logic,
  conversions, swizzles, immediate operands, dot products, float decomposition and register pairs.
- `mali_shader_{g615,g57,g52}` checks the generated names and exercises
  control flow, subgroup inputs, matrix products, arithmetic, buffer bounds,
  atomics, texture samples, interpolation and fragment coverage.
- `mali_alujudge_{g615,g57}_{preserve,dx11,always}`, `mali_alujudge_g52_preserve` (REGEN with
  `XSPE_MESA_NIR_BUILD`): the semantics against NIR's constant folding.
- `mali_refuse_isa_{g52,g57}`: the other shader ISA refused (Valhall's on the G52, Bifrost's on the G57).
- REGEN only: `mali_regen` (gen/ against a fresh maligen run) and `mali_mesa_{g57,g615}` (Mesa's
  assembler cases: 245 of 246 agree on v9).
