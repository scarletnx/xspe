# src/isa/spirv: SPIR-V encodings and semantics

Package `ISA.SPIRV`. SPIR-V is the GPU host's shader ISA (`XSPE_GPU=vk`):
SPU code becomes SPIR-V compute work. SPIR-V is never emulated here. Its
description lets ctil find, for each SPU operation, the cheapest SPIR-V
operations with the same meaning ([docs/isel.md](../../../docs/isel.md)). The
same grammar also drives the run-time encoder that writes modules.

| File | Role |
|---|---|
| `gen/kinds.lisp`, `gen/insts.lisp`, `gen/glsl450.lisp` | Generated from SPIRV-Headers by `tools/isagen/spirv.lisp`: every operand kind and enumerant, every instruction, GLSL.std.450 |
| `grammar.lisp` | Compile-time tables for the generated forms, plus `spv-opcode` and `spv-enum` |
| `sem.lisp` | `defspv`, the value model, instantiation, and the forms for open behaviour |
| `int.lisp` | Integer arithmetic, bits, comparisons, bools, select, integer conversions |
| `flt.lisp` | Float arithmetic, comparisons and conversions, under Vulkan's float environment |
| `comp.lisp` | Composite and vector operations, `OpBitcast` |
| `mem.lisp` | Pointers as byte offsets in their storage class, `OpVariable`, `OpAccessChain`, `OpLoad`, `OpStore`, the integer `OpAtomic*`, `OpControlBarrier` (one invocation's view) |
| `ext450.lisp` | GLSL.std.450: `FindUMsb`, `SAbs`, `FClamp`, `Fma`, rounding, ... |
| `math.lisp` | Saturating integer conversions, float classification, `OpQuantizeToF16`, BF16/TF32/INTEL integer helpers, matrix/dot products and integer dot products |
| `glsl.lisp` | Remaining GLSL.std.450 functions: transcendentals, geometry, packing/unpacking, `Modf`/`Frexp`/`Ldexp`, `Determinant`/`MatrixInverse`, interpolation |
| `env.lisp` | Reference state (`*spv-state*`) and memory, pointer, access-chain, masked/predicated load-store, float atomic and barrier reference semantics |
| `module.lisp` | Module declarations, types, constants, specialisation constants, decorations, functions, control flow and geometry/interlock/clock reference semantics |
| `group.lisp` | Group and non-uniform subgroup votes, reductions, scans, ballots, shuffles, rotations, async copies and quad derivatives |
| `image.lisp` | Image read/write, fetch, sampling, gather, sparse residency, queries, attachment reads, handle conversions and QCOM/AMD/NV image extensions |
| `device.lisp` | OpenCL kernel pipes, queues, user events, NDRange queries, Altera task sequences, Arm graphs/tensors, NV tensor layouts/views, AMDX node payloads and mesh outputs |
| `coop.lisp` | Cooperative matrices and vectors (`KHR`/`NV`/`EXT`/`QCOM`), subgroup matrix multiply-accumulate and Intel subgroup 1D/2D block I/O |
| `ray.lisp` | Ray queries (`KHR`), ray tracing, hit objects (`NV`/`EXT`), thread reordering and micro-triangle/sphere/LSS queries |
| `vendor.lisp` | Vendor extensions: `OpBitcastExtractEXT`, `OpBitwiseFunctionINTEL`, `OpBFloat16MulAddQCOM`, Altera/Intel arbitrary-precision floats and fixed-point math, Valve mixed-precision dot products |
| `avc.lisp` | `SPV_INTEL_device_side_avc_motion_estimation` MCE/IME/FME/BME/REF/SIC payloads, stream-in/stream-out and candidate search |
| `emit.lisp` | The run-time module builder and encoder |
| `opt.lisp` | Post-emission SPIR-V word-stream pass (`spv-opt-values`) [SCARLETNX]: intra-block `Private`/`Function` store-to-load forwarding + 32-bit known-bits folding, `OpBitFieldInsert`, and integer `UMin`/`SMin`/`UMax`/`SMax` across emitted `spvxl` instruction boundaries (a joint where per-instruction `isel` cover cannot see inter-instruction `Private` stores/loads) |
| `cost/<vendor>/<family>/<chip>.lisp` (`nvidia/pascal/gp108`, `nvidia/pascal/gp107`, `nvidia/turing/sm75`, `nvidia/ampere/ga104`, `nvidia/ada/ad102`, `amd/gcn5/raven`, `amd/gcn5/renoir`, `amd/rdna2/vangogh`, `amd/rdna2/navi22`, `arm/valhall/g715`, `apple/apple10/m5`), `cost/generic.lisp` | The GT 1030, GTX 1050, RTX 3060 Ti, RTX 4090, two Vega 8 (Picasso, Barcelo), Steam Deck, RX 6700 XT, Mali-G715 and Apple M5 cost models, each named by its chip, and ucas's estimate for Turing (`sm75`), transliterated from ucas (its prelude; the RTX 4090 and Apple M5 fitted blocks) by `tools/costgen`, and the generic model, their median per class; the build loads `XSPE_COST_GPU` (default `auto`: the build GPU's, else `generic`) |
| `cost.lisp` | `spv-op-cost`: ucas's class of each operation (from its `spirv.c`) and price ([docs/cost.md](../../../docs/cost.md)) |

## Grammar (generated)

```lisp
(spv-kind "StorageClass" :value-enum
  ("UniformConstant" 0 :version "1.0") ...)
(spv-inst "OpIAdd" 128 "Arithmetic"
  (("IdResultType") ("IdResult") ("IdRef" "Operand 1") ("IdRef" "Operand 2")) :version "1.0")
(spv-ext-inst "GLSL.std.450" "FindUMsb" 75 (("IdRef" "Value")))
```

Each call registers its entry at compile time and expands to nothing at
run time. Names are the grammar's own and are looked up without case:
`(spv-opcode OpIAdd)` gives 128, `(spv-enum StorageClass StorageBuffer)`
gives 12, `(spv-enum ImageOperands Bias Lod)` gives 3, and
`(spv-enum Dim "1D")` gives 0. Aliases are accepted. Do not edit `gen/`.
Instead, configure with `-DXSPE_REGEN=ON` and build `spirv_gen`. The
`spirv_gen_fresh` test checks that the committed files match a fresh run.

## Values

Every SPIR-V value is its bit pattern, stored as an integer:

* An integer or float component of width w is an `(unsigned-byte w)`.
  Floats are IEEE bits.
* A bool is a `u1`, with 1 meaning true.
* A composite (vector, struct or array) is its constituents concatenated,
  with **constituent 0 most significant**: the core's big-endian lane view
  (docs/norm.md, topic 5). A `v4i32` is therefore a `v128` whose
  `(lane-be 32 v i)` is component i, and componentwise operations on it are
  core `vmap`s.

Signedness belongs to the operation, never to the type. So `(:int 32)`
covers both `OpTypeInt 32 0` and `OpTypeInt 32 1`.

Type designators: `(:int w)`, `(:float w)`, `(:bool)`, `(:vec n T)`,
`(:struct T...)` and `(:array n T)`. Shorthands are `i32`, `u8`, `f64`,
`bool`, `v4i32`, `v2f64` and `v3bool`.

## Semantics: `defspv`

```lisp
(defspv OpIAdd (a b)
  (:int (w) (wrap w (+ a b))))

(defspv OpShiftLeftLogical (base shift)
  "The result is undefined if Shift >= the bit width of Base's components."
  (:int (w) (if (>= shift w) (undefined w) (wrap w (ash base shift)))))

(defspv OpIAddCarry (a b)                      ; struct result: one form per member
  (:int (w) (spv-members (wrap w (+ a b)) (carry-out w a b))))

(defspv OpFAdd (a b) (:float (w) (fop w (a b) (fadd (ffmt w) :rne a b))))

(defspv (glsl FindUMsb) (value)
  (:int (w) :require (= w 32) (if (= value 0) (ones w) (- (1- w) (clz w value)))))
```

* The parameters name the grammar's operands after the result type and
  id, in order. A `*` operand is written `&rest`. `defspv` checks them
  against the grammar.
* **Componentwise clauses** `(:int ...)`, `(:float ...)` and `(:bool ...)`
  are chosen by the first operand's component class. Each one is a template
  over its parameters `(w rw n)`: the operand component width, the result
  component width and the component count. The body sees one component of
  each operand. A scalar operand next to vector ones (the Offset and Count
  of `OpBitField*`) is the same for every lane. `:require` states which
  types are valid.
* **`(:expand (rt ts lits) body...)`** is compile-time code. Given the
  result type, the operand types and the literal operands, it returns the
  form. Composites, `OpSelect`, `OpBitcast`, matrix/dot products and
  `OpBFloat16MulAddQCOM` use it.
* **`(:reference body...)`** is an evaluated reference handler invoked through
  `spv-reference` (and wrapped by `spv-sem-lambda` when instantiated). It
  receives `rt`, `ts`, and all operands in grammar order, keeping opaque
  objects and environment-dependent instructions out of the scalar tile
  language.
* Float bodies are written with the kit's IEEE primitives on the
  components' bits ([docs/float.md](../../../docs/float.md): `fadd`,
  `fround-int`, `flt`, `fnan-p` ...); `(ffmt w)` in a template is the format
  keyword of width w (`:f32`). `(fop w (vars) expr options...)` is a float
  operation under the float environment (see below). Its options are
  `:result :bool`/`:int` (a 1/0 or an integer instead of float bits),
  `:rw`, `:ulp tenths`, `:inexact` and `:guard (test result)`.
  `(fnonfinite w x)` is an infinity or NaN made on purpose (undefined in the
  `:fast` environment).

Instantiation gives the canonical tree that the matcher sees:

```lisp
(spv-sem-lambda 'OpIAdd 'v4i32)
;; => (lambda (a b) (declare ...) (vmap 32 (lambda (a b) (wrap 32 (+ a b))) a b))
(spv-sem-lambda 'OpFAdd 'f32 :fenv '(:denorm :preserve :nan :preserve))
;; => (lambda (a b) (declare ...) (fadd :f32 :rne a b))
(spv-eval (OpVectorShuffle v4i32 :ops (v4i32 v2i32) :lits (5 0 4 3)) x y)
(define-spv-fn iadd-v4 (OpIAdd v4i32))
```

`:ops` gives the value operand types (the default is the result type for
each), `:lits` the literal operands, and `:fenv` the float environment.

### What SPIR-V leaves open

These stay as calls in the tree. The reference evaluator (ECL, `ctil
--eval`) picks one allowed outcome; the two undefined forms are core's
(docs/norm.md, topic 6) and record which in core's `*undefined*`.

| Form | Meaning | Reference |
|---|---|---|
| `(undefined w)` | any w-bit value ("the result is undefined") | 0, sets 1 |
| `(undefined-behavior)` | undefined behaviour ("behavior is undefined") | 0, sets 2 |
| `(spv-either x y)` | either value | x |
| `(spv-ulp w tenths x)` | within tenths/10 ULP of x | x |
| `(spv-inexact w x)` | precision inherited from other operations | x |

### The float environment

`:fenv` is `(:denorm D :nan N)`. Rounding is always to nearest even.

* `:denorm :any` is the Vulkan default: any denormal input or result may
  be flushed. `:flush` corresponds to `DenormFlushToZero` and `:preserve`
  to `DenormPreserve`.
* `:nan :fast` is the Vulkan default: an operation on or producing an
  infinity or NaN gives an undefined value, and the sign of zero is
  either. `:preserve` corresponds to `SignedZeroInfNanPreserve`.

Rounding is to nearest even (`:rne`). Exact operations (the primitive
itself) are `OpFAdd`, `OpFSub`, `OpFMul`, comparisons, conversions,
`FAbs`, `FMin`/`FMax`/`FClamp` and `NMin`/`NMax`/`NClamp` (GLSL's
definitions with the primitive's `<`, not IEEE minimum/maximum), `Floor`,
`Ceil`, `Trunc`, `RoundEven` (`fround-int`), and `Round` (either tie rule).
`OpFDiv` is within 2.5 ULP (x / 0 exact), `InverseSqrt` within 2 ULP:
`spv-ulp` around the primitive formula. `OpFRem`, `OpFMod`, `Fma`
(fused or not), `FMix`, `Fract` and `Sqrt` are inherited, and the
transcendental functions (`Exp2`, `Log2`, `Sin`, `Cos`, `Pow`) bounded by
[VKSPEC]: `spv-inexact` around the formula. A NaN result is the
primitives' default NaN (Vulkan leaves the payload open). The
transcendentals use `fexp2` `flog2` `fsin` `fcos` `fpow`, local helpers in
src/core/shade.lisp until float.lisp has IEEE 754-2019's recommended
operations.

## Reference operations

All 958 grammar forms (`877` core and extension instructions in `gen/insts.lisp`
plus `81` `GLSL.std.450` instructions in `gen/glsl450.lisp`) carry `defspv`
semantics. Instructions whose meaning is purely value-level stay as
componentwise or `:expand` clauses for `isel`; instructions that operate on
module declarations, control flow, opaque objects, peer lanes or device hooks
use `:reference` clauses evaluated against `*spv-state*` (`env.lisp`).

Bind a fresh hash table to `*spv-state*` per invocation and supply any external
data or callbacks via `spv-bind` (keys such as `:peers`, `:width`, `:lane`,
`:active`, `:extent`, `:levels`, `(:function :traverse)`, `(:function :predictions)`).
Side effects that have no direct return value (fences, prefetches, mesh
dispatches, thread reorders, emitted primitives) append records to `:events`.

This is an evaluated single-invocation reference on synthetic state; it is not
a GPU driver or a multi-invocation memory-model checker. The following profile
choices and extension details are **provisional** or **unverified** on vendor
hardware:

* **Opaque objects and handles:** pipes, queues, user events, named barriers,
  acceleration structures, ray queries, hit objects, tensor layouts/views and
  AVC payloads are represented as property lists or handle IDs in `*spv-state*`.
* **Group and derivative operations:** peer invocation values come from a
  caller-supplied `:peers` snapshot under `:width`, `:lane` and `:active`.
* **Image sampling:** uses normalised nearest sampling, clamp-to-edge
  addressing and less-than depth comparison against caller-supplied texels,
  extents and implicit LODs.
* **Callbacks:** ray traversal (`:traverse`, `:closest`, `:any-hit`), callable
  and hit shaders, inline assembly (`OpAsmCallINTEL`) and AVC candidate
  predictions (`:predictions`) call hooks bound under `(:function ...)`.
* **Cooperative matrices:** a single invocation owns the full column-major
  matrix in the reference profile (`layout 0` is row-major in memory).
* **Removed and vendor-specific operations:** `GLSL.std.450` `IMix` (removed in
  bug 15452) is provisionally read as Boolean component selection;
  `OpAtomicCompareExchangeWeak` takes the permitted non-spurious outcome;
  Altera/Intel arbitrary-precision floats are evaluated via `binary64`
  (`2 <= e <= 11`, `1 <= m <= 52`); vendor extensions (`INTEL`, `ALTERA`, `NV`,
  `EXT`, `QCOM`, `ARM`, `AMDX`, `VALVE`) are checked on synthetic data rather
  than vendor hardware.

## Encoder: `emit.lisp`

```lisp
(let ((m (make-spv-module)) (out (make-spv-words)))
  (spv-op m OpCapability 'Shader)
  (let* ((u32 (spv-op m OpTypeInt :new 32 0))
         (var (spv-op-in m :types OpVariable ptr :new 'StorageBuffer)))
    (spv-op m OpDecorate var 'Binding 0)               ; an enumerant and its parameter
    (spv-op m OpEntryPoint 'GLCompute main "main" gid)) ; a literal string
  (spv-finish m out #x00010300))                        ; -> the word count
```

`spv-op` encodes the instruction at expansion time from the grammar and
checks the number and kind of its operands. `'Name` is an enumerant, and
its parameters follow it. A literal string is turned into words.
`(:u64 x)` writes two words. `:new` allocates the result id and
`spv-op` returns it.

Each instruction goes to its section of the module layout: capabilities,
extensions, imports, memory model, entry points, execution modes, debug,
annotations, types/constants/globals, and code. Each section is a
fixed-size `(simple-array u32 (N))`, so instructions can be written in any
order. `spv-op-in` names the section explicitly. You must use it for
`OpVariable` and `OpUndef`. `spv-open` / `spv-put` / `spv-close` write an
instruction whose length is only known at run time. A full section sets
`spvm-overflow`, and `spv-finish` then returns 0.

## Tests (`tests/isa/spirv`)

| Test | What |
|---|---|
| `spirv_grammar` | opcodes, enumerants, aliases, operands |
| `spirv_sem` | sample values and canonical trees |
| `spirv_reference` | reference checks covering `math`, `glsl`, `module`, `group`, `image`, `env`, `device`, `coop`, `ray`, `vendor` and `avc` (`tests/isa/spirv/ref.lisp`) |
| `spirv_semall` | every componentwise semantics on many types and environments, with vector lanes checked against scalar instances |
| `spirv_module` | a compute module's words |
| `spirv_module_val` | the module ctil writes, compared byte for byte with `tests/golden/spirv_module_val.spv` (and ECL's under `XSPE_ECL_ORACLE`), then checked with `spirv-val --target-env vulkan1.1` |
| `spirv_<part>_regen` | `gen/` against a fresh run of `tools/isagen/spirv.lisp` (`-DXSPE_REGEN=ON`) |

## TODO

* `f16` componentwise tile lowering (an `f16` to `f32` rounding helper is
  needed in the scalar tile matcher) and `RoundingModeRTZ`.
* Multi-invocation memory model: scopes, memory semantics and non-packed
  storage layouts beyond the single-invocation reference in `mem.lisp` and
  `env.lisp`.
