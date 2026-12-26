# WebAssembly

`ISA.WASM` describes WebAssembly's binary bytecode as a stack ISA, a guest (decode, validate, execute) and a host
(emit, price). It has three editions, and no guest and host pair is required to use it.

## What is generated

`tools/isagen/wasm.lisp` reads the SpecTec of the specification [WASM3] at the commit `cpmfile.json` pins, and the
table of the threads proposal [WASMTH]. With `-DXSPE_REGEN=ON` the target `wasm_gen` writes the two files, and the
tests `wasm_opcodes_regen` and `wasm_module_regen` compare them byte for byte.

| File | From | What a row holds |
|---|---|---|
| `gen/opcodes.lisp` | the binary and text grammars, the typing rules, the atomics' table | each instruction's bytes, immediates, constructor, what it pops and pushes with its premises, whether it may stand in a constant expression, and its edition (1.0, 2.0 and 3.0 are read each from its own text) |
| `gen/module.lisp` | the binary grammar | the sections and their order, the type bytes, the forms of limits, externs and segments |

The 499 core instructions and the 67 atomic ones have one row each. Nothing in the other files names an opcode, a
section number or an instruction's stack effect.

## The files

| File | |
|---|---|
| `model/` | the editions `mvp` (1.0), `wasm20` and `wasm30` (with threads): `-DXSPE_WASM_MODEL=`, default `wasm30`. An instruction that the edition lacks is illegal, invalid and not emitted |
| `state.lisp` | the state: an operand stack of 1024 slots of 128 bits, the locals, the instance's memories, tables, globals and heap |
| `binary.lisp` | LEB128 and the immediates, read from a list of bytes or from guest memory (`WASM-FETCH`), and an assembler for tests |
| `number.lisp`, `simd.lisp`, `memory.lisp`, `object.lisp`, `flow.lisp` | the semantics, one per constructor of the grammar, not per instruction; the floats are core's (`src/core/float.lisp`) |
| `exec.lisp` | a `DEFINSN` for each row, the decoder, the executor, `WASM-STEP` (one instruction from guest memory) and `WASM-RUN` (a reference runner of one expression, at compile time) |
| `valid.lisp` | the validator (below) |
| `emit.lisp` | a module written into guest memory by a kit, in the static subset |
| `cost.lisp`, `cost/` | prices (below) |

The module reader is `src/lib/wasmmod.lisp`. The store of instances and the runner that gives calls their frames are
`src/sys/wasm`.

## Values

- A number is kept in its slot with zeros above its width, and each instruction reads its operands at their types'
  widths. An `i64` slot read by an `i32` instruction is what `i32.wrap_i64` gives; only validation refuses it.
- An arithmetic NaN is the canonical one, and each relaxed instruction takes the first of the choices [WASM3] 4.3
  gives: the specification's deterministic profile.
- An atomic runs alone. There is no second agent, so a blocking wait gives a named exit.

## Validation

`WASM-VALIDATE` checks a module in guest memory against the generated typing with the algorithm of [WASM3] A.3 and
says why it refuses one: malformed, invalid, not supported, or no room for its tables. The store runs it
before it instantiates a module (`src/sys/wasm/README.md`). A type of the GC, exception
handling or typed function reference proposals is not supported yet: `+WV-UNSUPPORTED+`, never accepted unchecked.

Labels: the validator keeps the operand types and the open blocks in tables of its own, and the runner a stack of
blocks. The ISA's state has neither. In a valid module the depth at an instruction is known before it runs, so a
translator needs no label stack at run time.

## Costs

`WASM-INSN-COST` gives a price for each instruction. A module runs on an engine, so the measured models are engines:
`v8`, `spidermonkey`, `jsc` and `wasmtime` in `cost/`, measured by `tools/isameas` on an Apple M5. An instruction that
an engine's model lacks (memory, control, references) takes the price of core's `GENERIC-CPU` for its kind of
operation, and the test `wasm_cost` marks it with a star.

## Pairs

The tests `wasm_bidir_*` (`tests/isel/wasmpair.lisp`) cover the instructions on x86-64, AArch64 and PowerPC and theirs
on WebAssembly, and keep a plan only if it holds on samples and by SAT proof. The goldens name what has no plan. Known
gaps:

- Loads, stores and atomics, and all that touches the instance: the place of a memory's bytes is state that a
  recompiler has to give a home first.
- The plans compute on slots. An emitter that keeps 64-bit registers in `i64` locals has to put `i32.wrap_i64` before
  an `i32` operand and `i64.extend_i32_u` after a result, which a plan does not show.

## Limits

1024 slots, 256 locals and 256 globals, 8 memories, 8 tables of 1024 elements, a heap of 8192 slots that is never
collected. Declared subtypes are not resolved. Tags and exception tables are not run: a throw gives a named exit.

## Tests

`ctest -R wasm` in any build. The oracles run where their programs are found:

| Test | Against |
|---|---|
| `wasm_num`, `lower_wasm_num` | each numeric instruction on edge operands: evaluated and lowered alike, and in ECL with `-DXSPE_ECL_ORACLE=ON` |
| `wasm_engine_v8`, `_spidermonkey`, `_wasmtime` | the same instructions in the engines (`node`, `js`, `wasmtime`), in a module that `emit.lisp` writes |
| `wasm_spec`, `wasm_threads` | the W3C test suite through validator, store and runner (`wasm-tools`; `-DXSPE_WASM_SUITE=`, `-DXSPE_WASM_THREADS_SUITE=`) |
| `wasm_val_<edition>` | `wasm-tools` accepts a module of every instruction with the edition's features, refuses it with fewer, and names each as we do |
| `wasm_emit_<edition>` | every instruction emitted, a golden file |
| `wasm_cost`, `wasm_bidir_*` | golden files |
