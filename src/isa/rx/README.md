# src/isa/rx: the Renesas RX family

Package `ISA.RX`. One declarative description of the Renesas RX 32-bit CISC microcontroller architecture
(`rxv1`, `rxv2`, and `rxv3`) [RXV1] [RXV2] [RXV3]. Each CPU generation is a `defmodel` (`model/<name>.lisp`)
and its own ISA on the single `rx` state. The build loads the models of `XSPE_RX_MODELS` (`rxv1`, `rxv2`,
and `rxv3` by default).

| Model | Core | Features |
| --- | --- | --- |
| `rxv1` | RXv1 | Base 32-bit CISC integer, bit, string/RMPA, single-precision IEEE 754 FPU, 64-bit DSP accumulator (`ACC`) |
| `rxv2` | RXv2 | `:rxv2`: adds `EXTB` control register (CR13) and second accumulator state (`ACC1`) |
| `rxv3` | RXv3 | `:rxv2 :rxv3`: adds double-precision FPU state (`DR0-DR15`, `DPSW`) |

All 202 variable-length (1- to 4-byte opcode prefix) instruction encodings in `gen/opcodes.lisp` are generated
by `tools/isagen/rx.lisp` from QEMU's `target/rx/insns.decode` [QEMU-RX] (build with `-DXSPE_REGEN=ON` and run
`rx-regen`; the test `rx_regen` checks that `gen/opcodes.lisp` matches a fresh run byte for byte). Every
encoding has declarative semantics (202/202, 100%).

## Files

| File | Contents |
| --- | --- |
| `package.lisp`, `model.lisp`, `model/*.lisp` | Package exports, model family, `rxv1`, `rxv2`, and `rxv3` models |
| `state.lisp` | R0-R15 (R0 aliased with ISP/USP via `PSW.U`), PC/NPC, PSW, FPSW, control registers, DSP accumulators, byte-stream fetchers (`li` variable-length immediates, `dsp[Rs]` addressing), PSW condition evaluator |
| `defrx.lisp`, `gen/opcodes.lisp` | Generated encodings (`tools/isagen/rx.lisp`) and `defrx` macro instantiating per model |
| `alu.lisp` | Integer arithmetic (`add`/`adc`/`sub`/`sbb`/`cmp`), logical (`and`/`or`/`xor`/`tst`/`not`), multiply/divide (`mul`/`emul`/`emulu`/`div`/`divu`), shifts/rotates, `abs`/`neg`/`max`/`min`/`sat`/`satr`/`revl`/`revw`/`stz`/`stnz`, and DSP (`mulhi`/`mullo`/`machi`/`maclo`/`mvfachi`/`mvfacmi`/`mvtachi`/`mvtaclo`/`racw`) |
| `mem.lisp` | Signed/unsigned moves (`mov`/`movu`), stack (`push`/`pop`/`pushm`/`popm`/`pushc`/`popc`), `xchg`, `sccnd`, string ops (`smovf`/`smovb`/`smovu`/`sstr`/`scmpu`/`suntil`/`swhile`), and `rmpa` |
| `bit.lisp` | Bit manipulation (`bset`/`bclr`/`bnot`/`btst`/`bmcnd`) on registers and memory bytes |
| `flow.lisp` | PC-relative and register branches/calls (`bra`/`bcnd`/`bsr`/`jmp`/`jsr`) and returns (`rts`/`rtsd`/`rte`/`rtfi`) |
| `fpu.lisp` | IEEE 754 single-precision arithmetic (`fadd`/`fsub`/`fmul`/`fdiv`), `fcmp`, `ftoi`, `round`, and `itof` |
| `sys.lisp` | `nop`, `brk`, `int`, `wait`, `setpsw`/`clrpsw`, `mvfc`/`mvtc`, and `mvtipl` |
| `exec.lisp` | Guest role: per-model executor, prefix-free 32-bit left-aligned decoder, step, run, and start (`define-rx-cpu`) |
| `asm.lisp` | `rx-assemble`: variable-length byte-stream test assembler over `gen/opcodes.lisp` |
| `enc.lisp` | Host role: `rx-enc/NAME` prefix encoders and `rx-emit-bytes` |

## Use

`(<model>-start cpu pc sp)` resets the CPU at `pc` with stack pointer `sp` in `R0`/`ISP`. `(<model>-step cpu)`
fetches a 4-byte big-endian window at `pc`, decodes its 1- to 4-byte prefix, fetches any trailing displacements
or immediates while advancing `npc`, and commits `pc <- npc`. `(<model>-run cpu n)` runs up to `n` steps until
an exception is pending or `rx-stop` is non-zero.

## The boundary

This area describes the RX CPU core only: registers, instruction decoding and execution, PSW/FPSW, DSP
accumulators, and exception raising. Interrupt controllers, timers, flash/SRAM maps, and peripherals belong to
a machine (`src/sys/`).
