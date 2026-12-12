# Extended and classic BPF

`ISA.BPF` has two models with separate decoders, register files and
executors. They share the definitions of integer arithmetic, comparisons
and network-order packet loads. Neither requires an instruction selection
pair. The PC counts 64-bit slots. The low byte contains the opcode.

## Instruction sources

With `XSPE_REGEN=ON`, build `bpf-regen` to write `gen/opcodes.lisp`.
The test `bpf_regen` compares the generated table with the committed file.

- `ebpf` uses the 165 distinct V1 through V4 forms in GNU binutils 2.44
  [BINUTILS]. The generator reads the header constants, shifts, table
  masks and instruction terms. The two historical XADD spellings share
  encodings with atomic add. The XBPF debugger breakpoint is excluded.
  The little-endian effects follow [RFC9669]. The table also includes
  binutils forms such as the register call and legacy packet loads.
- `cbpf` uses the 49 standard instruction combinations from [PCAP105].
  The generator reads opcode values from the header and case labels
  from the filter. Platform-specific ancillary data is outside this model.

## Assembly and execution

The assembler takes the model, generated instruction identifier and
keyword fields. The disassembler returns the corresponding Lisp form
and the next slot index. For example, in the `ISA.BPF` package,

```lisp
(bpf-assemble 'ebpf 'addr :dst 1 :src 2)
(bpf-assemble 'cbpf 'jmp-jeq-k :k 2048 :jt 1 :jf 2)
(bpf-disassemble 'ebpf #(#x210f))
```

Assembly returns a list of slots. A wide load takes a 64-bit `:imm` or
two halves in `:imm` and `:high`. Raw fields in disassembly are unsigned.
Use `bpf-insn-cost-units` with the model and name for a generic CPU price.

Copy the slots to the frame's code vector, set its size, and run
`ebpf-run` or `cbpf-run` with an instruction budget. Each returns the
number executed. Zero exception status means the budget expired.
The named exits are in `state.lisp`. A classic packet rejection returns
zero. Set the captured length and wire length separately.

The reference frames hold 8192 slots and 65536 captured bytes. Extended
BPF uses the core little-endian wide space. Reserve it with
`(host-wmem-reserve 39)` before memory access. The embedding supplies
the initial stack pointer in R10. Local calls save R6 through R10 and
the return slot, with 64 frames of 512 stack bytes each. Atomics use
`rmw-mem`. The embedding resolves helper IDs, BTF IDs, maps and platform
variables on named exits. Code addresses count slots. These runners
assume verified programs and do not include a kernel or a verifier.

## Tests

`bpf_enc` checks all round trips and six encodings from LLVM 23.1.6.
`bpf_cost` prices all forms. `bpf_sem` exercises arithmetic, memory,
calls, branches and packet input. `lower_bpf` runs three programs in C.
