# Android Dalvik bytecode

`ISA.DEX` describes DEX 039 instructions in 16-bit little-endian code
units [DEX039]. The PC and all branch offsets count code units. A
normalised word has 80 bits, with the first unit at the low end.

## Generation

`tools/isagen/dex.lisp` reads the pinned dexlib2 opcode enumeration
[DEXLIB2]. It excludes ODEX-only rows and joins the standard format
identifiers to the Android field diagrams. The generated file supplies
224 instructions in 27 formats and three data payload signatures.
The mnemonic components select shared core effects. No instruction
selection pair is required.

With `XSPE_REGEN=ON`, build `dex-regen` to rewrite the table and run
`ctest -R dex_regen` to compare it. Normal builds use the committed file.

## Executing a method

`dex-assemble` takes a name and keyword fields from the format diagram.
For example, `(dex-assemble "const/4" :a 3 :b -1)` gives the list
`(#xf312)`. `dex-read` reads a vector of code units and returns the
name, raw field plist, next position and word. The caller supplies
verified operands. Signed fields are extended by their instruction.

Place the method in `dex-code` and set `dex-limit` to its length.
`dex-run` takes a frame and a step budget. It returns the number of
instructions attempted. An exit leaves the PC on the instruction and
the next position in `dex-npc`. The exception table in `state.lisp`
names the exits. On return, `dex-result` holds the result bits.

## Scope

The model executes one verified method with up to 65536 code units
and 65536 register slots. Wide pairs can start at odd indices. The
single-thread heap has 16384 slots including headers. Monitor depth
assumes one owner. The heap does not reclaim objects.

An embedding supplies resolved field offsets, class sizes in slots
and acyclic superclass links (parent index plus one, zero for none).
The model uses these links for casts. Interface and array covariance
checks require an embedding. Invocation records argument words, pool
index and prototype, then exits. String, class, method handle and
method type constants request resolution. The embedding handles
class loading, method dispatch, exception handlers and thread scheduling.
There is no DEX file loader, verifier or Android machine change.

## Tests

`dex_enc` checks every instruction and independent field examples.
`dex_sem` runs synthetic methods including payloads and named exits.
`lower_dex` runs a loop and an overlapping wide move in generated C.
