<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/cy205: CDC Cyber 200 Model 205

`XSPE_MACHINE=cy205`: the Control Data Cyber 200 Model 205 (STAR-100 lineage) 64-bit scalar and
memory-to-memory vector supercomputer (`src/isa/cy200`, model `cy205`, `XSPE_CY200_BUS ON`),
256 × 64-bit register file (`R0` hardwired zero), bit-addressed 64-bit word memory with 4 KiB
virtual page tables, Station Processor Channel / console MMIO (virtual page 240, byte `0xF0000`),
monitor `EXJ` interface, and big-endian hex parcel/word loader. Runs in the interpreter; `lle` is
the only mode; no display.

    kit [options] IMAGE

`IMAGE` is a text hex image of whitespace-separated big-endian byte (`HH`), 32-bit parcel
(`HHHHHHHH`), or 64-bit word (`HHHHHHHHHHHHHHHH`) tokens, with optional `@HEXBYTE` virtual byte
origin directives and `#` / `;` comments.

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `cy200` (`cy205`, `XSPE_CY200_BUS ON`), `lle` mode, and binary entry |
| `files.cmake` | Load order for the machine's description |
| `package.lisp` | `:sys.cy205` package and exports |
| `io.lisp` | Station processor channel/console MMIO (page 240) and monitor `EXJ` dispatcher |
| `mem.lisp` | Bit-addressed 64-bit word memory and 256-entry 4 KiB virtual page table |
| `loader.lisp` | Big-endian hex parcel/word image loader (`@HEXBYTE` directives) |
| `loop.lisp` | Power-on reset, instruction step with `EXJ` dispatch, and `lib:run-until-frame-end` loop |
| `main.lisp` | CLI options, register/word dump, and executable kit entry |

## What is described

- **Bit-addressed 64-bit word memory & 4 KiB page table (`mem.lisp`):** 32,768 × 64-bit physical
  words (256 KiB active window, big-endian bit 0 = MSB of word 0) mapped through a 256-entry
  4 KiB virtual page table (`cy205-map-page`, `cy205-unmap-page`). Unmapped pages raise
  `+exc-page-fault+` with the faulting bit address latched in `faddr`; writes to read-only pages
  in job mode (`mon=0`) raise `+exc-prot-fault+`.
- **Memory-to-memory vector pipes (`src/isa/cy200/vec.lisp`):** 64-bit descriptor-driven
  `(length, base-bit-address)` vector arithmetic (`VADD`/`VSUB`/`VMUL`/`VFADD`/`VFSUB`/`VFMUL`),
  logical ops, bit-vector compare (`VCMP`), control-vector bit-masking (`+vg-mask+`,
  `+vg-mask-zero+`), gather (`VGATH`), scatter (`VSCAT`), sparse compress (`VCOMP`), and masked
  sum reduction (`VSUM`), preserving strict sequential element store order.
- **Station Processor Channel & Monitor `EXJ` (`io.lisp`):**
  - Virtual page 240 (`0xF0000` byte / `0x780000` bit): offset `0x00` = console TX/RX byte,
    `0x04` = status (TX ready / RX available), `0x08` = station channel ID (`0x02050018`).
  - `EXJ` monitor codes: `1` (`putc` from `R1`), `2` (`puts` from bit address `R1`), `3` (`getc`
    into `R1`), `4` (clean job halt).

## Options

The options of every machine are in
[docs/run.md](../../../docs/run.md#options-of-every-machine). This page has
the machine's own.

<!-- modes -->
Modes: `lle` (the only one: programs run directly on the modelled Cyber 205 scalar/vector
processor, virtual page table, and station channel).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--org BYTE` | 0 | default virtual byte address of IMAGE's first byte in decimal |
| `--start BYTE` | `--org` | initial byte address for P (converted to bit address P = BYTE*8) |
| `--mon 0\|1` | 1 | initial Monitor mode flag |
| `--input FILE` | none | station processor channel input bytes |
| `--dump WORD` | none | at the end: print 4 64-bit words from physical word index WORD in hex |

## Gaps

- Multi-megaword large-page (512 KiB) associative registers and multi-pipe hardware timing are not
  modelled yet.
- Full 18-bit station processor link protocol and VSOS deadstart tape boot are not described yet.

## Inputs

- Big-endian hex parcel/word images and optional station console input files (VSOS tapes are local
  only). No OS image, deadstart tape, manual, or key goes into git
  ([docs/tests.md](../../../docs/tests.md)).

## Tests

In a `cy205` build (`tests/sys/cy205/tests.cmake`):

- `cy205_dev`: bit-addressed 64-bit memory, 4 KiB page-table remapping, read-only protection fault
  in job mode (`mon=0`), unmapped page fault, and Station Processor Channel MMIO (page 240).
- `cy205_low` / `lower_cy205_low`: executes a Cyber 205 program exercising scalar + control-vector
  memory-to-memory vector arithmetic (`VCMP`, masked `VADD`, `VCOMP`, `VSUM`) and station console
  output (`"HELLO, CYBER 205!\n"` via `EXJ 2` and Station MMIO).
- `cy205_kit` / `cy205_dump`: runs a hex image through the `cy205` binary and verifies station
  console output, vector reduction result in `R20`, and `--dump`.
