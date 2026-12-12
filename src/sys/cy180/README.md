<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/cy180: CDC Cyber 180 (Virtual State)

`XSPE_MACHINE=cy180`: the Control Data Cyber 180 64-bit Virtual State machine (`src/isa/cy180`,
model `cy180`, `XSPE_CY180_BUS ON`), segmented 48-bit Process Virtual Address (PVA: 4-bit ring,
12-bit segment, 32-bit byte offset) MMU with ring brackets and 4 KiB page tables, Segment 15
console/maintenance channel MMIO, monitor syscall traps, and big-endian hex image loader. Runs in
the interpreter; `lle` is the only mode; no display.

    kit [options] IMAGE

`IMAGE` is a text hex image of whitespace-separated big-endian byte/halfword/word/doubleword
tokens (`HH`, `HHHH`, `HHHHHHHH`, `HHHHHHHHHHHHHHHH`), with optional `@SEG:OFF` or `@OFF` hex
origin directives and `#` / `;` comments.

## Layout

| File | Role |
|---|---|
| `machine.cmake` | Selects `cy180` (`XSPE_CY180_BUS ON`), `lle` mode, and binary entry |
| `files.cmake` | Load order for the machine's description |
| `package.lisp` | `:sys.cy180` package and exports |
| `io.lisp` | Segment 15 console/maintenance channel MMIO and monitor syscall dispatcher |
| `mem.lisp` | 48-bit PVA segment descriptors, ring protection brackets, and 4 KiB page tables |
| `loader.lisp` | Segmented big-endian hex image loader (`@SEG:OFF` directives) |
| `loop.lisp` | Power-on reset, instruction step with trap dispatch, and `lib:run-until-frame-end` loop |
| `main.lisp` | CLI options, register/physical dump, and executable kit entry |

## What is described

- **Segmented 48-bit PVA MMU (`mem.lisp`):** 64 segment descriptors with byte limits and R/W/X
  ring brackets (`1` = highest privilege, `15` = least privilege; effective ring =
  `max(ring(P), ring(PVA))`; Monitor state `mon=1` bypasses ring checks) backed by a 4 KiB page
  table over 256 KiB physical RAM. Unmapped segments/pages or out-of-limit offsets raise
  `+exc-seg-fault+`; ring or read-only violations raise `+exc-prot-fault+` with `tpva` latched.
- **Default segment map (`cy180-mmu-reset`):**
  - Segment 0: 64 KiB code (`0x00000`–`0x0FFFF`, `R=15, W=1, X=15`).
  - Segment 1: 64 KiB data/stack (`0x10000`–`0x1FFFF`, `R=15, W=15, X=1`).
  - Segment 2: 64 KiB high data (`0x20000`–`0x2FFFF`, `R=15, W=15, X=1`).
  - Segment 3: 16 KiB monitor-only (`0x30000`–`0x33FFF`, `R=1, W=1, X=1`).
  - Segment 15: 4 KiB console and maintenance channel MMIO (`R=15, W=15, X=0`).
- **Console / Maintenance Channel & Monitor Traps (`io.lisp`):**
  - Segment 15 offset `0x00` = console TX/RX byte, `0x04` = status (TX ready / RX available),
    `0x08` = maintenance channel model ID (`0x01800865`), `0x10` = active ring/segment.
  - `SYSC` codes: `1` (`putc` from `X1`), `2` (`puts` from PVA `A1`), `3` (`getc` into `X1`),
    `4` (clean halt).

## Options

The options of every machine are in
[docs/run.md](../../../docs/run.md#options-of-every-machine). This page has
the machine's own.

<!-- modes -->
Modes: `lle` (the only one: programs run directly on the modelled Cyber 180 Virtual State CPU,
segmented PVA MMU, and console channel).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--ring R` | 1 | initial execution ring 1–15 |
| `--seg S` | 0 | initial code segment 0–63 |
| `--start OFF` | 0 | initial byte offset within `--seg` |
| `--mon 0\|1` | 1 | initial Monitor State flag |
| `--input FILE` | none | console channel input bytes |
| `--dump PA` | none | at the end: print 4 64-bit words from physical byte address PA in hex |

## Gaps

- Dual-state exchange into the 170-state CPU (`src/isa/cdc60`, model `cyber865`) and 800-series
  PPs (`src/sys/cyber`) are not coupled to `cy180` yet (`EXCH 15` flags `state170=1` and raises
  `+exc-exchange+`).
- NOS/VE disk sets and full hardware exchange-package context switching are not described yet.

## Inputs

- Segmented hex images and optional console input files (NOS/VE and dual-state disk sets are local
  only). No OS image, deadstart tape, manual, or key goes into git
  ([docs/tests.md](../../../docs/tests.md)).

## Tests

In a `cy180` build (`tests/sys/cy180/tests.cmake`):

- `cy180_dev`: segmented PVA translation across segments 0–3, ring-bracket protection faults in
  User mode (ring 11 rejected on monitor Segment 3 and read-only Segment 0), unmapped segment
  faults, Segment 15 console/maintenance channel MMIO, and console input streaming.
- `cy180_low` / `lower_cy180_low`: executes a Cyber 180 Virtual State program from Segment 0 that
  computes 64-bit arithmetic into Segment 1, prints `"HELLO, CYBER 180!\n"` via Segment 15 MMIO
  and `SYSC`, and halts.
- `cy180_kit`: runs a segmented hex image through the `cy180` binary and verifies console output,
  64-bit register state, and `--dump`.
