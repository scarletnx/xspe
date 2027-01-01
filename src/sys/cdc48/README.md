<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/cdc48: the CDC 1604 and the 3000 series

Multi-model machine (`-DXSPE_MACHINE=cdc48`) covering the CDC 1604 (`--model cdc1604`), the CDC 3300 (`--model cdc3300`),
and the CDC 3600 (`--model cdc3600`): core storage, the console typewriter, paper tape, card reader, six buffered
channels, OpenSIMH CDC peripherals, the octal core image loader, and the program's options, run and report.

Hardware revisions live in `src/sys/cdc48/model/*.lisp` (family `cdc48hw`, subscribed via `XSPE_CDC48HW_MODELS`, default
`m1604;m3300;m3600`) and resolve via `model.lisp` (`with-machine-model`):

| Model (`--model`) | Revision | Word width | Core | Features |
|---|---|---|---|---|
| `cdc1604` (default) | `m1604` | 48-bit | 32K words | 6 channels, typewriter, paper tape, 5 us/insn |
| `cdc3300` | `m3300` | 24-bit | 262K words | 16x2K Page Index File (PIF), OB/IB banks, storage protect, card reader, 2 us/insn |
| `cdc3600` | `m3600` | 48-bit | 262K words | 8x32K banked core (OB/IB), storage protect bounds, card reader, 2 us/insn |

## Layout

| File | Role |
|---|---|
| `machine.cmake` | multi-model machine declaration (`cdc48hw`: `m1604`, `m3300`, `m3600`; `cdc48` ISA models `cdc1604`, `cdc3300`, `cdc3600`) |
| `package.lisp` | the package `:sys.cdc48` and model family `cdc48hw` |
| `model/*.lisp`, `model.lisp` | hardware revision definitions and runtime/compile-time model helpers |
| `io.lisp` | core, the typewriter, `*EQUIPMENT*`, the six channels, the processor's four equipment hooks |
| `simhdev.lisp` | OpenSIMH CDC channel, 6681 disk/tape, console/unit-record, and TTY wiring |
| `loader.lisp` | the octal core image loader |
| `loop.lisp` | reset, an instruction with the channels' words, a slice |
| `main.lisp` | the options, and the frame, files and report by the forms of `src/run` ([docs/run.md](../../../docs/run.md)) |

## Options

<!-- modes -->
Modes: `lle`.

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model MODEL` | `cdc1604` | hardware model: `cdc1604`, `cdc3300` or `cdc3600` |
| `--org ADDR` | 0 | word address of IMAGE's first word in decimal |
| `--start ADDR` | low 15 bits of `--org` | 15-bit word address (in `--bank` on 3300/3600) where execution starts |
| `--bank N` | 0 | initial Instruction/Operand bank 0–7 (the 3300 and the 3600) |
| `--keys N` | 1 | console switches: bits 0–2 jump keys 1–3, bits 3–5 stop keys 1–3 |
| `--input FILE` | none | paper tape reader input bytes, at most 1024 |
| `--cards FILE` | none | card reader input deck bytes, at most 1024 (the 3300 and the 3600) |
| `--dump ADDR` | none | at the end: print 8 words from ADDR in octal |

## Tests

In a `cdc48` build (`-DXSPE_MACHINE=cdc48`), all three models are tested:
- `tests/sys/cdc48`: `cdc1604_equip`, `cdc3300_equip`, `cdc3600_equip`, and `cdc1604_program`, `cdc3300_program`, `cdc3600_program`;
- `tests/sys/cdc1604`, `tests/sys/cdc3300`, `tests/sys/cdc3600`: per-model `dev`, `low`, `lower_*_low`, `kit`, `echo`/`cards`, and `dump` tests.
