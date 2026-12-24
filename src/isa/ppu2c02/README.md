<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/isa/ppu2c02: the picture of the NES's PPU

What a dot of the 2C02's picture shows (package `:isa.ppu2c02`). The machine is `src/sys/nes`: its fetches, shifters and
sprite units give each dot's background and sprite bits.

| File | Role |
|---|---|
| `files.cmake` | Area file list (`XSPE_PPU2C02`) |
| `package.lisp` | `:isa.ppu2c02` package and exports |
| `pixel.lisp` | `deflayers picture`: background, sprite, priority, clipping, greyscale, emphasis, sprite 0 hit |

## Tests

`nes_dev` (`tests/sys/nes`) reads pixels from the picture. `tools/ci/picture-sweep.py nes` draws random states, with register writes inside lines, and compares the picture with the one the old text drew by hand.
