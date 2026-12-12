<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/cy865: CDC Cyber 170-865 and 875 (170 state)

The CDC Cyber 170-865 / 875 in 170 state: twenty PPs (`src/isa/cdc12` `pp170`) and the 865
central processor (`src/isa/cdc60` `cyber865`: 21-bit RA/FL, `f175` floating point, microsecond
clock `016`, no central memory wrap), up to 512K 60-bit words of central memory, 865 Status and
Control Register model/memory bits on channels 16 and 36 (`+SCR+ = 2`), and the 800-series
maintenance channel on channel 17. The shared mainframe is `src/sys/cyber`'s ([its README](../cyber/README.md));
`model.lisp` here holds the 865's counts, channels, and processor models.

    cmake -S . -B build-cy865 -G Ninja -DXSPE_MACHINE=cy865
    ninja -C build-cy865 kit

<!-- modes -->
Modes: `hle`, `mle`, `lle` (one description: the PPs and the 865 CP are modelled in each).

The options are those of `src/sys/cyber` ([its README](../cyber/README.md)).

## Gaps

- 800-series PP `R` relocation register (`LRD`/`SRD`, 22-bit PP addresses) and 885 disk / 7155
  controller are not described yet.

## Tests

In a `cy865` build (`tests/sys/cy865/tests.cmake`):

- `cy865_dev`: verifies 865 Status and Control Register model/memory bits (words 16/17/20 octal),
  maintenance channel 17 function/status handling, and `cyber865` CP execution (60-bit arithmetic
  and microsecond clock `016`).
- `cy865_low` / `lower_cy865_low`: deadstarts PP 0 to read 865 SCR words, probe channel 17, draw
  `"CY865"` on the 6612 console, and exchange-jump (`EXN`) the `cyber865` CP.
- `cy865_kit`: generates a 679 TAP deadstart tape image and boots `kit.cy865.cyber865.hle` to verify
  console text output.
