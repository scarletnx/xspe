<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/io/ttysimh` — Classic Minicomputer Teletype, Paper-Tape, Line Printer & Card Reader Block

Reusable flag/done/busy/IE/buffer peripheral block shared across classic minicomputer architectures (PDP-1/4/7/8/9/10/15, Data General Nova, HP 2100, Honeywell H316, Interdata, SDS 940, BESM-6, LGP-30, TX-0), modelled from `[SIMH]` (`PDP8/pdp8_tt.c`, `pdp8_pt.c`, `pdp8_lp.c`, `NOVA/nova_tt.c`, `HP2100/hp2100_stddev.c`).

## Channels

| Channel | Constant | Device | Direction |
| --- | --- | --- | --- |
| 0 | `+ttysimh-tti+` | ASR-33 / KSR-33 Keyboard | Input |
| 1 | `+ttysimh-tto+` | ASR-33 / KSR-33 Teleprinter | Output |
| 2 | `+ttysimh-ptr+` | High-speed Paper-Tape Reader | Input |
| 3 | `+ttysimh-ptp+` | High-speed Paper-Tape Punch | Output |
| 4 | `+ttysimh-lpt+` | Line Printer | Output |
| 5 | `+ttysimh-cdr+` | Card Reader | Input |

Each channel provides Busy, Done, Interrupt-Enable, configurable completion delay (decremented by `ttysimh-tick`), 256-byte FIFO, standard minicomputer IOT primitives (`ttysimh-start`, `ttysimh-clear-flag`, `ttysimh-skip-flag-p`, `ttysimh-in-byte`, `ttysimh-out-byte`), and a declared 16-bit register window.
