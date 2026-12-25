<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/bus/s100` — IEEE-696 / Altair S-100 Bus Backplane

IEEE-696 / Altair 8800 / IMSAI 8080 S-100 bus backplane modelled from `[SIMH]` (`AltairZ80/altairz80_sio.c`, `altairz80_sys.c`, `Altair/altair_sys.c`) and the IEEE Std 696-1983 S-100 Bus Specification.

## Features

- **256-port I/O map (`s100-io`):** 256 port latches and device-slot tags, with built-in Altair/IMSAI front-panel sense switches at port `0xFF`, vectored interrupt control at `0xFE`, and extended memory bank select at `0xFD`.
- **16/24-bit banked memory & Phantom ROM overlay (`s100-mem`):** 16 x 4 KiB page bank map (A16..A23 extended addressing), per-4 KiB write-protect mask, and `pPhantom*` boot ROM overlay (reads hit ROM while active; writes pass through to underlying RAM).
- **Vectored Interrupt Controller (`VI0..VI7`):** 8 priority-encoded interrupt lines with enable mask, pending/in-service latches, programmable 8080/Z80 vector bytes (default `RST 0..7`), and acknowledge/EOI.
- **Front-panel sense switches & LEDs:** 16-bit sense switches, address/data/status LEDs (`INTE`, `PROT`, `MEMR`, `INP`, `M1`, `OUT`, `HLTA`, `STACK`, `WO`, `INT`, `WAIT`, `HLDA`), and Examine / Examine Next / Deposit / Deposit Next / Run / Stop controls.
- Controller register window declared with `defdevice` / `defdevreg` / `define-device-access`, plus `defbusmap s100-io` and `defbusmap s100-mem`.
