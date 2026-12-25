<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/storage/hpdisk` — HP 2100 / 2116 / 1000 / 3000 Storage Controllers

HP 2100/2116/1000/3000 disk and magnetic tape controllers with authentic HP I/O backplane select-code Control/Flag/Flag-Buffer/SRQ semantics (`STC`/`CLC`/`STF`/`CLF`/`SFS`/`SFC`/`OTx`/`LIx`), modelled from `[SIMH]` (`HP2100/hp2100_ds.c`, `hp2100_dq.c`, `hp2100_ms.c`, `HP3000/hp3000_ds.c`) and HP 13037 / 13210 / CS/80 / 13181 Hardware Manuals.

## Supported Controllers

- **13037 MAC** (`+hpdisk-13037+`): Multi-Access Controller for 7905/7906/7920/7925 disks (Cold Load Read, Recalibrate, Seek, Request Status, Request Disk Address, Read, Write, Verify, Address Record, End/Clear; 128-word sectors).
- **13210** (`+hpdisk-13210+`): 7900A dual-platter disk controller.
- **CS/80 / SS/80** (`+hpdisk-cs80+`): HP-IB command/execution/reporting protocol (Set Unit, Set Address, Set Length, Locate & Read, Locate & Write, Describe, Request Status, Clear).
- **13181 / 13183** (`+hpdisk-13181+`): 7970B / 7970E 9-track magnetic tape controller (Read, Write, Write Filemark, Forward/Back Space Record, Rewind, Offline, Status).
