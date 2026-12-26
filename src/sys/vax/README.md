# DEC VAX (`src/sys/vax`)

Hardware machine family for the DEC VAX minicomputers, mainframes, MicroVAXes, and VAXstations,
modelled after the OpenSIMH VAX family (`[SIMH]`, `[VAXARM]`, `[VAXHB]`).

## Models (`model/*.lisp`)

Each hardware revision is declared as a `:role :machine` `defmodel` in family `vaxsys`
(`XSPE_VAXSYS_MODELS`, default `uvax3900`). A single revision folds all `model-case`, `feature-case`,
`model-value`, and `model-has` queries to compile-time constants with zero run-time dispatch;
subscribing multiple revisions (for example `-DXSPE_VAXSYS_MODELS="uvax3900;vax780;vs3100"`) enables
opt-in static-subset run-time selection via `--model`.

| File | Model | System Bus | PA bits | Max RAM | Default Net | Default Disk | Video |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `vax780` | VAX-11/780 (KA780) | SBI + UBA + MBA | 30 | 64 MiB | DEUNA | RP11/MBA | None |
| `vax750` | VAX-11/750 (KA750) | CMI + UBA + MBA | 24 | 14 MiB | DEUNA | RP11/MBA | None |
| `vax730` | VAX-11/730 (KA730) | UBA | 24 | 5 MiB | DEUNA | RL11/MSCP | None |
| `vax8600` | VAX 8600/8650 (KA86) | SBIA + UBA + MBA | 30 | 256 MiB | DEUNA | RP11/MBA | None |
| `vax8200` | VAX 8200/8250 (KA820) | VAXBI + UBA | 30 | 128 MiB | NI (DEBNA) | MSCP | None |
| `uvax1` | MicroVAX I (KD32) | Q-bus | 22 | 4 MiB | DEQNA | MSCP | None |
| `uvax2` | MicroVAX II (KA630) | Q22 + CQBIC | 30 | 16 MiB | DEQNA | MSCP | None |
| `uvax3900` | MicroVAX 3900 (KA655, default) | Q22 + CQBIC | 30 | 64 MiB | DEQNA | MSCP | None |
| `vax3900` | VAXserver 3900 (KA655) | Q22 + CQBIC | 30 | 64 MiB | DEQNA | MSCP | None |
| `vs2000` | VAXstation 2000 (KA410) | KA410 + Q-bus | 30 | 14 MiB | NI (LANCE) | MSCP | QVSS |
| `vs3100` | VAXstation 3100 (KA42) | KA42 + SCSI | 30 | 32 MiB | NI (SGEC) | SCSI | QDSS/QVSS |
| `vs4000` | VAXstation 4000 (KA46/49) | KA46 + SCSI | 30 | 128 MiB | NI (SGEC) | SCSI | QDSS |
| `vax6000` | VAX 6000 (KA62A/64A) | XMI + VAXBI | 30 | 256 MiB | NI (DEBNI) | MSCP | None |

## Peripherals Wired (`bus.lisp`, `board.lisp`)

VAX I/O space (`#x20000000`-`#x3FFFFFFF`) maps the system bus nexus space, UNIBUS/Q-bus 8 KiB I/O
page (`#x20000000`-`#x20001FFF` on Q22/CQBIC, `#x2013E000`-`#x2013FFFF` on UBA0), MASSBUS
adapters (`#x20010000`, `#x20012000`), console boot ROM (`#x20040000`), KA/CQBIC/SGEC registers,
and VAXstation SCSI/graphics apertures:

- **Buses**: `dev.bus.sbi` (SBI/CMI/VAXBI/XMI/CQBIC nexus), `dev.bus.unibus` (UBA/Q-bus), `dev.bus.massbus` (MBA)
- **Timers**: `dev.timer.kw11` (VAX ICCS/NICR/ICR/TODR interval timer + KW11-L/P)
- **Serial & Unit Record**: `dev.io.dl11`, `dev.io.dz11`, `dev.io.dh11`, `dev.io.cr11`, `dev.io.pc11`
- **Storage**: `dev.storage.mscp` (RQDX3/UDA50/KDB50), `dev.storage.tmscp` (TQK50/TU81),
  `dev.storage.rl11`, `dev.storage.rk11`, `dev.storage.rp11`, `dev.storage.rx11`,
  `dev.storage.tm11`, `dev.storage.tu58`, `dev.storage.ht11`, `dev.storage.scsi` (NCR 53C9x on VS3100/VS4000)
- **Network**: `dev.net.deqna`, `dev.net.deuna`, `dev.net.ni` (SGEC/DEBNA/DEBNI), `dev.net.dmc11`, `dev.net.imp`
- **Video**: `dev.video.vt11` (QVSS/QDSS VAXstation graphics)

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--rom FILE` | none | optional VAX boot ROM image (for example ka655x.bin) |
| `--model N` | none | subscribed VAX model revision index (0 = default) |
| `--entry ADDR` | none | override 32-bit start address |
| `--regs` | off | print R0..R15 and PSL at exit |
