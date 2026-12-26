# DEC PDP-11 (`src/sys/pdp11`)

Hardware machine family for the DEC PDP-11 minicomputers and microcomputers, modelled after the
OpenSIMH PDP-11 family (`[SIMH]`, `[PDP11AH]`, `[PDP11PH]`).

## Models (`model/*.lisp`)

Each hardware revision is declared as a `:role :machine` `defmodel` in family `pdp11sys`
(`XSPE_PDP11SYS_MODELS`, default `1170`). A single revision folds all `model-case`, `feature-case`,
`model-value`, and `model-has` queries to compile-time constants with zero run-time dispatch;
subscribing multiple revisions (for example `-DXSPE_PDP11SYS_MODELS="1170;1173;1103"`) enables
opt-in static-subset run-time selection via `--model`.

| File | Model | Bus | Addr bits | MASSBUS | UBA Map | Max RAM | Default Net | Default Disk |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `1103` | PDP-11/03 (LSI-11) | Q-bus | 16 | No | No | 56 KiB | DEQNA | RX11 |
| `1104` | PDP-11/04 | UNIBUS | 16 | No | No | 56 KiB | DEUNA | RK11 |
| `1105` | PDP-11/05 (11/10) | UNIBUS | 16 | No | No | 56 KiB | DEUNA | RK11 |
| `1120` | PDP-11/20 | UNIBUS | 16 | No | No | 56 KiB | DEUNA | RK11 |
| `1123` | PDP-11/23 (Q18) | Q-bus | 18 | No | No | 248 KiB | DEQNA | RL11 |
| `1123p` | PDP-11/23+ (Q22) | Q-bus | 22 | No | No | 4088 KiB | DEQNA | MSCP |
| `1124` | PDP-11/24 | UNIBUS | 22 | No | Yes | 4088 KiB | DEUNA | RL11 |
| `1134` | PDP-11/34 | UNIBUS | 18 | No | No | 248 KiB | DEUNA | RL11 |
| `1140` | PDP-11/40 | UNIBUS | 18 | No | No | 248 KiB | DEUNA | RK11 |
| `1144` | PDP-11/44 | UNIBUS | 22 | No | Yes | 4088 KiB | DEUNA | MSCP |
| `1145` | PDP-11/45 | UNIBUS | 18 | No | No | 248 KiB | DEUNA | RP11 |
| `1153` | PDP-11/53 | Q-bus | 22 | No | No | 4088 KiB | DEQNA | MSCP |
| `1160` | PDP-11/60 | UNIBUS | 18 | No | No | 248 KiB | DEUNA | RK11 |
| `1170` | PDP-11/70 (default) | UNIBUS | 22 | Yes (RH70) | Yes | 4088 KiB | DEUNA | RP11 |
| `1173` | PDP-11/73 (J11 Q22) | Q-bus | 22 | No | No | 4088 KiB | DEQNA | MSCP |
| `1183` | PDP-11/83 | Q-bus | 22 | No | No | 4088 KiB | DEQNA | MSCP |
| `1184` | PDP-11/84 | UNIBUS | 22 | No | Yes | 4088 KiB | DEUNA | MSCP |
| `1193` | PDP-11/93 | Q-bus | 22 | No | No | 4088 KiB | DEQNA | MSCP |
| `1194` | PDP-11/94 | UNIBUS | 22 | No | Yes | 4088 KiB | DEUNA | MSCP |

## Peripherals Wired (`bus.lisp`, `board.lisp`)

Standard UNIBUS / Q-bus I/O page CSR addresses (octal 16-bit offsets mapped into the top 8 KiB
I/O page at `17760000`-`17777777` in 22-bit space, `760000`-`777777` in 18-bit space, and
`160000`-`177777` in 16-bit space):

- **Buses**: `dev.bus.unibus` (UNIBUS map `170200`-`170376`), `dev.bus.massbus` (RH70 on 11/70)
- **Timers**: `dev.timer.kw11` (KW11-L line clock `177546`, KW11-P programmable clock `172540`)
- **Serial & Unit Record**: `dev.io.dl11` (console `177560`), `dev.io.dz11` (`160100`),
  `dev.io.dh11` (`160020`), `dev.io.pc11` (`177550`), `dev.io.cr11` (CR11 `177160`, LP11 `177514`)
- **Storage**: `dev.storage.mscp` (RQDX3/UDA50 `172150`), `dev.storage.rl11` (`174400`),
  `dev.storage.rk11` (RK11 `177400` / HK11 `177440`), `dev.storage.rp11` (`176700`),
  `dev.storage.rx11` (`177170`), `dev.storage.rf11` (`177460`),
  `dev.storage.tm11` (TM11/TS11 `172520`), `dev.storage.tmscp` (`174500`),
  `dev.storage.tu58` (TU58 `176500` / TC11 `177340`), `dev.storage.ht11` (`172440`)
- **Network**: `dev.net.deqna` (`174440`, Q-bus models), `dev.net.deuna` (`174510`, UNIBUS models),
  `dev.net.dmc11` (`160070`), `dev.net.imp` (`167000`)
- **Video**: `dev.video.vt11` (`172000` vector graphics display processor)

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model N` | none | subscribed PDP-11 model revision index (0 = default) |
| `--entry ADDR` | none | override 16-bit start address (default 512 / 01000) |
| `--regs` | off | print R0..R6, PC and PSW at exit |
