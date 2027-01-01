# src/sys/cyber — the CDC 6000 and Cyber 170 mainframe

Multi-model mainframe (`-DXSPE_MACHINE=cyber`) covering the Cyber 175
(`--model cy175`, default), the CDC 6600 (`--model cdc6600`), and the
Cyber 170-865 (`--model cy865`). Hardware revisions live in
`src/sys/cyber/model/*.lisp` (family `cyberhw`, subscribed via
`XSPE_CYBERHW_MODELS`, default `cy175;m6600;cy865`) and resolve via
`model.lisp` (`with-machine-model`).

<!-- modes -->
Modes: `hle`, `mle`, `lle`.

<!-- options -->
| Option | Default | |
|---|---|---|
| `--model MODEL` | `cy175` | hardware model: `cy175`, `cdc6600` or `cy865` |
| `--hda FILE` .. `--hdz FILE` | none | a disk unit on the disk channel: `--hda` the first (not described yet: opened and kept) |
| `--tape-ctl N` | the model's (669 on the 6600, 679 on the 175) | the tape controller on the tape channel, 669 or 679, and the panel's program for it |
| `--cm WORDS` | the model's | the central memory's size in 60-bit words, at most the model's maximum |
| `--ds-level N` | 0 | the deadstart level in the panel's word 10 (0 to 3) |
| `--cmr-deck N` | 1 | the CMR deck number in the panel's word 10 (0 to 63; 1 is CMRD01) |
| `--text-every N` | 0 (never) | every N frames, print the characters the console drew as text |
| `--type TEXT` | none | type TEXT on the console's keyboard, a key every 5 frames (a `;` is the carriage return, a `~` waits 50 frames) |
| `--type-at N` | 0 | the frame `--type` starts at |

## What is described

| Part | File | Status |
|---|---|---|
| Central memory | `chan.lisp` | the flat memory's words (src/isa/cdc60/README.md), `--cm` words |
| The PPs | `loop.lisp` | src/isa/cdc12 (pp6000, pp170); a round steps each once |
| The CP | `loop.lisp` | src/isa/cdc60 (cdc6600, cyber175), ten instructions a round; EXN, MXN, MAN, RPN from the PPs |
| Channels | `chan.lisp` | active, full, data; functions offered to the equipment; [DTCYBER]'s protocol |
| Deadstart | `dstart.lisp` | the PPs to input, the panel's words to PP 0 (DtCyber's NOS 2.8.7 panel with the 679, its KRONOS 2.1 panel with the 669) |
| 6612 console (DD60) | `console.lisp`, `show.lisp` | characters (three sizes) and dots on two screens, the keyboard from the host's keys |
| 679 tapes | `mt679.lisp` | four units, TAP images, read (packed), status, positioning; no writing |
| 669 tapes | `mt669.lisp` | the 669's functions on mt679.lisp's units: read (packed, or through a loaded conversion table), status, positioning, format; no writing |
| Real-time clock | `chan.lisp` | channel 14: IAN reads the microsecond counter |
| Status and control register | `scr.lisp` | the 170's: channels 16 and 36, read, test, set, clear; P of a PP, the CP's stop and monitor bits |
| 844 / 885 disks | `dd844.lisp` | not described: every function refused; `--hda` .. `--hdz` are opened and kept |

## How far it runs

The Cyber 175 deadstarts DtCyber's NOS 2.8.7 deadstart tape (`ds.tap`,
from the DtCyber repository's `NOS2.8.7/tapes`, kept outside git):

    build-cyber/kit.cyber.cyber175.hle --model cy175 --no-gpu --frames 1000 --text-every 250 \
        --cmr-deck 2 --type ";" --type-at 150 ds.tap

The panel's program reads the tape's first record, the loader reads 18
more and starts CTI (the Common Test and Initialization), which shows its
INITIAL OPTIONS on the left screen (A, O, U, H, CR) and waits for a key.
The carriage return (`--type ";"`) selects the automatic OS load: CTI
checks the memories (the PPs', the central memory, the status and control
register), and SET reads CMRD02 (the deck of a Cyber 175, `--cmr-deck 2`)
and EQPD02, then shows NOW LOADING THE NOS SOFTWARE SYSTEM with the
machine's name, M02 - CYBER 175. The load stops there, as the deck's
885-42 disks (on the 7155-401 controller, channels 1 and 2) and its ESM
(channel 20) are not described. DtCyber stops at the same screen with the
same deck and blank disks, so its 175 is not a guide past it.

The 6600 runs the panel's program and the loader's first part of that
tape; the loader then uses channel instructions with bit 5 of d set (no
hang), which the 6000's PPs do not have, and waits on the tape channel. The
NOS 2.8.7 tape is for the 170 series.

The 6600 deadstarts DtCyber's KRONOS 2.1 deadstart tape (`ds.tap`, from the
DtCyber repository's `KRONOS2.1/tapes`, kept outside git) from the 669
tapes on channel 13, with DtCyber's KRONOS panel:

    build-cyber/kit.cyber.cyber175.hle --model cdc6600 --no-gpu --frames 2000 --text-every 400 \
        --type ";~~~~GO.;~~~~~~75/05/10.;~~~~12.00.00.;" --type-at 100 ds.tap

DEAD START OPTIONS take the carriage return; the memory check runs; CMRINST
takes `GO.`. MTR (PP 0) starts the CP's monitor by MXN, DSD drives the
console, STL loads the system from the tape, and KRONOS 2.1-404/401 asks
ENTER DATE and ENTER TIME on the left screen; the two are taken and the
clock runs from 12.00.00. The load stops there, as the deck's disks are not
described. DtCyber's 6400 with its KRONOS configuration and no disks stops
at the same point; the words the PPs write to central memory are the same
as DtCyber's in their order at each address (its cpuPpWriteMem, but for
the clock's words).

The 6600's PPs have MXN and MAN, as its CP has the central and monitor
exchange jumps (the CEJ/MEJ option, which DtCyber gives every model unless
its configuration turns it off): KRONOS 2.1's MTR uses them.

## Timing

A round is a microsecond: each PP one instruction (the 6000 PP takes 1 to
4 major cycles), the CP ten. A frame is 20000 rounds, 20 ms. The PPs'
real cycle counts and the CP's unit times are not raced.

## Not described yet

- The 844 and 885 disks behind their controllers (DtCyber's dd8xx.c is
  the cross-check).
- The interlock register of the 6000 series, the maintenance channel of
  the 800 series (17).
- The 865/875: the 800 series' PPs (the R register, LRD/SRD, 22-bit
  addresses), the CP's 21-bit RA/FL in use, the ESM.
- Card reader, printer, punch on channel 12.
