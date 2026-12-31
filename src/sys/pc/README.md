<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# PC

Every PC is a row of [`models.lisp`](models.lisp): the processors its sockets take, its buses, chipset, RAM, the
devices on its board, its PCI slots, its firmware files. Nothing about a PC is code. There are two kinds:

* **an emulator's PCs**: `i440fx` (the default: 82441FX, PIIX3, PIIX4's power management, I/O and local APIC,
  `fw_cfg`, CFI flash, standard VGA), `isapc` (ISA alone) and `xenfv` (`i440fx` with the Xen platform device). Their
  firmware is given with `--bios` or `--ovmf`.
* **boards of history**: the 568 machines of 86Box's table, from the IBM PC of 1981 to the boards of the Pentium III.
  Their firmware is read from 86Box's ROM set, which is the user's and no part of this project (`--roms DIR`).

[docs/systems/pcs.md](../../../docs/systems/pcs.md) says of each board how far its firmware gets here, or which devices
are missing. A board with a missing device does not start: it names the device (`--without-missing` starts it anyway).

## Building and running

```sh
cmake -S . -B build-pc -G Ninja -DXSPE_MACHINE=pc                                   # i440fx, qemu64
cmake -S . -B build-xt -G Ninja -DXSPE_MACHINE=pc -DXSPE_I386_MODELS=i8086 \
    -DXSPE_PC_MODELS="ibmpc;ibmxt;genxt"
kit.pc.i8086.lle --model ibmxt --roms ~/86Box-roms --fda disk.img
kit.pc.i8086.lle --list-models
```

`XSPE_PC_MODELS` is a list of ids of `models.lisp`, or `all`; with one PC nothing is left to choose at run time.
`XSPE_I386_MODELS` is the processor, one a build: `i8086`, `i80186` (and NEC's V20 and V30), `i286`, `i386`, `i486`,
`i586`, `i686`, `pentium2`, `qemu64`. A PC whose socket does not take the build's processor does not start.

## Files

| File | |
|---|---|
| `models.lisp` | the rows |
| `table.lisp` | the forms `DEFPC` and `DEFINE-PC-DEVICE`, what each key of a row means |
| `devices.lisp` | what a board gets from a device it names; chipsets and super I/Os are known by their descriptions (`src/dev/bus/chipset`, `src/dev/io/superio`) |
| `facts.lisp` | the build's rows as tables: `PC-HAS`, `PC-VALUE`, constants where every row agrees |
| `select.cmake` | `XSPE_PC_MODELS` |
| `rom.lisp` | the firmware files put at their addresses: linear, interleaved, inverted, Intel's flash updates |
| `real.lisp` | a real board: the PC/XT's 8255 and keyboard, the makers' keyboard controller commands, floppy and its DMA, PCI mechanisms 1 and 2, the display card, resets |
| `board.lisp`, `chip.lisp`, `ide.lisp`, `apic.lisp`, `legacy.lisp`, `vga.lisp`, `fwcfg.lisp`, `simhdev.lisp` | the memory map and ports, the emulator's chipset, the parts both kinds share |
| `cpu.lisp`, `cpu64.lisp` | the processor's bus, interrupts, the run loop |

## What is not there

* Boards take one of three display cards: a CGA (the default of a PC/XT), an MDA (`--card 2`), an ISA VGA (the default
  of the others). On-board video, sound, network and SCSI are missing devices.
* Serial and parallel ports, the floppy controller and IDE are at their usual addresses; a super I/O's registers that
  move them are kept and move nothing. No PCI card can be put in a slot.
* A mean number of clocks an instruction stands for each class of processor (`ROW-TICKS`): no bus or cache timing.

## Specifications and facts

* IBM's technical references: PC `[IBMPC]`, PC/XT `[IBMXT]`, PC/AT `[IBMAT]`, the display adapters `[CGATR]` `[MDATR]`
* Intel 82440FX `[440FX]`, 82371SB PIIX3 `[PIIX3]` `[PIIX3UPD]`, 82371AB PIIX4 `[PIIX4]`; PCI `[PCI21]`
* The rows, the chips' registers and the keyboard controllers' commands: 86Box `[86BOX]`, facts in this project's own form
* QEMU `pc-i440fx`, `isapc`, `xenfv` memory map, PCI slot layout, and `fw_cfg` keys `[QEMU-PC]` `[QEMU-FWCFG]` *(unverified)*

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | an emulator's PC: BIOS image (e.g. SeaBIOS bios-256k.bin), mapped at the top of 4 GiB and E0000h..FFFFFh |
| `--roms DIR` | none | 86Box's ROM set: a board's firmware, its display card's ROM |
| `--bios-version ID` | the row's first | which of the board's firmware versions |
| `--model ID` | the build's first | the PC to be |
| `--board N` | 0 | the same by its number in the build |
| `--list-models` | off | the build's PCs: id, name, type, chipset, processors, missing devices |
| `--without-missing` | off | start a board without the devices xspe lacks |
| `--cmos-blank` | off | a board's CMOS RAM starts empty, as after a new battery; else its standard part is set up |
| `--card N` | by class | a board's display card: 1 CGA, 2 MDA, 3 VGA |
| `--fda FILE` | none | a board's floppy drive A, 160 KiB to 2.88 MiB (read, not written back) |
| `--press N` | none | press the key of HID usage N every two seconds until a disk is read; up to 8 keys, a byte each, in turn |
| `--trace N` | none | print the registers before each instruction from the Nth, `--trace-count` times |
| `--trace-pc A` | none | print the registers each time the instruction at linear address A runs, `--trace-count` times at most |
| `--trace-count N` | 400 | how many times the two above print |
| `--text` | off | print the text screen at the end |
| `--cdrom FILE` | none | ISO image on the secondary IDE channel's master |
| `--commit [NAME]` | none | commit disk overlays into their images before the run |
| `--hda FILE` .. `--hdd FILE` | none | disk images (writes go to overlays) |
| `--hda-rw FILE` .. `--hdd-rw FILE` | none | the same, written in place |
| `--ovmf CODE VARS` | none | an emulator's PC: OVMF firmware code and variable store |
| `--vgabios FILE` | QEMU's, or the ROM set's | the VGA's option ROM |
| `-m SIZE`, `--ram-kib N` | the row's | RAM size, in MiB or KiB |
