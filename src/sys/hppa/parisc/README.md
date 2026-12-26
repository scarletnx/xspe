<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# HP PA-RISC (B160L / C3700)

HP PA-RISC workstation family (`:role :machine` family `parisc`, selected via
`-DXSPE_PARISC_MODELS`) covering both 32-bit PA-RISC 1.1 and 64-bit PA-RISC 2.0 boards:

* **`b160l`** (default): HP Visualize B160L (32-bit PA-RISC 1.1, `hppa32`), Lasi core I/O
  ASIC (`0xFFD00000`: IRR/IMR/IPR/ICR/IAR IRQ controller, RTC, NS16550A serial at
  `+0x5800`, Lasi PS/2 keyboard/mouse at `+0x8000`/`+0x8100`), Dino GSC-to-PCI bridge
  (`0xFFF80000`), Artist graphics (`0xF8100000`) / PCI std VGA, and SeaBIOS-hppa firmware
  at `0xF0000000`.
* **`c3700`**: HP Visualize C3700 (64-bit PA-RISC 2.0, `hppa64`), Astro Runway-to-Ropes
  host bridge (`0xFED00000`), Elroy PCI/PCI-X bridges (`0xFED30000..0xFED38000`),
  SuperIO NS87560 (dual 8259A PICs, NS16550A UART, i8042 PS/2), PCI std VGA, and 64-bit
  SeaBIOS-hppa firmware at `0xF0000000`.

> **Note on CPU bus hook**: `src/isa/hppa` currently accesses guest RAM via flat
> `mem-read`/`mem-write` (it does not yet declare `XSPE_HPPA_BUS`). `board.lisp` provides
> the full `parisc-phys-read`/`parisc-phys-write` decode for Lasi, Dino, Artist, Astro,
> Elroy, SuperIO, PCI VGA, and `machine-peek`, ready to attach once `isa.hppa` gains a
> `defbus` hook.

## Models and multiplexing

```sh
# Single-model zero-cost builds:
cmake -S . -B build-hppa32 -G Ninja -DXSPE_MACHINE=hppa/parisc -DXSPE_PARISC_MODELS=b160l
cmake -S . -B build-hppa64 -G Ninja -DXSPE_MACHINE=hppa/parisc -DXSPE_PARISC_MODELS=c3700

# Multiplexed build (--board 0=b160l, 1=c3700):
cmake -S . -B build-hppa   -G Ninja -DXSPE_MACHINE=hppa/parisc -DXSPE_PARISC_MODELS="b160l;c3700"
```

## References

* PA-RISC 1.1 Architecture and Instruction Set Reference Manual `[PA11]`
* PA-RISC 2.0 Architecture `[PA20]`
* HP Lasi Core I/O ASIC ERS `[HP-LASI]` *(unverified)*
* HP Dino GSC-to-PCI Bridge ERS `[HP-DINO]` *(unverified)*
* HP Astro & Elroy I/O Architecture ERS `[HP-ASTRO]` *(unverified)*
* QEMU `hw/hppa/machine.c`, `hw/pci-host/dino.c`, `hw/pci-host/astro.c`, `hw/display/artist.c` `[QEMU-HPPA]` *(unverified)*

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | SeaBIOS-hppa firmware image (mapped at 0xF0000000) |
| `--board N` | none | subscribed board model index when multiplexed (0=b160l, 1=c3700) |
| `--vgabios VALUE` | none | option `--vgabios` |
| `-m SIZE` | default | guest RAM size |
