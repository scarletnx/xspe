<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# LoongArch Virt (`src/sys/virt/loong`)

QEMU's `virt` board for LoongArch64, one CPU, as the machine family `virt_loong`, revision `virt`
(`-DXSPE_MACHINE=virt/loong -DXSPE_MODE=lle`). The CPU is the system build of the `la464` (`src/isa/loongarch`): its
MMU, exceptions, timer and interrupts are the ISA's, and it reaches the board through the ISA's physical memory and
IOCSR functions, which `board.lisp` defines again.

| Address | What | From |
|---|---|---|
| `0` to `0FFFFFFF`, `80000000` up | RAM: the first 256 MiB, then the rest (`--ram`, 2304 MiB at most) | |
| `10000000` | PCH-PIC, 32 inputs | `src/dev/irq/pchpic` |
| `100D0100` | LS7A RTC, input 6 | `src/dev/timer/ls7artc` |
| `100E0000`, `100E001C` | GED: event selector; sleep control (power off) and reset | `src/dev/misc/ged` |
| `18004000` | PCI I/O, ports `4000` to `FFFF`: nothing answers | |
| `1C000000`, `1D000000` | 2 flashes of 16 MiB | `src/dev/storage/pflash` |
| `1E020000` | fw_cfg: data, selector, DMA | `src/dev/misc/fwcfg` |
| `1FE001E0` + `100` n | 4 ns16550a, inputs 2 to 5; the first is the console | `src/dev/io/uart` |
| `20000000` | PCIe configuration (ECAM), 128 buses | `src/dev/bus/pci` |
| `2FF00000` | PCH-MSI: a write raises the vector written, 32 to 255 | |
| `40000000` | PCI memory, 1 GiB | |
| IOCSR `0`, `8`, `10`, `20`, `420` | version, features, `Loongson`, `3A5000`, the extended controller's enable | |
| IOCSR `1000`, `1040`, `1048`, `1158` | IPI; sends of a request, a mail, a word | `src/dev/irq/laipi` |
| IOCSR `1400` to `1CFF` | extended interrupt controller, lines to the core's interrupts 2 to 9 | `src/dev/irq/eiointc` |

On PCI bus 0: a host bridge (1B36:0008) at 0, virtio-blk at 1 with `--drive`, virtio-rng at 2; INTA# of slot N is the
PCH-PIC's input 16 + N mod 4. An address that nothing answers raises ADEM or ADEF.

An instruction takes one tick of the 100 MHz timer, and an idle core's wait is skipped to its next event. The RTC starts
at `--rtc` and moves with the timer, so a run is always the same.

`board.lisp` has the map and the wiring, `tree.lisp` the devicetree, `boot.lisp` what the board starts from, `cpu.lisp`
the run.

## Start

With `--bios` the core starts in flash 0, and IMAGE, `--initrd` and `--append` go to the firmware by fw_cfg. Without, the
board loads IMAGE itself: an ELF64 at its physical addresses, or Linux's PE image, also as the EFI zboot image that distributions ship (gzip only).
The kernel gets `a0` = 1, `a1` the
command line and `a2` an EFI system table, whose tables name the initial RAM disk and the devicetree (at `100000`).

## Not as QEMU

- Not there: more CPUs, the platform bus, NUMA, memory hot plug, ACPI and SMBIOS tables (so firmware that needs
  `etc/table-loader` finds none), the 64-bit PCI window, the EFI boot memory map (QEMU's says that it holds 0 bytes), the
  tree's `rng-seed`.
- The flashes are `src/dev/storage/pflash`'s: 4 KiB blocks and a bank of 8 bits, where QEMU has 256 KiB sectors and a
  bank of 32 bits, so a guest's CFI query and erase differ.
  EDK2 (QEMU's `edk2-loongarch64-code.fd`) stops in DXE when it writes its
  variables to flash 1: it uses write to buffer (E8h), which that device refuses by name.
- The second to fourth UARTs are connected to nothing.
- A fw_cfg DMA outside RAM is left out and said.

Alpine 3.25's Linux 7.3.11 boots to a shell script and powers off as on QEMU 11.1.2, both with
`initcall_blacklist=i8042_init`: without firmware the kernel looks for a keyboard controller at an address where nothing
answers, and stops there on QEMU too.

The bare-metal programs of `tests/sys/virt/loong/bare` print the same on QEMU 11.1.2 and here (its README).

## Sources

The map, the interrupt inputs, the devicetree and the boot protocol are from [QEMU] (`hw/loongarch/virt.c`, `boot.c`,
`virt-fdt-build.c`, `include/hw/loongarch/virt.h`); each device's README names its manual ([LS7A1000], [LS3A5000]).

<!-- modes -->
Modes: `lle` (`-DXSPE_MODE`).

<!-- options -->
| Option | Default | |
|---|---|---|
| `--bios FILE` | none | flash 0's contents: the firmware |
| `--pflash1 FILE` | none | flash 1's contents: the firmware's variables |
| `--initrd FILE` | none | the kernel's initial RAM disk |
| `--append TEXT` | none | the kernel's command line |
| `--drive FILE` | none | a raw disk image, on virtio-blk |
| `--input FILE` | none | what the console receives: FILE's bytes (default: nothing) |
| `--ram MIB` | none | RAM in MiB (default 1024) |
| `--rtc SECONDS` | none | the clock at the start, since 1970 (default 1767225600, 2026-01-01) |
| `--model IDX` | none | active machine revision index |
