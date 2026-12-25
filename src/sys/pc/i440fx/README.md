<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# PC (i440FX / ISA / XenFV)

Generic x86 / x86-64 PC family covering three hardware revisions (`:role :machine`,
selected via `-DXSPE_PC_MODELS`):

* **`i440fx`** (default): Intel 82441FX PMC + 82371SB PIIX3 PCI-to-ISA/IDE bridge +
  82371AB PIIX4 ACPI PM, PCI bus 0, I/O APIC (`0xFEC00000`), Local APIC (`0xFEE00000`),
  dual 8259A PICs + ELCR, 8254 PIT, MC146818 RTC/CMOS, dual 8237 ISA DMA, NS16550A COM1,
  i8042 PS/2 keyboard/mouse, `fw_cfg`, primary/secondary ATA IDE, CFI pflash, and std VGA.
* **`isapc`**: Legacy IBM PC/AT ISA-only board with no PCI host bridge, no I/O APIC, and
  no ACPI PM block (legacy 8259A PICs, 8254 PIT, MC146818 RTC, 8237 DMA, COM1, i8042 PS/2,
  ISA IDE channels, legacy VGA at `0xA0000..0xBFFFF` / `0x3B0..0x3DF`, `fw_cfg`, and BIOS).
* **`xenfv`**: i440FX/PIIX3 HVM-style variant adding the Xen Platform PCI device
  (`00:03.0`, PCI ID `5853:0001` `[QEMU]` *(unverified)*) for guest unplug/log I/O.

## Models and multiplexing

Build a single zero-cost revision (default `i440fx`):

```sh
cmake -S . -B build-pc -G Ninja -DXSPE_MACHINE=pc/i440fx -DXSPE_PC_MODELS=i440fx
```

Or subscribe to multiple revisions in one binary (`--board 0|1|2` selects at run time):

```sh
cmake -S . -B build-pc -G Ninja -DXSPE_MACHINE=pc/i440fx -DXSPE_PC_MODELS="i440fx;isapc;xenfv"
```

## Specifications and facts

* Intel 82440FX PCIset Datasheet `[440FX]`
* Intel 82371SB PIIX3 Datasheet `[PIIX3]` and Specification Update `[PIIX3UPD]`
* Intel 82371AB PIIX4 Datasheet `[PIIX4]`
* IBM PC/AT Technical Reference `[IBMAT]`
* QEMU `pc-i440fx`, `isapc`, `xenfv` memory map, PCI slot layout, and `fw_cfg` keys `[QEMU-PC]` `[QEMU-FWCFG]` *(unverified)*
