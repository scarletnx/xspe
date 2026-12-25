<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# src/sys/x360/hw: Xbox 360 full-system hardware (LLE)

`-DXSPE_MACHINE=x360 -DXSPE_MODE=lle` builds the Xbox 360 for low-level hardware emulation:
all 6 Xenon hardware threads (3 cores × 2 SMT threads) over PowerISA 2.02 Book III (`:oea64`),
the 64-bit physical memory map, SoC security/eFuses/IIC/BIU, Southbridge PCIe/SMC/SFCX/SATA/
OHCI+EHCI/ENET/Audio/XMA, and the Xenos (R500) GPU MMIO, PM4 Command Processor, eDRAM and
ANA/HANA video encoder.

## Hardware revisions (`x360hw`)

Motherboard revisions are modelled via `defmodel` (`:family x360hw :role :machine`) under
`model/`. One subscribed revision (default `xenon`) folds all revision queries to compile-time
constants at zero runtime cost; passing `-DXSPE_X360HW_MODELS="xenon;jasper;corona"` subscribes
multiple revisions selectable at run time with `--rev N`.

| Revision | File | CPU / GPU | Video encoder | Flash |
| --- | --- | --- | --- | --- |
| `xenon` | `model/xenon.lisp` | 90 nm / 90 nm | ANA (analog) | 16 MiB small-block NAND |
| `zephyr` | `model/zephyr.lisp` | 90 nm / 90 nm | HANA (HDMI) | 16 MiB small-block NAND |
| `falcon` | `model/falcon.lisp` | 65 nm / 90 nm | HANA (HDMI) | 16 MiB small-block NAND |
| `jasper` | `model/jasper.lisp` | 65 nm / 65 nm | HANA (HDMI) | 256 MiB big-block NAND |
| `trinity` | `model/trinity.lisp` | 45 nm XCGPU | HANA (HDMI) | 16 MiB small-block NAND |
| `corona` | `model/corona.lisp` | 45 nm XCGPU | Integrated KSB/HANA (HDMI) | 16 MiB NAND / 4 GiB eMMC |

## Files

| File | Hardware described |
| --- | --- |
| `params.lisp` | 3.2 GHz Xenon clock, 49.875 MHz timebase, 512 MiB GDDR3, 10 MiB eDRAM, revision accessors |
| `sec.lisp` | 32 KiB 1BL Boot ROM (`0x200_0000_0000`), 64 KiB SRAM (`0x200_0001_0000`), Security Engine & 12 × 64-bit eFuses (`0x200_0002_0000`), BIU/POST bus (`0x200_0006_0000`) |
| `iic.lisp` | Xenon Interrupt Controller (`0x200_0005_0000`), 6 × 4 KiB per-thread priority queues & IPI dispatch |
| `pci.lisp` | PCI config space (`0xD0000000`), PCIe Root Complex (`0xE0000000`), Southbridge bridge & 16-line IRQ router (`0xEA000000`) |
| `xgpu.lisp` | Xenos (ATI R500) MMIO (`0xEC800000`), PM4 CP ring buffer & indirect buffers, 10 MiB eDRAM, `D1GRPH` display scan-out & ANA/HANA I2C registers |
| `smc.lisp` | System Management Controller (`0xEA001000`), 16-byte TX/RX FIFO protocol, serial UART, RTC, fans/LEDs/tray & ANA/HANA I2C bridge |
| `sfcx.lisp` | Secure Flash Controller (`0xEA00C000`), linear read-only NAND window (`0xC8000000`), 26-bit Hamming ECC, DMA & CB/CD/CE flash header parsing |
| `sata.lisp` | SATA-I ODD ATAPI (`0xEA001200`) and HDD ATA (`0xEA001300`) controllers with Bus Master PRD DMA |
| `usb.lisp` | Dual OHCI (`0xEA002000`, `0xEA004000`) and dual EHCI (`0xEA003000`, `0xEA005000`) via `src/dev/usb/{ohci,ehci}` |
| `enet.lisp` | Fast Ethernet adapter (`0xEA001400`), TX/RX rings, MDIO 100BASE-TX PHY and MAC address |
| `audio.lisp` | Audio controller (`0xEA001600`) and XMA hardware decoder (`0xEA001800`) |
| `mem.lisp` | 64-bit physical address map (`defbusmap`) and unassigned-access tracking |
| `cpu.lisp` | 6-thread Xenon CPU over PowerISA 2.02 Book III (`:oea64`), per-core SMT SPR sync, SLB/HTAB bus bridge & run loop |
| `boot.lisp` | Cold 1BL BootROM reset (`--1bl`, `--nand`, `--fuses`) and boot-direct PPC64 ELF64 / flat payload loader (`--elf` / `IMAGE`) |
| `main.lisp` | Executable kit entry, CLI options, save state and Xenos display presentation |

## Options

<!-- options -->
| Option | Default | |
|---|---|---|
| `--1bl FILE` | none | 32 KiB 1BL Boot ROM dump (cold reset at PA `0x200_0000_0100`) |
| `--nand FILE` | none | NAND flash dump (16/64/256/512 MiB raw or stripped) for SFCX |
| `--fuses FILE` | none | eFuses (96-byte raw, 16-byte CPU key or text fuseset dump) |
| `--elf FILE` | none | boot-direct PPC64 ELF64 or flat binary placed in GDDR3 RAM |
| `--hdd FILE` | none | SATA HDD disk image (`0xEA001300`) |
| `--odd FILE` | none | SATA ODD optical disc ISO image (`0xEA001200`) |
| `--rev N` | 0 | active subscribed `x360hw` revision index |
| `--frame-hash N` | 0: never | print a hash of the Xenos display picture every N frames |

## Not described yet

- Dedicated `xenonhv` PowerPC model in `src/isa/ppc/` (LLE currently builds on `cellhv` for `:oea64`, which uses Cell's PVR `0x00700501` instead of Xenon's `0x00710500` and lacks VMX128 `vr32`–`vr127`)
- Xenos 3D rasterization & unified shader microcode execution (PM4 ring/IB dispatch, register writes, scratch/RPTR writebacks and `D1GRPH` scan-out are described)
- XMA2 hardware bitstream decompression to host PCM audio
- Live host network bridge for ENET RX frames

Firmware dumps (`1BL`, `NAND`, `eFuses`) and disc/HDD images stay local on the user's machine.
