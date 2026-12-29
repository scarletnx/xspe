<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# Bare-metal LoongArch programs

Small programs that print what the CPU and QEMU's `virt` board do, to compare a run on QEMU with one on the kit of
`src/sys/virt/loong`. They need `llvm-mc` and `ld.lld`, 19 or later.

```sh
sh build.sh /tmp/bare                            # the sources as ELF64 files
sh run.sh /tmp/bare build/kit.loong.la464.lle    # each on both; "same", or the difference in NAME.diff
```

| Program | What |
|---|---|
| `csr` | the CSRs' reset values, which bits a write keeps, CPUCFG, IOCSRs |
| `exc` | the exceptions that need no paging, EUEN, FP traps, spaced vectors, PLV3 |
| `tlb` | the refill by LDDIR and LDPTE, page faults, a huge page, the TLB's instructions, ASIDs, windows |
| `irq` | the timer, software interrupts, IPI, UART, MSI, RTC alarm |
| `dev` | PCI, fw_cfg and its DMA, PCH-PIC, EIOINTC, mail boxes, UART, RTC |
| `atom` | LL and SC, atomics |
| `virtio` | virtio-rng on PCI: a request, its interrupt by MSI-X and by INTA# |
| `llbctl`, `align` | these two differ from QEMU 11.1.2, or stop it: below |

`rt.inc` is the start, the console and the exception handler; `link.ld` puts a program at `200000`.

QEMU 11.1.2 is not the model everywhere, and `run.sh` shows it:

- `llbctl`: QEMU does not show ROLLB, and KLO does nothing there. The manual ([LAREF] Vol. 1, 7.4.17) is followed here.
- `align`: QEMU 11.1.2 ends with a segmentation fault at the first misaligned LL or atomic (seen on FreeBSD 15.2, amd64).
  Its last part, a misaligned fetch, prints nothing on QEMU 11.1.2, which hangs there; here it is ADEF, as in the source.

`virtio` masks the prefetchable bit of BAR 4, which QEMU sets and `src/dev/bus/virtio` does not.

Four things are left out of the programs because 11.1.2 differs from the QEMU source this tree cites (commit 08c9bbb,
which is newer): ASRTLE.D and ASRTGT.D of a negative number (now signed), PWCH's reserved bits (now 0), TCFG.En after a
single shot (now kept), IOCSR `420` (now bit 48).
