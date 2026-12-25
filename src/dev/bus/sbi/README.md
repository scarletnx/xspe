<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/bus/sbi` — DEC VAX System Bus Adapters (SBI / CMI / VAXBI / XMI / CQBIC)

Reusable DEC VAX system bus adapter model (`:dev.bus.sbi`) covering five VAX interconnect families:

- **VAX-11/780 SBI** (`+sbi-kind-sbi+`): Nexus/TR configuration space (16 slots), `SBIER` (W1C), `SBIMT`, `SBIFS`, `SBISC`, 16-entry fault silo (`SBISILO`), MS780 memory controller CSRs (`MSCR0..2`), and interprocessor interrupt register (`IPIR`).
- **VAX-11/750 CMI** (`+sbi-kind-cmi+`): Memory System Error Register (`MSER`), memory controller CSRs (`MSCR0..2`), and cache/translation buffer diagnostic registers (`CADR`, `TBDR`).
- **VAX 8200 / 8800 VAXBI** (`+sbi-kind-vaxbi+`): Node Device Type (`DTYPE`), `BICSR`, `BER` (W1C), `EINTRCSR`, `INTRDES`, `IPINTRMSK`, `FIPSDES`, `IPINTRSRC`, `SADR`, `EADR`, `BCICSR`, `WSTAT`, `FIPSCMD`, `UINTRCSR`.
- **VAX 6000 XMI** (`+sbi-kind-xmi+`): `XDEV`, `XBER` (W1C), `XFADR`, `XFAER`.
- **MicroVAX II / 3900 CQBIC** (`+sbi-kind-cqbic+`): `DSER` (W1C), `QBEAR`, `DEAR`, `QBMBR` (Q-bus map base register), `IPC` (interprocessor communication), plus scatter-gather Q-bus DMA translation (`sbi-cqbic-translate`) reading 32-bit map entries from physical RAM.
- **Console / Interprocessor Register Slots**: `RXCS`, `RXDB`, `TXCS`, `TXDB`, and `IPCR` with separate console RX/TX queues and IRQ status.

## References

- OpenSIMH (`[SIMH]`): `VAX/vax780_sbi.c`, `VAX/vax750_cmi.c`, `VAX/vax820_bi.c`, `VAX/vax610_mem.c`, `VAX/vax_io.c`.
- DEC *VAX-11/780 Hardware Handbook* (`[VAX780HB]`), *VAX-11/750 Hardware Handbook* (`[VAX750HB]`), *VAXBI System Reference Manual* (`[VAXBI]`), *VAX 6000 XMI Technical Summary* (`[VAX6000]`), *KA630/KA650 CQBIC Technical Manual* (`[CQBIC]`).

## Wiring

Instantiate with `make-sbi`, select bus family with `sbi-set-kind`, populate Nexus/TR slots with `sbi-attach-nexus`, reset with `sbi-reset`, map the 4 KiB register window via `sbi-read` / `sbi-write` (and CQBIC window via `sbi-cqbic-read` / `sbi-cqbic-write`), translate MicroVAX Q-bus DMA via `sbi-cqbic-translate`, and feed/drain console slots via `sbi-console-rx` / `sbi-console-take-tx`.
