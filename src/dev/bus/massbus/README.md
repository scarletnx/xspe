<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/dev/bus/massbus` — DEC RH11 / RH70 / RH780 MASSBUS Adapter (MBA)

Reusable DEC MASSBUS adapter (`:dev.bus.massbus`) supporting RH11 (18-bit UNIBUS), RH70 (22-bit PDP-11/70 with `BAE`/`CS3`), and RH780 (VAX-11/780 SBI MBA with 256-entry scatter-gather map):

- Complete 22-register MASSBUS register file (`CS1`, `WC`, `BA`, `DA`, `CS2`, `DS`, `ER1`, `AS`, `LA`, `DB`, `MR`, `DT`, `SN`, `OF`, `DC`, `CC`, `ER2`, `ER3`, `EC1`, `EC2`, `BAE`, `CS3`).
- 8-unit drive bus (units `0..7`) with per-drive status, error, type, serial, cylinder/sector, and attention flags.
- 22-bit DMA transfer engine (`massbus-dma-addr`, `massbus-dma-read16`, `massbus-dma-write16`, `massbus-dma-step`) with `CS2.BAI` support and automatic `WC`/`BA`/`BAE` updates.
- Attention Summary (`AS`) write-1-to-clear and `CS1.SC`/`CS1.RDY`/`CS1.IE` interrupt routing.
- RH780 32-bit MBA register window + 256-entry 512-byte scatter-gather map (`massbus-rh780-read`, `massbus-rh780-write`, `massbus-rh780-translate`).

## References

- OpenSIMH (`[SIMH]`): `PDP11/pdp11_rp.c`, `PDP11/pdp11_tu.c`, `VAX/vax780_mba.c`.
- DEC *RH11-AB Option Description* (`[RH11]`), *RH70 MASSBUS Controller Technical Manual* (`[RH70]`), *VAX-11/780 MBA Technical Description* (`[RH780]`).

## Wiring

Instantiate with `make-massbus`, select variant with `massbus-set-variant`, attach drives with `massbus-attach-drive`, reset with `massbus-reset`, map the 64-byte register window to `massbus-read` / `massbus-write` (and VAX RH780 window to `massbus-rh780-read` / `massbus-rh780-write`), poll `massbus-pending-cmd` for drive-level command execution, advance DMA with `massbus-dma-step`, and signal drive completion/attention with `massbus-complete-cmd` / `massbus-set-attention`.
